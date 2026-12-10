package hkmc2
package codegen
package wasm

import hkmc2.utils.*, shorthands.*

import document.*
import semantics.{
  BaseTypeSymbol, BlockMemberSymbol, ClassCtorSymbol, ClassLikeSymbol, ClassSymbol, DefinitionSymbol, Elaborator,
  InnerSymbol, LocalVarSymbol, ModuleOrObjectSymbol, TempSymbol, TermSymbol,
}, Elaborator.State
import utils.Scope

import scala.collection.Map
import scala.collection.immutable.ArraySeq

/** Symbols that can represent an importable or exportable Wasm construct.
  *
  * A class or object symbol identifies its struct type and constructor, and a term symbol identifies a class method:
  * the IR names these definitions directly, while their block members can be shared with other definitions.
  */
private[wasm] type ExternSymbol = BlockMemberSymbol | BaseTypeSymbol | TermSymbol | TempSymbol

/** Symbols that identify a Wasm function, global, or type and supply the base of its Wasm name. */
private[wasm] type WasmSymbol = ScopedSymbol | BaseTypeSymbol | TermSymbol

/** Symbols that identify a named Wasm type: a class or object definition, or a synthetic block member that the
  * backend creates for one of its built-in layouts (such as the object header).
  */
private[wasm] type TypeKey = BaseTypeSymbol | BlockMemberSymbol

/** The symbol of the class or object that owns `cls`'s Wasm type, RTTI, and virtual table. */
private[wasm] def baseTypeSymbol(cls: ClassLikeSymbol): BaseTypeSymbol = cls match
  case cls: ClassSymbol => cls
  case obj: ModuleOrObjectSymbol => obj

private[wasm] object ExternSymbol:
  /** Class constructors and explicit function companions share a source name but have distinct Wasm functions. Imports
    * and calls must use the same identity.
    */
  def forReference(bms: BlockMemberSymbol, disamb: DefinitionSymbol[?]): BlockMemberSymbol | ClassSymbol =
    disamb match
      case cls: ClassSymbol => cls
      case ctor: ClassCtorSymbol => ctor.associatedCls
      case _ => bms

/** Symbols that can be lowered into a global or local slot in a Wasm function (i.e. parameters and locals). */
private[wasm] type SlotSymbol = InnerSymbol | ScopedSymbol

extension (doc: Document)
  /** Surrounds a document by the given `prefix` and `suffix`, unless the document is empty. */
  private def surroundUnlessEmpty(
      prefix: => Document = Document.empty,
      postfix: => Document = Document.empty,
  ): Document =
    doc.optionUnless(_.isEmpty).fold(doc): doc =>
      doc"$prefix$doc$postfix"

/** Base name for Wasm identifiers and exports. The prelude unit object is spelled `()` in source and `Unit` in Wasm. */
private[wasm] def wasmName(sym: WasmSymbol, wrap: Opt[Str] -> Opt[Str])(using Elaborator.Ctx): Str =
  val name = if sym is Elaborator.ctx.builtins.Unit then "Unit" else sym.nme
  wrap._1.fold("")(_ + "_") + name + wrap._2.fold("")("_" + _)

/** Each Wasm namespace owns bindings for (origin symbol, representation). Wrapped names must
  * use the same allocator as ordinary names: a suffix is not a reservation of that spelling. */
private[wasm] final class WasmScope(using State, Elaborator.Ctx):
  private val scope = Scope.empty(Scope.Cfg.default)
  private val bindings = scala.collection.mutable.Map.empty[(WasmSymbol, Opt[Str] -> Opt[Str]), Str]
  def allocateOrGetNameWrapped(sym: WasmSymbol, wrap: Opt[Str] -> Opt[Str])(using Raise): Str =
    bindings.getOrElseUpdate((sym, wrap), {
      val hint = wasmName(sym, wrap)
      val ascii = hint.flatMap(c => if c <= 127 then c.toString else f"_u${c.toInt}%04x")
      scope.allocateName(TempSymbol(N, initErasedType = N, ascii))
    })

/** Trait indicating a WAT representation is available. */
trait ToWat:
  /** Converts this object into a WAT representation. */
  def toWat: Document

/** Abstract base class for all Wasm types. */
sealed abstract class Type extends ToWat:

  /** Attempts to convert this type to a [[[ValType]]]. */
  def asValType: Opt[ValType] = this match
    case ty: ValType => S(ty)
    case _ => N

  /** Same as [[[asValType]]], except throws an exception if this type is not a `ValType`. */
  def asValType_! : ValType = asValType.getOrElse:
    lastWords(s"asValType_! called on non-ValType: `$toWat` (${getClass.getName})")

  /** Returns whether this type is a subtype of `parent` under the Wasm type hierarchy. */
  def isSubtypeOf(parent: Type)(using Ctx): Bool = (this, parent) match
    case (UnreachableType, _) => true
    case (sub: RefType, sup: RefType) =>
      (sup.nullable || !sub.nullable) && sub.heapType.superTypes.contains(sup.heapType)
    case _ => this == parent

private case object I32Type extends Type:
  def toWat: Document = doc"i32"
private case object I64Type extends Type:
  def toWat: Document = doc"i64"
private case object F32Type extends Type:
  def toWat: Document = doc"f32"
private case object F64Type extends Type:
  def toWat: Document = doc"f64"
private case object V128Type extends Type:
  def toWat: Document = doc"v128"
private case object UnreachableType extends Type:
  def toWat: Document = throw UnsupportedOperationException(
    s"${toString} is a compiler-internal type and cannot be converted to WAT",
  )

type NumType = I32Type.type | I64Type.type | F32Type.type | F64Type.type
type VecType = V128Type.type

object RefType:
  def anyref: RefType = RefType(HeapType.Any, nullable = true)
  def i31ref: RefType = RefType(HeapType.I31, nullable = true)
  def funcref: RefType = RefType(HeapType.Func, nullable = true)

/** Wasm type representing a reference to a [[HeapType]]. */
case class RefType(heapType: HeapType, nullable: Bool) extends Type:
  def toWat: Document =
    doc"(ref${if nullable then " null" else ""} ${heapType.toWat})"

object HeapType:
  case object Func extends ToWat:
    def toWat: Document = doc"func"
  case object Ext extends ToWat:
    def toWat: Document = doc"extern"
  case object Any extends ToWat:
    def toWat: Document = doc"any"
  case object Eq extends ToWat:
    def toWat: Document = doc"eq"
  case object I31 extends ToWat:
    def toWat: Document = doc"i31"
  case object Struct extends ToWat:
    def toWat: Document = doc"struct"
  case object Array extends ToWat:
    def toWat: Document = doc"array"
  case object None extends ToWat:
    def toWat: Document = doc"none"
  case object NoExt extends ToWat:
    def toWat: Document = doc"noextern"
  case object NoFunc extends ToWat:
    def toWat: Document = doc"nofunc"
end HeapType
type ValType = NumType | VecType | RefType

/** A Wasm parameter clause. Appears in function signatures. */
case class Param(id: SymIdx, valtype: ValType) extends ToWat:
  def toWat: Document =
    doc"(param ${id.toWat} ${valtype.toWat})"

/** A Wasm result clause. Appears in function signatures and some instructions. */
case class Result(valtype: ValType) extends ToWat:
  def toWat: Document = doc"(result ${valtype.toWat})"

/** A type representing a function signature.
  *
  * Function signatures differ from [[FunctionType]] in that they do not include the `func` keyword.
  */
case class SignatureType(params: Seq[Param], results: Seq[Result]) extends ToWat:
  def toWat: Document = (params.map(_.toWat) ++ results.map(_.toWat)).mkDocument(doc" ")

object FunctionType:
  def apply(params: Seq[Param], results: Seq[Result]): FunctionType =
    new FunctionType(SignatureType(params, results))

/** A type representing a function type. */
case class FunctionType(sigType: SignatureType) extends ToWat:
  def toWat: Document =
    doc"(func${sigType.toWat.surroundUnlessEmpty(doc" ")})"

/** A type representing a struct field. */
case class Field(ty: ValType, mutable: Bool, id: Str):
  /** Keeps names readable while making a shared identifier imply the same layout slot.
    * Binaryen versions 131 through 133 merge field name maps for structurally equal types before
    * resolving accesses; a bare name reused at different offsets can silently select the wrong field.
    * The suffix also distinguishes shadowed fields in inherited layouts. Both declarations
    * and accesses must use this identifier, with the offset in the complete struct layout. */
  def index(offset: Int): FieldIdx =
    require(offset >= 0)
    FieldIdx(id, offset)

  def toWat(offset: Int): Document =
    doc"(field ${index(offset).toWat} ${if mutable then doc"(mut ${ty.toWat})" else ty.toWat})"

/** A type representing a structure type. */
case class StructType(
    fields: Seq[DefinitionSymbol[?] -> Field],
    parents: Seq[TypeIdx] = Seq.empty,
    isFinal: Bool = false,
) extends ToWat:

  lazy val fieldsBySym: Map[DefinitionSymbol[?], Field] = fields.toMap

  def toWat: Document =
    val fieldDocs = fields.iterator.zipWithIndex.map((entry, offset) => entry._2.toWat(offset))
    val structWat = doc"(struct${fieldDocs.mkDocument(doc" ").surroundUnlessEmpty(doc" ")})"
    if parents.isEmpty && isFinal then
      structWat
    else
      doc"(sub${
          if isFinal then doc" final" else doc""
        }${
          parents.map(_.toWat).mkDocument(doc" ").surroundUnlessEmpty(doc" ")
        } $structWat)"

/** A type representing an array type. */
case class ArrayType(elemType: ValType, mutable: Bool) extends ToWat:
  def toWat: Document =
    val elemDoc = if mutable then doc"(mut ${elemType.toWat})" else elemType.toWat
    doc"(array ${elemDoc})"

/** A composite type. */
type CompType = StructType | FunctionType | ArrayType

type AbsHeapType =
  HeapType.Func.type
    | HeapType.Ext.type
    | HeapType.Any.type
    | HeapType.Eq.type
    | HeapType.I31.type
    | HeapType.Struct.type
    | HeapType.Array.type
    | HeapType.None.type
    | HeapType.NoExt.type
    | HeapType.NoFunc.type
type HeapType = AbsHeapType | TypeIdx

extension (ht: HeapType)
  /** The chain of heap types this heap type is a subtype of, from itself up to its top type. */
  private def superTypes(using Ctx): Ls[HeapType] =
    import Ctx.ctx
    val superTypes = ht match
      case idx: TypeIdx =>
        ctx.getTypeInfo_!(idx).compType match
          case st: StructType if st.parents.nonEmpty => st.parents.toList.flatMap(_.superTypes)
          case _: StructType => HeapType.Struct.superTypes
          case _: ArrayType => HeapType.Array.superTypes
          case _: FunctionType => HeapType.Func.superTypes
      case HeapType.Eq => HeapType.Any :: Nil
      case HeapType.I31 | HeapType.Struct | HeapType.Array => HeapType.Eq.superTypes
      case _ => Ls.empty
    ht :: superTypes

  /** The top heap type of the hierarchy this heap type belongs to.
    *
    * `ref.cast` is only valid between two types sharing the same top heap type.
    */
  private def topType(using Ctx): HeapType = ht.superTypes.last
end extension

case class TypeUse(typeIdx: TypeIdx) extends ToWat:
  def toWat: Document = doc"(type ${typeIdx.toWat})"

sealed abstract class Index extends ToWat

/** A symbolic identifier. */
case class SymIdx(val id: Str) extends Index:
  def toWat: Document = doc"$$$id"

/** An index that is bound to an index space. */
sealed abstract class CtxIdx(idx: Index) extends ToWat:
  def toWat: Document = idx.toWat

/** An index bound to the ''types'' index space. */
case class TypeIdx(idx: SymIdx) extends CtxIdx(idx)

/** An index bound to the ''global'' index space. */
case class GlobalIdx(idx: SymIdx) extends CtxIdx(idx)

/** An index bound to the ''memory'' index space. */
case class MemIdx(idx: SymIdx) extends CtxIdx(idx)

/** An index bound to the ''funcs'' index space. */
case class FuncIdx(idx: SymIdx) extends CtxIdx(idx)

/** An index bound to the ''locals'' index space. */
case class LocalIdx(idx: SymIdx) extends CtxIdx(idx)

/** An index bound to the ''fields'' index space: the field at position `offset` of a struct layout, identified
  * symbolically as `$name@offset` (see [[Field.index]]).
  */
case class FieldIdx(name: Str, offset: Int) extends CtxIdx(SymIdx(s"$name@$offset"))

/** An index bound to the ''tags'' index space. */
case class TagIdx(idx: SymIdx) extends CtxIdx(idx)

/** An import entry. */
case class Import[ET <: ExternType](module: Str, name: Str, externType: ET) extends ToWat:
  def toWat: Document =
    doc"""(import "$module" "$name" ${externType.toWat})"""

/** The address type of a memory type. */
enum AddrType extends ToWat:
  case i32
  case i64

  def toWat: Document = this match
    case AddrType.i32 => doc"i32"
    case AddrType.i64 => doc"i64"

/** The size range of resizeable storage. */
case class Limits(min: Int, max: Opt[Int] = N) extends ToWat:
  def toWat: Document = doc"$min${max.fold(doc"")(max => doc" $max")}"

/** A linear memory entry. */
case class MemType(lim: Limits, addrType: AddrType = AddrType.i32) extends ToWat:
  def toWat: Document =
    doc"${addrType.optionIf(_ != AddrType.i32).fold(doc"")(at => doc"${at.toWat} ")}${lim.toWat}"

/** A global type. */
case class GlobalType(valType: ValType, mutable: Bool) extends ToWat:
  def toWat: Document =
    if mutable then doc"(mut ${valType.toWat})"
    else valType.toWat

object ExternType:
  /** An linear memory entry that is externally addressable. */
  case class Mem(
      memType: MemType,
      override val sym: ExternSymbol,
      wrapId: Opt[Str] -> Opt[Str] = N -> N,
  )(using Ctx, Raise) extends ExternType(sym):

    val id: SymIdx = SymIdx(summon[Ctx].memoryScp.allocateOrGetNameWrapped(sym, wrapId))

    def toWat: Document = doc"""(memory ${id.toWat} ${memType.toWat})"""

  /** An function entry that is externally addressable. */
  case class Func(
      typeUse: TypeUse,
      override val sym: ExternSymbol,
      wrapId: Opt[Str] -> Opt[Str] = N -> N,
  )(using Ctx, Raise) extends ExternType(sym):

    val id: SymIdx = SymIdx(summon[Ctx].funcScp.allocateOrGetNameWrapped(sym, wrapId))

    def toWat: Document = doc"""(func ${id.toWat} ${typeUse.toWat})"""

  /** A global entry that is externally addressable. */
  case class Global(
      globalType: GlobalType,
      override val sym: ScopedSymbol,
      wrapId: Opt[Str] -> Opt[Str] = N -> N,
  )(using Ctx, Raise) extends ExternType(sym):

    val id: SymIdx = SymIdx(summon[Ctx].globalScp.allocateOrGetNameWrapped(sym, wrapId))

    def toWat: Document = doc"""(global ${id.toWat} ${globalType.toWat})"""
  case class Tag(typeUse: TypeUse, override val sym: ExternSymbol)(using Ctx, Raise) extends ExternType(sym):
    val id: SymIdx = SymIdx(summon[Ctx].tagScp.allocateOrGetNameWrapped(sym, N -> N))
    def toWat: Document = doc"(tag ${id.toWat} ${typeUse.toWat})"
end ExternType

sealed abstract class ExternType(val sym: WasmSymbol) extends ToWat:

  /** Symbolic identifier for the extern declaration. */
  val id: SymIdx

/** A memory import entry. */
@deprecated("Use `Import` with `ExternType.Mem` instead.")
case class MemoryImport(module: Str, name: Str, id: SymIdx, minPages: Int) extends ToWat:
  def toWat: Document =
    doc"""(import "$module" "$name" (memory ${id.toWat} $minPages))"""

/** A function import entry. */
@deprecated("Use `Import` with `ExternType.Func` instead.")
case class FuncImport(module: Str, name: Str, id: SymIdx, typeIdx: TypeIdx) extends ToWat:
  def toWat: Document =
    doc"""(import "$module" "$name" (func ${id.toWat} (type ${typeIdx.toWat})))"""

/** A memory use entry. */
case class MemUse(memidx: MemIdx) extends ToWat:
  def toWat: Document = doc"(memory ${memidx.toWat})"

object DataSegment:
  /** Renders `bytes` as a WAT string literal, escaping every byte. */
  private def bytesWat(bytes: ArraySeq[Byte]): Str =
    s"\"${bytes.iterator.map(b => f"\\${b & 0xff}%02x").mkString}\""

  /** A passive data segment, which is not associated with any memory and must be explicitly loaded with `memory.init`.
    */
  case class Passive(
      bytes: ArraySeq[Byte],
      override val sym: ExternSymbol,
      wrapId: Opt[Str] -> Opt[Str] = N -> N,
  )(using Ctx, Raise) extends DataSegment(bytes, sym, wrapId):

    def toWat: Document =
      doc"(data ${id.toWat} ${bytesWat(bytes)})"

  /** An active data segment, which is automatically copied into a memory given by `memuse` and `offset`.
    */
  case class Active(
      offset: Expr,
      bytes: ArraySeq[Byte],
      memuse: Opt[MemUse],
      override val sym: ExternSymbol,
      wrapId: Opt[Str] -> Opt[Str] = N -> N,
  )(using Ctx, Raise) extends DataSegment(bytes, sym, wrapId):

    def toWat: Document =
      doc"(data ${id.toWat}${
          memuse.fold(doc"")(memuse => doc" ${memuse.toWat}")
        } ${offset.toWat} ${bytesWat(bytes)})"
end DataSegment

/** A data segment entry. */
sealed abstract class DataSegment(
    bytes: ArraySeq[Byte],
    val sym: ExternSymbol,
    wrapId: Opt[Str] -> Opt[Str],
)(using Ctx, Raise) extends ToWat:

  /** Symbolic identifier for the data segment. */
  val id = SymIdx(summon[Ctx].dataSegmentScp.allocateOrGetNameWrapped(sym, wrapId))

object ElemSegment:
  /** A passive element segment, which is not associated with any table and must be explicitly initialized with
    * `table.init`.
    */
  case class Passive(
      override val elemlist: RefType -> Seq[Expr],
      override val sym: ExternSymbol,
      wrapId: Opt[Str] -> Opt[Str] = N -> N,
  )(using Ctx, Raise) extends ElemSegment(elemlist, sym, wrapId):
    
    def toWat: Document = doc"(elem ${id.toWat} ${abbrevElemList})"

  /** An active element segment, which is automatically copied into a table given by `offset. */
  case class Active(
      offset: Expr,
      override val elemlist: RefType -> Seq[Expr],
      // TODO(Derppening): Add `tableuse` here if/when we support multiple tables.
      override val sym: ExternSymbol,
      wrapId: Opt[Str] -> Opt[Str] = N -> N,
  )(using Ctx, Raise) extends ElemSegment(elemlist, sym, wrapId):
    
    def toWat: Document = doc"(elem ${id.toWat} ${offset.toWat} ${abbrevElemList})"

  /** A declarative element segment, which is used to forward declare references present in the code (such as using
    * `ref.func`).
    */
  case class Declare(
      override val elemlist: RefType -> Seq[Expr],
      override val sym: ExternSymbol,
      wrapId: Opt[Str] -> Opt[Str] = N -> N,
  )(using Ctx, Raise) extends ElemSegment(elemlist, sym, wrapId):
    
    def toWat: Document = doc"(elem ${id.toWat} declare ${abbrevElemList})"
end ElemSegment

/** An element segment entry. */
sealed abstract class ElemSegment(
    val elemlist: RefType -> Seq[Expr],
    val sym: ExternSymbol,
    wrapId: Opt[Str] -> Opt[Str],
)(using Ctx, Raise) extends ToWat:

  /** Symbolic identifier for the element segment. */
  val id = SymIdx(summon[Ctx].elemSegmentScp.allocateOrGetNameWrapped(sym, wrapId))

  /** Applies abbreviations on the `elemlist` if a simpler replacement is available. */
  protected def abbrevElemList: Document =
    val funcRefs = elemlist._2.collect:
      case FoldedInstr(op = Op.RefFunc, instrargs = Seq(Imm.Idx(idx: FuncIdx))) => idx
    if funcRefs.sizeCompare(elemlist._2) == 0 then
      doc"func${funcRefs.map(_.toWat).mkDocument(doc" ").surroundUnlessEmpty(doc" ")}"
    else
      doc"${elemlist._1.toWat}${elemlist._2.map(_.toWat).mkDocument(doc" ").surroundUnlessEmpty(doc" ")}"
end ElemSegment

/** The binary encoding of an [[Op]]. */
enum OpEncoding:
  /** A single opcode byte. */
  case Single(code: Int)

  /** A prefix byte followed by a sub-opcode, which is encoded as an unsigned LEB128 `u32`. */
  case Prefixed(prefix: Int, sub: Int)

  /** A prefix byte followed by a sub-opcode chosen by the nullability of the instruction's [[Imm.Ref]] immediate:
    * `nonNullable` for a `(ref ht)` target and `nullable` for a `(ref null ht)` target.
    */
  case PrefixedByNullability(prefix: Int, nonNullable: Int, nullable: Int)

  /** No encoding of its own: an arm of a folded `if`. In the binary format, the arms' instructions follow the `if`
    * directly, separated by an `else` (`0x05`) delimiter before an `else` arm and terminated by `end` (`0x0B`).
    */
  case IfArm

import OpEncoding.{IfArm, Prefixed, PrefixedByNullability, Single}

/** A Wasm instruction operator: identifies an instruction emitted by the backend, independent of its immediates and
  * operands, and carries the instruction's text-format mnemonic and its binary encoding.
  *
  * Opcodes follow the WebAssembly 3.0 specification, which includes the GC, typed function references and exception
  * handling instructions. GC instructions use the `0xFB` prefix; their sub-opcodes are written in decimal, as in the
  * specification.
  */
enum Op(val mnemonic: Str, val encoding: OpEncoding):
  case Unreachable extends Op("unreachable", Single(0x00))
  case Nop extends Op("nop", Single(0x01))
  case Block extends Op("block", Single(0x02))
  case Loop extends Op("loop", Single(0x03))
  case If extends Op("if", Single(0x04))
  case Then extends Op("then", IfArm)
  case Else extends Op("else", IfArm)
  case Throw extends Op("throw", Single(0x08))
  case Br extends Op("br", Single(0x0C))
  case Return extends Op("return", Single(0x0F))
  case Call extends Op("call", Single(0x10))
  case CallRef extends Op("call_ref", Single(0x14))
  case Drop extends Op("drop", Single(0x1A))

  case LocalGet extends Op("local.get", Single(0x20))
  case LocalSet extends Op("local.set", Single(0x21))
  case LocalTee extends Op("local.tee", Single(0x22))
  case GlobalGet extends Op("global.get", Single(0x23))
  case GlobalSet extends Op("global.set", Single(0x24))

  case I32Const extends Op("i32.const", Single(0x41))
  case I64Const extends Op("i64.const", Single(0x42))
  case F32Const extends Op("f32.const", Single(0x43))
  case F64Const extends Op("f64.const", Single(0x44))

  case I32Eqz extends Op("i32.eqz", Single(0x45))
  case I32Eq extends Op("i32.eq", Single(0x46))
  case I32Ne extends Op("i32.ne", Single(0x47))
  case I32LtS extends Op("i32.lt_s", Single(0x48))
  case I32GtS extends Op("i32.gt_s", Single(0x4A))
  case I32LeS extends Op("i32.le_s", Single(0x4C))
  case I32GeS extends Op("i32.ge_s", Single(0x4E))
  case I32GeU extends Op("i32.ge_u", Single(0x4F))

  case I64Eqz extends Op("i64.eqz", Single(0x50))
  case I64Eq extends Op("i64.eq", Single(0x51))
  case I64Ne extends Op("i64.ne", Single(0x52))
  case I64LtS extends Op("i64.lt_s", Single(0x53))
  case I64GtS extends Op("i64.gt_s", Single(0x55))
  case I64LeS extends Op("i64.le_s", Single(0x57))
  case I64GeS extends Op("i64.ge_s", Single(0x59))
  case I64GeU extends Op("i64.ge_u", Single(0x5A))

  case F32Eq extends Op("f32.eq", Single(0x5B))
  case F32Ne extends Op("f32.ne", Single(0x5C))
  case F32Lt extends Op("f32.lt", Single(0x5D))
  case F32Gt extends Op("f32.gt", Single(0x5E))
  case F32Le extends Op("f32.le", Single(0x5F))
  case F32Ge extends Op("f32.ge", Single(0x60))

  case F64Eq extends Op("f64.eq", Single(0x61))
  case F64Ne extends Op("f64.ne", Single(0x62))
  case F64Lt extends Op("f64.lt", Single(0x63))
  case F64Gt extends Op("f64.gt", Single(0x64))
  case F64Le extends Op("f64.le", Single(0x65))
  case F64Ge extends Op("f64.ge", Single(0x66))

  case I32Add extends Op("i32.add", Single(0x6A))
  case I32Sub extends Op("i32.sub", Single(0x6B))
  case I32Mul extends Op("i32.mul", Single(0x6C))
  case I32DivS extends Op("i32.div_s", Single(0x6D))
  case I32RemS extends Op("i32.rem_s", Single(0x6F))
  case I32And extends Op("i32.and", Single(0x71))
  case I32Or extends Op("i32.or", Single(0x72))
  case I32Shl extends Op("i32.shl", Single(0x74))
  case I32ShrS extends Op("i32.shr_s", Single(0x75))
  case I32ShrU extends Op("i32.shr_u", Single(0x76))

  case I64Add extends Op("i64.add", Single(0x7C))
  case I64Sub extends Op("i64.sub", Single(0x7D))
  case I64Mul extends Op("i64.mul", Single(0x7E))
  case I64DivS extends Op("i64.div_s", Single(0x7F))
  case I64RemS extends Op("i64.rem_s", Single(0x81))
  case I64And extends Op("i64.and", Single(0x83))
  case I64Or extends Op("i64.or", Single(0x84))
  case I64Shl extends Op("i64.shl", Single(0x86))
  case I64ShrS extends Op("i64.shr_s", Single(0x87))
  case I64ShrU extends Op("i64.shr_u", Single(0x88))

  case F32Abs extends Op("f32.abs", Single(0x8B))
  case F32Neg extends Op("f32.neg", Single(0x8C))
  case F32Sqrt extends Op("f32.sqrt", Single(0x91))
  case F32Add extends Op("f32.add", Single(0x92))
  case F32Sub extends Op("f32.sub", Single(0x93))
  case F32Mul extends Op("f32.mul", Single(0x94))
  case F32Div extends Op("f32.div", Single(0x95))
  case F32Min extends Op("f32.min", Single(0x96))
  case F32Max extends Op("f32.max", Single(0x97))

  case F64Abs extends Op("f64.abs", Single(0x99))
  case F64Neg extends Op("f64.neg", Single(0x9A))
  case F64Sqrt extends Op("f64.sqrt", Single(0x9F))
  case F64Add extends Op("f64.add", Single(0xA0))
  case F64Sub extends Op("f64.sub", Single(0xA1))
  case F64Mul extends Op("f64.mul", Single(0xA2))
  case F64Div extends Op("f64.div", Single(0xA3))
  case F64Min extends Op("f64.min", Single(0xA4))
  case F64Max extends Op("f64.max", Single(0xA5))

  case I32WrapI64 extends Op("i32.wrap_i64", Single(0xA7))
  case I32ReinterpretF32 extends Op("i32.reinterpret_f32", Single(0xBC))
  case I64ReinterpretF64 extends Op("i64.reinterpret_f64", Single(0xBD))
  case F32ReinterpretI32 extends Op("f32.reinterpret_i32", Single(0xBE))
  case F64ReinterpretI64 extends Op("f64.reinterpret_i64", Single(0xBF))

  case RefNull extends Op("ref.null", Single(0xD0))
  case RefIsNull extends Op("ref.is_null", Single(0xD1))
  case RefFunc extends Op("ref.func", Single(0xD2))
  case RefEq extends Op("ref.eq", Single(0xD3))

  case StructNew extends Op("struct.new", Prefixed(0xFB, 0))
  case StructNewDefault extends Op("struct.new_default", Prefixed(0xFB, 1))
  case StructGet extends Op("struct.get", Prefixed(0xFB, 2))
  case StructSet extends Op("struct.set", Prefixed(0xFB, 5))
  case ArrayNewFixed extends Op("array.new_fixed", Prefixed(0xFB, 8))
  case ArrayGet extends Op("array.get", Prefixed(0xFB, 11))
  case ArraySet extends Op("array.set", Prefixed(0xFB, 14))
  case ArrayLen extends Op("array.len", Prefixed(0xFB, 15))
  case RefTest extends Op("ref.test", PrefixedByNullability(0xFB, nonNullable = 20, nullable = 21))
  case RefCast extends Op("ref.cast", PrefixedByNullability(0xFB, nonNullable = 22, nullable = 23))
  case RefI31 extends Op("ref.i31", Prefixed(0xFB, 28))
  case I31GetS extends Op("i31.get_s", Prefixed(0xFB, 29))
  case I31GetU extends Op("i31.get_u", Prefixed(0xFB, 30))
end Op

/** An immediate of an instruction: an operand encoded in the instruction itself rather than taken from the operand
  * stack.
  */
enum Imm extends ToWat:
  /** An index into the index space of `idx`'s kind. */
  case Idx(idx: CtxIdx)

  /** A heap type, e.g. the type of the null reference created by `ref.null`. */
  case Heap(heapType: HeapType)

  /** A reference type, e.g. the target type of `ref.test` and `ref.cast`. */
  case Ref(refType: RefType)

  /** The result types of a structured control instruction (`block`, `loop` or `if`). */
  case BlockTy(results: Seq[Result])

  /** The label bound by a structured control instruction. */
  case LabelDef(label: Str)

  /** A branch target: the label bound by an enclosing structured control instruction. */
  case LabelRef(label: Str)

  case I32(value: Int)
  case I64(value: Long)
  case F32(value: Float)
  case F64(value: Double)

  /** An element count, e.g. the number of operands of `array.new_fixed`. */
  case Count(value: Int)

  def toWat: Document = this match
    case Idx(idx) => idx.toWat
    case Heap(heapType) => heapType.toWat
    case Ref(refType) => refType.toWat
    // * Renders as the empty document if there are no results, which `FoldedInstr.toWat` omits with its separator.
    case BlockTy(results) => results.map(_.toWat).mkDocument(doc" ")
    case LabelDef(label) => doc"$$$label"
    case LabelRef(label) => doc"$$$label"
    case I32(value) => doc"${value.toString}"
    case I64(value) => doc"${value.toString}"
    case F32(value) => doc"${Instructions.FloatInstrs.litWat(value)}"
    case F64(value) => doc"${Instructions.FloatInstrs.litWat(value)}"
    case Count(value) => doc"$value"
end Imm

/** An abstraction over a generic WebAssembly instructions.
  */
sealed abstract class Instruction extends ToWat:
  /** The operator of the instruction. */
  val op: Op

  /** The mnemonic of the instruction, e.g. "i32.add". */
  def mnemonic: Str = op.mnemonic

  /** The arguments to the instruction. Note that this only includes arguments that are directly part of the
    * instruction, not the stack arguments.
    *
    * For example, for `i32.add` this would be empty, but for `i32.const 42`, this would be `Seq(Imm.I32(42))`.
    */
  val instrargs: Seq[Imm]

object FoldedInstr:
  def apply(
      op: Op,
      instrargs: Seq[Imm],
      stackargs: Seq[FoldedInstr],
      resultType: Opt[Type],
  ): FoldedInstr =
    new FoldedInstr(op, instrargs, stackargs, resultType.toSeq)

/** A WebAssembly folded instruction.
  *
  * @param stackargs
  *   The stack arguments of the instruction.
  */
case class FoldedInstr(
    op: Op,
    instrargs: Seq[Imm],
    stackargs: Seq[Expr],
    resultTypes: Seq[Type],
) extends Instruction:

  /** Returns the result type of this instruction if this instruction has exactly 0-1 result values.
    *
    * This is provided as a shorthand since the majority of instruction builders (in [[Instructions]]) are designed to
    * take one value per operand argument, and either place no value (represented by `N`) or one value (represented by
    * `S(ty)`) on the stack.
    *
    * The use of these APIs with multi-value instructions, for instance:
    *
    * ```scala
    * i32.add(
    *   call(returnTypes = Seq(Result(I32Type), Result(I32Type)) /* ... */ ),
    *   i32.const(1),
    * )
    * ```
    *
    * is not supported and is therefore rejected by this function, which throws an exception.
    */
  def resultType: Opt[Type] = resultTypes match
    case Seq() => N
    case Seq(ty) => S(ty)
    case tys =>
      lastWords:
        s"resultType called on instruction `$mnemonic` with multi-value result type: ${tys.map(ty => doc"`${ty.toWat}`").mkDocument(doc"[", doc", ", doc"]").mkString()}"

  def toWat: Document = doc"($mnemonic${
      instrargs.map(_.toWat).mkDocument(doc" ").surroundUnlessEmpty(doc" ")
    } #{ ${
      stackargs.map(_.toWat).mkDocument(doc" # ").surroundUnlessEmpty(doc" # ")
    } #} )"
end FoldedInstr

/** A WebAssembly expression, comprised of one or more instructions that generate a result value.
  */
type Expr = FoldedInstr
