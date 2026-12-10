package hkmc2
package codegen
package wasm
package binary

import hkmc2.utils.*, shorthands.*

import text.WatPrinter

import scala.collection.immutable.ArraySeq

/** Encodes a [[WasmModule]] in the WebAssembly binary format.
  *
  * The binary is the same module as the one [[WatPrinter.module]] prints, including the identity of its types: its
  * recursion groups, their members and the finality and supertypes of each member correspond one-to-one to the
  * printed type definitions, so that modules encoded here link with modules assembled from the printed text.
  *
  * The encoding follows the WebAssembly 3.0 specification, including GC types, typed function references and exception
  * tags. The binary carries no custom sections, so the symbolic identifiers of the module are not preserved.
  *
  * A module that cannot be encoded faithfully, e.g. one with a `v128` type or a multi-result block, indicates a
  * compiler bug and is rejected with an internal error.
  */
object BinaryEncoder:

  /** Encodes `module` as the bytes of a `.wasm` binary. */
  def encode(module: WasmModule): ArraySeq[Byte] =
    val spaces = IndexSpaces(module)
    val out = ByteSink()
    out.bytes(Preamble)
    Encoder(spaces, out).module(module)
    out.result

  /** The magic number `\0asm` and the binary format version 1. */
  private val Preamble = ArraySeq[Byte](0x00, 0x61, 0x73, 0x6d, 0x01, 0x00, 0x00, 0x00)

  private object SectionId:
    val Type = 1
    val Import = 2
    val Function = 3
    val Memory = 5
    val Global = 6
    val Export = 7
    val Element = 9
    val Code = 10
    val Data = 11
    val Tag = 13

  /** The external kinds of imports and exports. */
  private object ExternKind:
    val Func = 0x00
    val Mem = 0x02
    val Global = 0x03
    val Tag = 0x04

  /** The opcode that ends an expression or a structured instruction's body. */
  private val End = 0x0b

  /** The opcode that separates the arms of an `if`. */
  private val ElseDelimiter = 0x05

  /** The bits of the canonical `f32` NaN with a positive sign, which the text format writes as `nan`. */
  private val CanonicalNaN32 = 0x7fc00000

  /** The bits of the canonical `f64` NaN with a positive sign, which the text format writes as `nan`. */
  private val CanonicalNaN64 = 0x7ff8000000000000L

  private final class Encoder(spaces: IndexSpaces, out: ByteSink):

    def module(m: WasmModule): Unit =
      // * The sections must appear in this order, which differs from their ids: the tag section (13) sits between the
      // * memory and the global sections. Empty sections are omitted. No table, start or data count section is needed:
      // * the model has no tables, no start function, and no instruction that refers to a data segment.
      if m.types.nonEmpty then out.section(SectionId.Type)(s => Encoder(spaces, s).typeSection(m.types))
      val imports: Vector[Import[?]] = m.funcImports ++ m.globalImports ++ m.memImports ++ m.tagImports
      if imports.nonEmpty then out.section(SectionId.Import)(s => s.vec(imports)(Encoder(spaces, s).importEntry))
      if m.funcs.nonEmpty then
        out.section(SectionId.Function)(s => s.vec(m.funcs)(f => s.u32(spaces.tpe(f.typeUse.typeIdx))))
      if m.memories.nonEmpty then
        out.section(SectionId.Memory)(s => s.vec(m.memories)(mem => Encoder(spaces, s).memType(mem.memType)))
      if m.tags.nonEmpty then
        out.section(SectionId.Tag)(s => s.vec(m.tags)(t => Encoder(spaces, s).tagType(t.typeUse)))
      if m.globals.nonEmpty then out.section(SectionId.Global)(s => s.vec(m.globals)(Encoder(spaces, s).globalDef))
      // * The text format declares each export inline on its entity; the printer writes the tags, then the globals,
      // * then the functions, and the exports are listed in that order.
      val exports =
        m.tags.iterator.map(t => (t.exportName, ExternKind.Tag, spaces.tag(TagIdx(t.id))))
          ++ m.globals.iterator.map(g => (g.exportName, ExternKind.Global, spaces.global(GlobalIdx(g.id))))
          ++ m.funcs.iterator.map(f => (f.exportName, ExternKind.Func, spaces.func(FuncIdx(f.id))))
      val exportEntries = exports.toVector
      if exportEntries.nonEmpty then
        out.section(SectionId.Export): s =>
          s.vec(exportEntries): (name, kind, index) =>
            s.name(name)
            s.byte(kind)
            s.u32(index)
      if m.elems.nonEmpty then out.section(SectionId.Element)(s => s.vec(m.elems)(Encoder(spaces, s).elemSegment))
      if m.funcs.nonEmpty then out.section(SectionId.Code)(s => s.vec(m.funcs)(Encoder(spaces, s).funcBody))
      if m.data.nonEmpty then out.section(SectionId.Data)(s => s.vec(m.data)(Encoder(spaces, s).dataSegment))

    // ===== Types =====

    def typeSection(groups: Vector[WasmModule.RecGroup]): Unit =
      out.vec(groups): group =>
        group.members match
          // * A definition outside a `rec` form is a recursion group of its own; the binary format encodes it as a
          // * bare subtype, matching the printer's form.
          case Seq(member) => subType(member.compType)
          case members =>
            out.byte(0x4e)
            out.vec(members)(member => subType(member.compType))

    /** Encodes a type definition in the form the printer writes it, which determines its type identity. */
    def subType(ct: CompType): Unit = ct match
      case st: StructType =>
        // * The printer writes a struct type as a bare `(struct ...)` only when it is final and has no supertypes;
        // * otherwise it writes `(sub ...)` or `(sub final ...)` with its supertypes, possibly none.
        if st.parents.nonEmpty || !st.isFinal then
          out.byte(if st.isFinal then 0x4f else 0x50)
          out.vec(st.parents)(p => out.u32(spaces.tpe(p)))
        compType(st)
      // * The printer writes function and array types bare, i.e. final without supertypes.
      case ft: FunctionType => compType(ft)
      case at: ArrayType => compType(at)

    def compType(ct: CompType): Unit = ct match
      case FunctionType(SignatureType(params, results)) =>
        out.byte(0x60)
        out.vec(params)(p => valType(p.valtype))
        out.vec(results)(r => valType(r.valtype))
      case st: StructType =>
        out.byte(0x5f)
        out.vec(st.fields)(entry => fieldType(entry._2.ty, entry._2.mutable))
      case ArrayType(elemType, mutable) =>
        out.byte(0x5e)
        fieldType(elemType, mutable)

    def fieldType(ty: ValType, mutable: Bool): Unit =
      valType(ty)
      out.byte(if mutable then 0x01 else 0x00)

    def valType(ty: ValType): Unit = ty match
      case I32Type => out.byte(0x7f)
      case I64Type => out.byte(0x7e)
      case F32Type => out.byte(0x7d)
      case F64Type => out.byte(0x7c)
      case V128Type => lastWords("The binary encoder does not support the `v128` type")
      case rt: RefType => refType(rt)

    /** Encodes a reference type in its long form, a nullability prefix followed by the heap type. The binary format
      * also has single-byte shorthands for nullable references to abstract heap types; they denote the same types,
      * and the long form is used throughout for uniformity.
      */
    def refType(rt: RefType): Unit =
      out.byte(if rt.nullable then 0x63 else 0x64)
      heapType(rt.heapType)

    def heapType(ht: HeapType): Unit = ht match
      case HeapType.Func => out.byte(0x70)
      case HeapType.Ext => out.byte(0x6f)
      case HeapType.Any => out.byte(0x6e)
      case HeapType.Eq => out.byte(0x6d)
      case HeapType.I31 => out.byte(0x6c)
      case HeapType.Struct => out.byte(0x6b)
      case HeapType.Array => out.byte(0x6a)
      case HeapType.None => out.byte(0x71)
      case HeapType.NoExt => out.byte(0x72)
      case HeapType.NoFunc => out.byte(0x73)
      // * A type index is a non-negative `s33`, which keeps it apart from the abstract heap types, whose single-byte
      // * encodings read as negative `s33` values.
      case idx: TypeIdx => out.s33(spaces.tpe(idx).toLong)

    def memType(mt: MemType): Unit = mt.addrType match
      case AddrType.i32 => mt.lim.max match
        case N =>
          out.byte(0x00)
          out.u32(mt.lim.min)
        case S(max) =>
          out.byte(0x01)
          out.u32(mt.lim.min)
          out.u32(max)
      case AddrType.i64 => lastWords("The binary encoder does not support 64-bit memories")

    def globalType(gt: GlobalType): Unit =
      valType(gt.valType)
      out.byte(if gt.mutable then 0x01 else 0x00)

    /** Encodes a tag type: the exception attribute `0x00` followed by the tag's function type. */
    def tagType(tu: TypeUse): Unit =
      out.byte(0x00)
      out.u32(spaces.tpe(tu.typeIdx))

    // ===== Module fields =====

    def importEntry(imp: Import[?]): Unit =
      out.name(imp.module)
      out.name(imp.name)
      imp.externType match
        case f: ExternType.Func =>
          out.byte(ExternKind.Func)
          out.u32(spaces.tpe(f.typeUse.typeIdx))
        case mem: ExternType.Mem =>
          out.byte(ExternKind.Mem)
          memType(mem.memType)
        case g: ExternType.Global =>
          out.byte(ExternKind.Global)
          globalType(g.globalType)
        case t: ExternType.Tag =>
          out.byte(ExternKind.Tag)
          tagType(t.typeUse)

    def globalDef(g: WasmModule.GlobalDef): Unit =
      globalType(g.globalType)
      constExpr(g.init)

    def elemSegment(seg: ElemSegment): Unit =
      // * The printer abbreviates a list of `ref.func` instructions as `func` followed by the function indices; the
      // * binary format's counterpart of that abbreviation is the segment forms with the element kind `0x00` and a
      // * vector of function indices, which the specification defines with the same element type. Any other list is
      // * written with its reference type and one expression per element.
      val (refTy, items) = seg.elemlist
      val funcRefs = items.collect:
        case FoldedInstr(op = Op.RefFunc, instrargs = Seq(Imm.Idx(idx: FuncIdx))) => idx
      val abbreviated = funcRefs.sizeCompare(items) == 0
      def elements(): Unit =
        if abbreviated then
          out.byte(0x00)
          out.vec(funcRefs)(f => out.u32(spaces.func(f)))
        else
          refType(refTy)
          out.vec(items)(constExpr)
      seg match
        case _: ElemSegment.Passive =>
          out.u32(if abbreviated then 1 else 5)
          elements()
        case active: ElemSegment.Active =>
          // * The printer writes no table use, which denotes table 0; the forms with an explicit table index are used
          // * so that the element type is always written out.
          out.u32(if abbreviated then 2 else 6)
          out.u32(0)
          constExpr(active.offset)
          elements()
        case _: ElemSegment.Declare =>
          out.u32(if abbreviated then 3 else 7)
          elements()

    def dataSegment(seg: DataSegment): Unit = seg match
      case passive: DataSegment.Passive =>
        out.u32(1)
        dataBytes(passive.bytes)
      case active: DataSegment.Active =>
        active.memuse match
          // * The printer writes no memory use, which denotes memory 0.
          case N => out.u32(0)
          case S(MemUse(memidx)) =>
            out.u32(2)
            out.u32(spaces.mem(memidx))
        constExpr(active.offset)
        dataBytes(active.bytes)

    def dataBytes(bytes: ArraySeq[Byte]): Unit =
      out.u32(bytes.length)
      out.bytes(bytes)

    def funcBody(f: WasmModule.FuncDef): Unit =
      out.sized: s =>
        val body = Encoder(spaces, s)
        // * Locals are declared in runs of consecutive locals of the same type, each run as a count and a type.
        val runs = f.locals.foldLeft(Vector.empty[(Int, ValType)]):
          case (acc :+ ((count, ty)), local) if local.valType == ty => acc :+ (count + 1, ty)
          case (acc, local) => acc :+ (1, local.valType)
        s.vec(runs): (count, ty) =>
          s.u32(count)
          body.valType(ty)
        val code = InstrEncoder(spaces, spaces.locals(f), s)
        f.body.foreach(code.instr(_, Nil))
        s.byte(End)

    /** Encodes a constant expression, which has no locals and no enclosing labels. */
    def constExpr(e: Expr): Unit =
      InstrEncoder(spaces, NoLocals, out).instr(e, Nil)
      out.byte(End)
  end Encoder

  /** The local index space of a constant expression, which has no locals. */
  private object NoLocals extends (LocalIdx => Int):
    def apply(idx: LocalIdx): Int =
      lastWords(s"Local `${WatPrinter.show(idx)}` referenced in a constant expression")

  /** Encodes the instructions of one function body or constant expression.
    *
    * A folded instruction lists its operands as `stackargs`, which are encoded before it (a post-order walk), except
    * for structured instructions, whose `stackargs` are their bodies:
    *   - `block` and `loop`: every `stackargs` element is an instruction of the body, encoded after the opcode and
    *     block type and followed by `end`;
    *   - `if`: the first element is the condition, an operand encoded before the opcode; the second is a `then`
    *     pseudo-instruction whose single `stackargs` element is the then-arm, and the optional third an `else`
    *     pseudo-instruction holding the else-arm, preceded by the `else` delimiter. A single `end` follows the arms.
    *
    * @param labels
    *   The labels of the enclosing structured instructions, innermost first: the name a `block` or `loop` binds, or
    *   `N` for an unnamed one; a branch to a label is encoded as the position of its innermost binding in this list.
    */
  private final class InstrEncoder(spaces: IndexSpaces, locals: LocalIdx => Int, out: ByteSink):
    private val types = Encoder(spaces, out)

    def instr(i: FoldedInstr, labels: Ls[Opt[Str]]): Unit = i.op match
      case Op.Block | Op.Loop =>
        val (label, results) = i.instrargs match
          case Seq(Imm.LabelDef(label), Imm.BlockTy(results)) => (S(label), results)
          case Seq(Imm.BlockTy(results)) => (N, results)
          case _ => malformed(i)
        opcode(i)
        blockType(results, i)
        i.stackargs.foreach(instr(_, label :: labels))
        out.byte(End)
      case Op.If =>
        val results = i.instrargs match
          case Seq(Imm.BlockTy(results)) => results
          case _ => malformed(i)
        val (condition, thenArm, elseArm) = i.stackargs match
          case Seq(condition, thenArm @ FoldedInstr(op = Op.Then)) => (condition, thenArm, N)
          case Seq(condition, thenArm @ FoldedInstr(op = Op.Then), elseArm @ FoldedInstr(op = Op.Else)) =>
            (condition, thenArm, S(elseArm))
          case _ => malformed(i)
        instr(condition, labels)
        opcode(i)
        blockType(results, i)
        // * An `if` opens a label level that has no name in this backend: a branch cannot target it by name, but it
        // * counts towards the depth of every label outside it.
        val inner = N :: labels
        arm(thenArm, inner)
        elseArm.foreach: elseArm =>
          out.byte(ElseDelimiter)
          arm(elseArm, inner)
        out.byte(End)
      case Op.Then | Op.Else => lastWords(s"`${i.mnemonic}` arm outside of an `if`: ${WatPrinter.show(i)}")
      case Op.Unreachable | Op.Nop | Op.Return | Op.Drop | Op.RefIsNull | Op.RefEq | Op.ArrayLen | Op.RefI31
          | Op.I31GetS | Op.I31GetU
          | Op.I32Eqz | Op.I32Eq | Op.I32Ne | Op.I32LtS | Op.I32GtS | Op.I32LeS | Op.I32GeS | Op.I32GeU
          | Op.I64Eqz | Op.I64Eq | Op.I64Ne | Op.I64LtS | Op.I64GtS | Op.I64LeS | Op.I64GeS | Op.I64GeU
          | Op.F32Eq | Op.F32Ne | Op.F32Lt | Op.F32Gt | Op.F32Le | Op.F32Ge
          | Op.F64Eq | Op.F64Ne | Op.F64Lt | Op.F64Gt | Op.F64Le | Op.F64Ge
          | Op.I32Add | Op.I32Sub | Op.I32Mul | Op.I32DivS | Op.I32RemS | Op.I32And | Op.I32Or | Op.I32Shl
          | Op.I32ShrS | Op.I32ShrU
          | Op.I64Add | Op.I64Sub | Op.I64Mul | Op.I64DivS | Op.I64RemS | Op.I64And | Op.I64Or | Op.I64Shl
          | Op.I64ShrS | Op.I64ShrU
          | Op.F32Abs | Op.F32Neg | Op.F32Sqrt | Op.F32Add | Op.F32Sub | Op.F32Mul | Op.F32Div | Op.F32Min | Op.F32Max
          | Op.F64Abs | Op.F64Neg | Op.F64Sqrt | Op.F64Add | Op.F64Sub | Op.F64Mul | Op.F64Div | Op.F64Min | Op.F64Max
          | Op.I32WrapI64 | Op.I32ReinterpretF32 | Op.I64ReinterpretF64 | Op.F32ReinterpretI32
          | Op.F64ReinterpretI64 =>
        plain(i, labels):
          case Seq() => ()
      case Op.Br =>
        plain(i, labels):
          case Seq(Imm.LabelRef(label)) =>
            val depth = labels.indexOf(S(label))
            if depth < 0 then lastWords(s"Branch to unbound label `$label`: ${WatPrinter.show(i)}")
            out.u32(depth)
      case Op.Call | Op.RefFunc =>
        plain(i, labels):
          case Seq(Imm.Idx(f: FuncIdx)) => out.u32(spaces.func(f))
      case Op.CallRef | Op.StructNew | Op.StructNewDefault | Op.ArrayGet | Op.ArraySet =>
        plain(i, labels):
          case Seq(Imm.Idx(t: TypeIdx)) => out.u32(spaces.tpe(t))
      case Op.Throw =>
        plain(i, labels):
          case Seq(Imm.Idx(t: TagIdx)) => out.u32(spaces.tag(t))
      case Op.LocalGet | Op.LocalSet | Op.LocalTee =>
        plain(i, labels):
          case Seq(Imm.Idx(l: LocalIdx)) => out.u32(locals(l))
      case Op.GlobalGet | Op.GlobalSet =>
        plain(i, labels):
          case Seq(Imm.Idx(g: GlobalIdx)) => out.u32(spaces.global(g))
      case Op.I32Const =>
        plain(i, labels):
          case Seq(Imm.I32(value)) => out.s32(value)
      case Op.I64Const =>
        plain(i, labels):
          case Seq(Imm.I64(value)) => out.s64(value)
      // * The printer writes every NaN as `nan`, which denotes the canonical NaN with a positive sign; any other value,
      // * including `-0.0`, the infinities and the subnormals, keeps its exact bits.
      case Op.F32Const =>
        plain(i, labels):
          case Seq(Imm.F32(value)) =>
            out.f32(if value.isNaN then CanonicalNaN32 else java.lang.Float.floatToIntBits(value))
      case Op.F64Const =>
        plain(i, labels):
          case Seq(Imm.F64(value)) =>
            out.f64(if value.isNaN then CanonicalNaN64 else java.lang.Double.doubleToLongBits(value))
      case Op.RefNull =>
        plain(i, labels):
          case Seq(Imm.Heap(ht)) => types.heapType(ht)
      case Op.StructGet | Op.StructSet =>
        plain(i, labels):
          case Seq(Imm.Idx(t: TypeIdx), Imm.Idx(f: FieldIdx)) =>
            out.u32(spaces.tpe(t))
            out.u32(spaces.field(t, f))
      case Op.ArrayNewFixed =>
        plain(i, labels):
          case Seq(Imm.Idx(t: TypeIdx), Imm.Count(count)) =>
            out.u32(spaces.tpe(t))
            out.u32(count)
      case Op.RefTest | Op.RefCast =>
        plain(i, labels):
          case Seq(Imm.Ref(rt)) => types.heapType(rt.heapType)

    /** Encodes a non-structured instruction: its operands, its opcode, then its immediates as written by `imms`, which
      * accepts the shapes of immediates that the instruction's operator takes.
      */
    private def plain(i: FoldedInstr, labels: Ls[Opt[Str]])(imms: PartialFunction[Seq[Imm], Unit]): Unit =
      i.stackargs.foreach(instr(_, labels))
      opcode(i)
      imms.applyOrElse(i.instrargs, _ => malformed(i))

    private def arm(a: FoldedInstr, labels: Ls[Opt[Str]]): Unit =
      if a.instrargs.nonEmpty then malformed(a)
      a.stackargs.foreach(instr(_, labels))

    /** Encodes the block type of a structured instruction with the given results. */
    private def blockType(results: Seq[Result], i: FoldedInstr): Unit = results match
      case Seq() => out.byte(0x40)
      case Seq(Result(ty)) => types.valType(ty)
      // * A multi-result block type refers to a function type in the type section, which the module would need to
      // * declare; the builder emits no such block, so none is synthesised here.
      case _ => lastWords(s"The binary encoder does not support multi-result blocks: ${WatPrinter.show(i)}")

    private def opcode(i: FoldedInstr): Unit = i.op.encoding match
      case OpEncoding.Single(code) => out.byte(code)
      case OpEncoding.Prefixed(prefix, sub) =>
        out.byte(prefix)
        out.u32(sub)
      // * `ref.test` and `ref.cast` have one opcode per nullability of the target type, whose immediate is then only
      // * the heap type.
      case OpEncoding.PrefixedByNullability(prefix, nonNullable, nullable) => i.instrargs match
        case Seq(Imm.Ref(rt)) =>
          out.byte(prefix)
          out.u32(if rt.nullable then nullable else nonNullable)
        case _ => malformed(i)
      case OpEncoding.IfArm => lastWords(s"`${i.mnemonic}` has no encoding of its own: ${WatPrinter.show(i)}")

    private def malformed(i: FoldedInstr): Nothing =
      lastWords(s"Malformed `${i.mnemonic}` instruction: ${WatPrinter.show(i)}")
  end InstrEncoder
end BinaryEncoder
