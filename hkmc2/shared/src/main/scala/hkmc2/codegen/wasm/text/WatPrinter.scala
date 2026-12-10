package hkmc2
package codegen
package wasm
package text

import hkmc2.utils.*, shorthands.*

import document.*

import scala.collection.immutable.ArraySeq

/** Renders the Wasm model in the WebAssembly text format (WAT); the only code that knows WAT syntax.
  *
  * [[module]] renders a complete [[WasmModule]]. [[show]] renders a single type, composite type, instruction or index,
  * e.g. for diagnostics.
  */
object WatPrinter:

  /** The model nodes that [[show]] renders on their own. */
  type Node = Type | CompType | Expr | CtxIdx | SymIdx

  /** Renders the module `m`. */
  def module(m: WasmModule): Document =
    val imports: Iterator[Import[?]] = m.funcImports.iterator ++ m.globalImports ++ m.memImports ++ m.tagImports
    // * `#{  #` is the nesting marker ` #{ ` followed by the break marker ` # ` (each marker includes its spaces): the
    // * entities start on a new, indented line. `recGroup` lays out its members the same way.
    doc"(module #{  # ${
        (
          m.types.iterator.map(recGroup)
            ++ imports.map(importDoc)
            ++ m.tags.iterator.map(tagDef)
            ++ m.globals.iterator.map(globalDef)
            ++ m.memories.iterator.map(memDef)
            ++ m.funcs.iterator.map(funcDef)
            ++ m.data.iterator.map(dataSegment)
            ++ m.elems.iterator.map(elemSegment)
        ).toSeq.mkDocument(doc" # ")
      } #} )"

  /** Renders `node` as a string without a line width limit. */
  def show(node: Node): Str =
    val rendered = node match
      case ty: Type => tpe(ty)
      case ct: CompType => compType(ct)
      case i: FoldedInstr => instr(i)
      case idx: CtxIdx => ctxIdx(idx)
      case id: SymIdx => symIdx(id)
    rendered.mkString()

  extension (doc: Document)
    /** Surrounds a document by the given `prefix` and `suffix`, unless the document is empty. */
    private def surroundUnlessEmpty(
        prefix: => Document = Document.empty,
        postfix: => Document = Document.empty,
    ): Document =
      doc.optionUnless(_.isEmpty).fold(doc): doc =>
        doc"$prefix$doc$postfix"

  private def tpe(ty: Type): Document = ty match
    case I32Type => doc"i32"
    case I64Type => doc"i64"
    case F32Type => doc"f32"
    case F64Type => doc"f64"
    case V128Type => doc"v128"
    case UnreachableType => throw UnsupportedOperationException(
        s"${ty.toString} is a compiler-internal type and cannot be converted to WAT",
      )
    case RefType(heapType, nullable) =>
      doc"(ref${if nullable then " null" else ""} ${heap(heapType)})"

  private def heap(ht: HeapType): Document = ht match
    case HeapType.Func => doc"func"
    case HeapType.Ext => doc"extern"
    case HeapType.Any => doc"any"
    case HeapType.Eq => doc"eq"
    case HeapType.I31 => doc"i31"
    case HeapType.Struct => doc"struct"
    case HeapType.Array => doc"array"
    case HeapType.None => doc"none"
    case HeapType.NoExt => doc"noextern"
    case HeapType.NoFunc => doc"nofunc"
    case idx: TypeIdx => ctxIdx(idx)

  private def symIdx(id: SymIdx): Document = doc"$$${id.id}"

  private def ctxIdx(idx: CtxIdx): Document = idx.index match
    case id: SymIdx => symIdx(id)

  private def typeUse(tu: TypeUse): Document = doc"(type ${ctxIdx(tu.typeIdx)})"

  private def param(p: Param): Document = doc"(param ${symIdx(p.id)} ${tpe(p.valtype)})"

  private def result(r: Result): Document = doc"(result ${tpe(r.valtype)})"

  private def signature(sig: SignatureType): Document =
    (sig.params.map(param) ++ sig.results.map(result)).mkDocument(doc" ")

  private def field(f: Field, offset: Int): Document =
    doc"(field ${ctxIdx(f.index(offset))} ${if f.mutable then doc"(mut ${tpe(f.ty)})" else tpe(f.ty)})"

  private def compType(ct: CompType): Document = ct match
    case FunctionType(sigType) =>
      doc"(func${signature(sigType).surroundUnlessEmpty(doc" ")})"
    case st: StructType =>
      val fieldDocs = st.fields.iterator.zipWithIndex.map((entry, offset) => field(entry._2, offset))
      val structDoc = doc"(struct${fieldDocs.mkDocument(doc" ").surroundUnlessEmpty(doc" ")})"
      if st.parents.isEmpty && st.isFinal then
        structDoc
      else
        doc"(sub${
            if st.isFinal then doc" final" else doc""
          }${
            st.parents.map(ctxIdx).mkDocument(doc" ").surroundUnlessEmpty(doc" ")
          } $structDoc)"
    case ArrayType(elemType, mutable) =>
      val elemDoc = if mutable then doc"(mut ${tpe(elemType)})" else tpe(elemType)
      doc"(array ${elemDoc})"

  private def addrType(at: AddrType): Document = at match
    case AddrType.i32 => doc"i32"
    case AddrType.i64 => doc"i64"

  private def limits(lim: Limits): Document = doc"${lim.min}${lim.max.fold(doc"")(max => doc" $max")}"

  private def memType(mt: MemType): Document =
    doc"${mt.addrType.optionIf(_ != AddrType.i32).fold(doc"")(at => doc"${addrType(at)} ")}${limits(mt.lim)}"

  private def globalType(gt: GlobalType): Document =
    if gt.mutable then doc"(mut ${tpe(gt.valType)})"
    else tpe(gt.valType)

  private def externType(et: ExternType): Document = et match
    case mem: ExternType.Mem => doc"""(memory ${symIdx(mem.id)} ${memType(mem.memType)})"""
    case func: ExternType.Func => doc"""(func ${symIdx(func.id)} ${typeUse(func.typeUse)})"""
    case global: ExternType.Global => doc"""(global ${symIdx(global.id)} ${globalType(global.globalType)})"""
    case tag: ExternType.Tag => doc"(tag ${symIdx(tag.id)} ${typeUse(tag.typeUse)})"

  private def importDoc(imp: Import[?]): Document =
    doc"""(import "${imp.module}" "${imp.name}" ${externType(imp.externType)})"""

  private def memUse(mu: MemUse): Document = doc"(memory ${ctxIdx(mu.memidx)})"

  /** Renders `bytes` as a WAT string literal, escaping every byte. */
  private def dataBytes(bytes: ArraySeq[Byte]): Str =
    s"\"${bytes.iterator.map(b => f"\\${b & 0xff}%02x").mkString}\""

  private def dataSegment(seg: DataSegment): Document = seg match
    case passive: DataSegment.Passive =>
      doc"(data ${symIdx(passive.id)} ${dataBytes(passive.bytes)})"
    case active: DataSegment.Active =>
      doc"(data ${symIdx(active.id)}${
          active.memuse.fold(doc"")(memuse => doc" ${memUse(memuse)}")
        } ${instr(active.offset)} ${dataBytes(active.bytes)})"

  /** Applies abbreviations on the `elemlist` if a simpler replacement is available. */
  private def elemList(elemlist: RefType -> Seq[Expr]): Document =
    val funcRefs = elemlist._2.collect:
      case FoldedInstr(op = Op.RefFunc, instrargs = Seq(Imm.Idx(idx: FuncIdx))) => idx
    if funcRefs.sizeCompare(elemlist._2) == 0 then
      doc"func${funcRefs.map(ctxIdx).mkDocument(doc" ").surroundUnlessEmpty(doc" ")}"
    else
      doc"${tpe(elemlist._1)}${elemlist._2.map(instr).mkDocument(doc" ").surroundUnlessEmpty(doc" ")}"

  private def elemSegment(seg: ElemSegment): Document = seg match
    case passive: ElemSegment.Passive => doc"(elem ${symIdx(passive.id)} ${elemList(passive.elemlist)})"
    case active: ElemSegment.Active =>
      doc"(elem ${symIdx(active.id)} ${instr(active.offset)} ${elemList(active.elemlist)})"
    case declare: ElemSegment.Declare => doc"(elem ${symIdx(declare.id)} declare ${elemList(declare.elemlist)})"

  /** Renders `value` as a WAT floating-point literal.
    *
    * Scala's own rendering is WAT-compatible for every finite value - the two agree on decimal and exponent syntax
    * - but not for the three values that have no decimal spelling at all, which WAT writes as `inf`, `-inf` and
    * `nan`.
    */
  private def floatLit(value: Float | Double): Str =
    val widened = value match
      case f: Float => f.toDouble
      case d: Double => d
    if widened.isNaN then "nan"
    else if widened.isPosInfinity then "inf"
    else if widened.isNegInfinity then "-inf"
    // * Rendered from the operand itself rather than from `widened`, so that an `f32` is spelled in the shortest
    // * form that round-trips at *its* precision, e.g. `0.1` rather than the widened `0.10000000149011612`.
    else value.toString

  private def imm(i: Imm): Document = i match
    case Imm.Idx(idx) => ctxIdx(idx)
    case Imm.Heap(heapType) => heap(heapType)
    case Imm.Ref(refType) => tpe(refType)
    // * Renders as the empty document if there are no results, which `instr` omits with its separator.
    case Imm.BlockTy(results) => results.map(result).mkDocument(doc" ")
    case Imm.LabelDef(label) => doc"$$$label"
    case Imm.LabelRef(label) => doc"$$$label"
    case Imm.I32(value) => doc"${value.toString}"
    case Imm.I64(value) => doc"${value.toString}"
    case Imm.F32(value) => doc"${floatLit(value)}"
    case Imm.F64(value) => doc"${floatLit(value)}"
    case Imm.Count(value) => doc"$value"

  private def instr(i: FoldedInstr): Document = doc"(${i.mnemonic}${
      i.instrargs.map(imm).mkDocument(doc" ").surroundUnlessEmpty(doc" ")
    } #{ ${
      i.stackargs.map(instr).mkDocument(doc" # ").surroundUnlessEmpty(doc" # ")
    } #} )"

  private def typeDef(t: WasmModule.TypeDef): Document = doc"(type ${symIdx(t.id)} ${compType(t.compType)})"

  private def recGroup(g: WasmModule.RecGroup): Document = g.members match
    case Seq(member) => typeDef(member)
    case _ => doc"(rec #{  # ${g.members.map(typeDef).mkDocument(doc" # ")} #} )"

  private def tagDef(t: WasmModule.TagDef): Document =
    doc"""(tag ${symIdx(t.id)} (export "${t.exportName}") ${typeUse(t.typeUse)})"""

  private def globalDef(g: WasmModule.GlobalDef): Document =
    doc"""(global ${symIdx(g.id)} (export "${g.exportName}") ${globalType(g.globalType)} ${instr(g.init)})"""

  private def memDef(m: WasmModule.MemDef): Document = doc"(memory ${symIdx(m.id)} ${memType(m.memType)})"

  private def local(l: WasmModule.Local): Document = doc"(local ${symIdx(l.id)} ${tpe(l.valType)})"

  private def funcDef(f: WasmModule.FuncDef): Document =
    doc"""(func ${symIdx(f.id)} (export "${f.exportName}") ${typeUse(f.typeUse)}${
        signature(f.signature).surroundUnlessEmpty(doc" ")
      } #{ ${
        f.locals.map(local).mkDocument(doc" # ").surroundUnlessEmpty(doc" # ")
      } # ${f.body.map(instr).mkDocument(doc" # ")} #} )"""
end WatPrinter
