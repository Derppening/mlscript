package hkmc2
package codegen
package wasm

import hkmc2.utils.*, shorthands.*

import document.*

/** A complete Wasm module, as built by [[WasmBuilder]] and read by its serializers.
  *
  * The module is an immutable value that refers to no builder state. Each sequence lists its entities in the order in
  * which the module declares them, which also numbers the module's index spaces: the imports of a kind precede the
  * definitions of that kind, types are numbered in the order of their recursion groups, and a function's parameters
  * precede its locals.
  */
final case class WasmModule(
    types: Vector[WasmModule.RecGroup],
    funcImports: Vector[Import[ExternType.Func]],
    globalImports: Vector[Import[ExternType.Global]],
    memImports: Vector[Import[ExternType.Mem]],
    tagImports: Vector[Import[ExternType.Tag]],
    tags: Vector[WasmModule.TagDef],
    globals: Vector[WasmModule.GlobalDef],
    memories: Vector[WasmModule.MemDef],
    funcs: Vector[WasmModule.FuncDef],
    data: Vector[DataSegment],
    elems: Vector[ElemSegment],
) extends ToWat:

  def toWat: Document =
    val imports: Iterator[Import[?]] = funcImports.iterator ++ globalImports ++ memImports ++ tagImports
    doc"(module #{  # ${
        (
          types.iterator.map(_.toWat)
            ++ imports.map(_.toWat)
            ++ tags.iterator.map(_.toWat)
            ++ globals.iterator.map(_.toWat)
            ++ memories.iterator.map(_.toWat)
            ++ funcs.iterator.map(_.toWat)
            ++ data.iterator.map(_.toWat)
            ++ elems.iterator.map(_.toWat)
        ).toSeq.mkDocument(doc" # ")
      } #} )"
end WasmModule

object WasmModule:

  /** A type definition. */
  final case class TypeDef(id: SymIdx, compType: CompType) extends ToWat:
    def toWat: Document = doc"(type ${id.toWat} ${compType.toWat})"

  /** A recursion group of type definitions. A group of a single definition is declared without `rec`. */
  final case class RecGroup(members: Vector[TypeDef]) extends ToWat:
    def toWat: Document = members match
      case Seq(member) => member.toWat
      case _ => doc"(rec #{  # ${members.map(_.toWat).mkDocument(doc" # ")} #} )"

  /** An exception tag definition, whose payload is described by the function type `typeUse`. */
  final case class TagDef(id: SymIdx, exportName: Str, typeUse: TypeUse) extends ToWat:
    def toWat: Document =
      doc"""(tag ${id.toWat} (export "$exportName") ${typeUse.toWat})"""

  /** A global definition, initialized by the constant expression `init`. */
  final case class GlobalDef(id: SymIdx, exportName: Str, globalType: GlobalType, init: Expr) extends ToWat:
    def toWat: Document =
      doc"""(global ${id.toWat} (export "$exportName") ${globalType.toWat} ${init.toWat})"""

  /** A linear memory definition. */
  final case class MemDef(id: SymIdx, memType: MemType) extends ToWat:
    def toWat: Document = doc"(memory ${id.toWat} ${memType.toWat})"

  /** A local variable of a function, other than its parameters. */
  final case class Local(id: SymIdx, valType: ValType) extends ToWat:
    def toWat: Document = doc"(local ${id.toWat} ${valType.toWat})"

  /** A function definition.
    *
    * @param typeUse
    *   The function's type in the module's type section.
    * @param signature
    *   The function's parameters, with their identifiers, and its results; it matches the type of `typeUse`.
    * @param body
    *   The instructions of the function body. The last one leaves the function's results or transfers control.
    */
  final case class FuncDef(
      id: SymIdx,
      exportName: Str,
      typeUse: TypeUse,
      signature: SignatureType,
      locals: Vector[Local],
      body: Seq[Expr],
  ) extends ToWat:
    def toWat: Document =
      doc"""(func ${id.toWat} (export "$exportName") ${typeUse.toWat}${
          signature.toWat.surroundUnlessEmpty(doc" ")
        } #{ ${
          locals.map(_.toWat).mkDocument(doc" # ").surroundUnlessEmpty(doc" # ")
        } # ${body.map(_.toWat).mkDocument(doc" # ")} #} )"""
end WasmModule
