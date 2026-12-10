package hkmc2
package codegen
package wasm

import hkmc2.utils.*, shorthands.*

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
)

object WasmModule:

  /** A type definition. */
  final case class TypeDef(id: SymIdx, compType: CompType)

  /** A recursion group of type definitions. A group of a single definition is declared without `rec`. */
  final case class RecGroup(members: Vector[TypeDef])

  /** An exception tag definition, whose payload is described by the function type `typeUse`. */
  final case class TagDef(id: SymIdx, exportName: Str, typeUse: TypeUse)

  /** A global definition, initialized by the constant expression `init`. */
  final case class GlobalDef(id: SymIdx, exportName: Str, globalType: GlobalType, init: Expr)

  /** A linear memory definition. */
  final case class MemDef(id: SymIdx, memType: MemType)

  /** A local variable of a function, other than its parameters. */
  final case class Local(id: SymIdx, valType: ValType)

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
  )
end WasmModule
