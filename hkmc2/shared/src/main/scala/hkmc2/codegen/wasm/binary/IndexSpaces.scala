package hkmc2
package codegen
package wasm
package binary

import hkmc2.utils.*, shorthands.*

import text.WatPrinter

/** The numeric indices of a [[WasmModule]]'s entities, which the binary format uses in place of symbolic identifiers.
  *
  * Indices are resolved from the module alone, in the order in which the module declares its entities:
  *   - types by their position in the flattened sequence of recursion groups;
  *   - functions, globals, memories and tags by position, with the imports of a kind before its definitions;
  *   - fields by their offset in the struct type, see [[field]];
  *   - locals by position within one function, with its parameters before its locals, see [[Locals]].
  *
  * No instruction or segment of the model refers to a data or element segment, so their indices are not resolved.
  *
  * A symbolic index that does not resolve is a compiler bug, and fails with the identifier.
  */
final class IndexSpaces(module: WasmModule):
  import IndexSpaces.numbered

  private val typeDefs: Vector[WasmModule.TypeDef] = module.types.flatMap(_.members)
  private val types = numbered("type", typeDefs.iterator.map(_.id))
  private val funcs = numbered("function", module.funcImports.iterator.map(_.externType.id) ++ module.funcs.map(_.id))
  private val globals =
    numbered("global", module.globalImports.iterator.map(_.externType.id) ++ module.globals.map(_.id))
  private val mems = numbered("memory", module.memImports.iterator.map(_.externType.id) ++ module.memories.map(_.id))
  private val tags = numbered("tag", module.tagImports.iterator.map(_.externType.id) ++ module.tags.map(_.id))

  def tpe(idx: TypeIdx): Int = IndexSpaces.resolve("type", types, idx)
  def func(idx: FuncIdx): Int = IndexSpaces.resolve("function", funcs, idx)
  def global(idx: GlobalIdx): Int = IndexSpaces.resolve("global", globals, idx)
  def mem(idx: MemIdx): Int = IndexSpaces.resolve("memory", mems, idx)
  def tag(idx: TagIdx): Int = IndexSpaces.resolve("tag", tags, idx)

  /** The definition of the type `idx`. */
  def typeDef(idx: TypeIdx): CompType = typeDefs(tpe(idx)).compType

  /** The index of `field` in the struct type `struct`: its offset, after checking that the struct type declares a
    * field of that name at that offset.
    */
  def field(struct: TypeIdx, field: FieldIdx): Int = typeDef(struct) match
    case st: StructType =>
      st.fields.lift(field.offset) match
        case S((_, declared)) if declared.id == field.name => field.offset
        case _ =>
          lastWords(s"Struct type `${WatPrinter.show(struct)}` has no field `${WatPrinter.show(field)}`")
    case other @ (_: FunctionType | _: ArrayType) =>
      lastWords(s"Field `${WatPrinter.show(field)}` selected from non-struct type `${WatPrinter.show(other)}`")

  /** The local index space of `func`. */
  def locals(func: WasmModule.FuncDef): IndexSpaces.Locals = IndexSpaces.Locals(func)
end IndexSpaces

object IndexSpaces:

  /** The local index space of one function: its parameters, then its locals. */
  final class Locals(func: WasmModule.FuncDef) extends (LocalIdx => Int):
    private val locals = numbered(
      s"local of function `${WatPrinter.show(func.id)}`",
      func.signature.params.iterator.map(_.id) ++ func.locals.iterator.map(_.id),
    )

    def apply(idx: LocalIdx): Int = resolve(s"local of function `${WatPrinter.show(func.id)}`", locals, idx)

  /** Numbers `ids` by position. A repeated identifier makes the symbolic module ambiguous, so it is rejected. */
  private def numbered(kind: Str, ids: Iterator[SymIdx]): Map[SymIdx, Int] =
    ids.zipWithIndex.foldLeft(Map.empty[SymIdx, Int]):
      case (acc, (id, i)) =>
        if acc.contains(id) then lastWords(s"Duplicate $kind identifier `${WatPrinter.show(id)}`")
        acc.updated(id, i)

  private def resolve(kind: Str, space: Map[SymIdx, Int], idx: CtxIdx): Int = idx.index match
    case id: SymIdx => space.getOrElse(id, lastWords(s"Unresolved $kind index `${WatPrinter.show(idx)}`"))
end IndexSpaces
