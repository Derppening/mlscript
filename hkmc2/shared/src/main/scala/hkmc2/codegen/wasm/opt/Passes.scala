package hkmc2
package codegen
package wasm
package opt

import hkmc2.utils.*, shorthands.*

import scala.collection.mutable

/** The optimization passes over [[WasmModule]]s. None of them changes a type definition, an import or an export. */
object Passes:

  /** Removes each `ref.cast` in a function body whose operand's static type is already a subtype of the target type
    * with the same heap type: the operand's type equals the target type, or is its non-nullable variant. The cast
    * cannot fail on such an operand, and returns it unchanged.
    *
    * The static type of a `local.get` or a `global.get` is the declared type of its local or global, and that of a
    * `ref.i31` is `(ref i31)`; any other operand's static type is its recorded result type. An operand of any other
    * static type keeps its cast, including one of a different heap type that is nonetheless a subtype of the target,
    * and one whose static type is not a single reference type.
    */
  val redundantCasts: Pass = Pass("redundant-casts", m =>
    val globalTypes = (m.globalImports.iterator.map(i => i.externType.id -> i.externType.globalType.valType)
      ++ m.globals.iterator.map(g => g.id -> g.globalType.valType)).toMap
    m.copy(funcs = m.funcs.map: f =>
      val localTypes = (f.signature.params.iterator.map(p => p.id -> p.valtype)
        ++ f.locals.iterator.map(l => l.id -> l.valType)).toMap
      // * The builder may record a supertype of an operand's Wasm type as its result type, e.g. `anyref` for a
      // * receiver parameter of a class type, which would keep casts that cannot fail.
      def staticType(operand: FoldedInstr): Opt[Type] = operand match
        case FoldedInstr(op = Op.LocalGet, instrargs = Seq(Imm.Idx(LocalIdx(id)))) => localTypes.get(id)
        case FoldedInstr(op = Op.GlobalGet, instrargs = Seq(Imm.Idx(GlobalIdx(id)))) => globalTypes.get(id)
        case FoldedInstr(op = Op.RefI31) => S(RefType(HeapType.I31, nullable = false))
        case _ => operand.resultTypes match
          case Seq(ty) => S(ty)
          case _ => N
      def removeRedundantCasts(instr: FoldedInstr): FoldedInstr =
        // * Rewriting the operands first lets a cast see the type of an operand whose own cast was removed.
        val rewritten = instr.copy(stackargs = instr.stackargs.map(removeRedundantCasts))
        rewritten match
          case FoldedInstr(op = Op.RefCast, instrargs = Seq(Imm.Ref(target)), stackargs = Seq(operand))
              if staticType(operand).exists(isSameHeapSubtype(_, target)) => operand
          case _ => rewritten
      f.copy(body = f.body.map(removeRedundantCasts))
    ))

  private def isSameHeapSubtype(operandType: Type, target: RefType): Bool = operandType match
    case RefType(heapType, nullable) => heapType == target.heapType && (target.nullable || !nullable)
    case _ => false

  /** Replaces a `return` that ends a function body with its operands, when the function's end leaves the same values:
    * the instructions before the `return` leave no values, and its operands produce as many values as the function's
    * results. Validation then requires the same types of the operands at the end as it does of the `return`.
    *
    * A `return` elsewhere, including at the end of a `block` or an `if` arm that ends the body, is kept.
    */
  val tailReturns: Pass = Pass("tail-returns", m => m.copy(funcs = m.funcs.map(removeTailReturn)))

  private def removeTailReturn(f: WasmModule.FuncDef): WasmModule.FuncDef = f.body.lastOption match
    case S(FoldedInstr(op = Op.Return, stackargs = operands))
        if f.body.init.forall(leavesNoValues)
          && operands.iterator.map(_.resultTypes.size).sum == f.signature.results.size =>
      f.copy(body = f.body.init ++ operands)
    case _ => f

  // * An instruction of the unreachable type, such as `br` or `throw`, makes the stack after it polymorphic, so the
  // * function's end cannot see a value left beneath it.
  private def leavesNoValues(instr: FoldedInstr): Bool =
    instr.resultTypes.isEmpty || instr.resultTypes == Seq(UnreachableType)

  /** Removes the declarative element segments that no `ref.func` needs.
    *
    * A `ref.func` in a function body validates only if its target occurs in the module outside the function bodies: in
    * an export, a global's initializer or an element segment. A declarative segment is kept only if it declares a
    * function that a function body references and that occurs in none of those places, nor in a segment kept before
    * it. Every function that the module defines is exported, so the segments kept declare imported functions.
    *
    * A segment is kept or removed as a whole: a segment of several functions is kept if any one of them needs it.
    */
  val unneededDeclarations: Pass = Pass("unneeded-declarations", m =>
    val referenced = m.funcs.iterator.flatMap(_.body).flatMap(funcRefs).toSet
    val declared = mutable.Set.from(
      m.funcs.iterator.map(f => FuncIdx(f.id))
        ++ m.globals.iterator.flatMap(g => funcRefs(g.init))
        ++ m.elems.iterator.flatMap:
          case active: ElemSegment.Active => funcRefs(active.offset) ++ active.elemlist._2.flatMap(funcRefs)
          case passive: ElemSegment.Passive => passive.elemlist._2.flatMap(funcRefs)
          case _: ElemSegment.Declare => Nil
    )
    m.copy(elems = m.elems.filter:
      case declare: ElemSegment.Declare =>
        val targets = declare.elemlist._2.flatMap(funcRefs)
        val needed = targets.exists(f => referenced(f) && !declared(f))
        if needed then declared ++= targets
        needed
      case _ => true
    ))

  /** The functions that `ref.func` instructions in `instr` refer to, including `instr` itself. */
  private def funcRefs(instr: FoldedInstr): Iterator[FuncIdx] = instr match
    case FoldedInstr(op = Op.RefFunc, instrargs = Seq(Imm.Idx(idx: FuncIdx))) => Iterator.single(idx)
    case _ => instr.stackargs.iterator.flatMap(funcRefs)

end Passes
