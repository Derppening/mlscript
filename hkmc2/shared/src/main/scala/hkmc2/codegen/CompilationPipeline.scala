package hkmc2
package codegen

import hkmc2.utils.*, shorthands.*
import utils.*

import hkmc2.Config
import hkmc2.Message.MessageContext
import hkmc2.semantics.{Annot, BlockMemberSymbol}
import hkmc2.semantics.Elaborator.{Ctx, State}
import hkmc2.semantics.SymbolPrinter
import hkmc2.utils.TL

import scala.collection.mutable.HashSet

class CompilationPipeline(using Config, Raise, State, Ctx, SymbolPrinter):
  
  def preOptimizeHook(prog: Program) = ()
  
  def passHook(passName: Str, before: Program, after: Program) = ()
  
  /** Extra symbols the optimization passes must not eliminate, computed from the program as it
    * enters those passes, ie once the mandatory lowering passes and the first tail-call
    * optimization have run and the definitions that make up the compilation unit are settled.
    * Static module compilation uses this to keep such definitions alive as a private ABI:
    * another compilation unit may inline a body of this one that still refers to them. */
  def extraSymbolsToPreserveFrom(prog: Program): Set[ScopedSymbol] = Set.empty
  
  private inline def blockPass(inline pass: Block => Block)(prog: Program): Program =
    val blk = pass(prog.main)
    if blk is prog.main then prog else Program(prog.imports, blk)
  
  def run(prog: Program, printer: Program => Str, symbolsToPreserve: Set[ScopedSymbol], otl: TL)(using TL): Program =
    var result = prog
    inline def runPass(passName: Str)(inline transform: Program => Program) =
      val before = result
      result = transform(before)
      passHook(passName, before, result)
    
    runPass("LambdaRewriter")(LambdaRewriter.desugar)
    // Deforestation requires lifted definitions. Handler lowering also needs
    // nested definitions lifted before computing saved locals and resumption calls.
    runPass("Lifter"): prog =>
      if config.liftDefns.isDefined || config.deforest.isDefined then
        if config.deforest.isDefined && config.liftDefns.isEmpty then
          import hkmc2.Message.MessageContext
          raise:
            WarningReport:
              msg"The deforestation optimization requires definition lifting to be enabled." ->
              N :: Nil
        blockPass(Lifter(_).transform)(prog)
      else prog
    runPass("Deforest"): prog =>
      val outerTl = tl
      config.deforest match
        case None => prog
        case Some(dCfg) =>
          flowAnalysis.FlowAnalysis.mkTraceLogger(dCfg.config, "deforest > ", outerTl.sink)(using outerTl.debugPrinter).givenIn:
            deforest.Deforest(prog, additionalTopLevelSymbols =
              symbolsToPreserve.collect{case s: semantics.LocalVarSymbol => s})
    runPass("HandlerLowering"): prog =>
      HandlerLowering(new HandlerPaths, config.effectHandlers).translateProgram(prog)
    // Create wrapper-local async thunks after handler lowering has recorded the
    // source function's argument lists and receiver for resumption.
    runPass("AsyncLowering")(AsyncLowering().transform)
    runPass("Flattening")(blockPass(_.flattened))
    runPass("BufferableTransform")(BufferableTransform().transform)
    runPass("MergeMatchArmTransformer")(MergeMatchArmTransformer.applyProgram)
    runPass("FirstClassFunctionTransformer"): prog =>
      if config.funcToCls then
        blockPass(FirstClassFunctionTransformer().transform(_))(prog)
      else prog
    runPass("Lifter"): prog =>
      if config.funcToCls then
        blockPass(Lifter(_).transform)(prog)
      else prog
    runPass("ClassParamFlattener")(ClassParamFlattener.apply)
    runPass("ReflectionInstrumenter")(ReflectionInstrumenter(using summon).apply)
    if !config.funcToCls && config.target.isInstanceOf[CompilationTarget.JS] then
      CompilationPipeline.visitRscFunctionValues(result.main)(
        onFunDefn = (_, loc) =>
          raise(WarningReport(
            msg"Reference counting for resource function values is not implemented yet." -> loc :: Nil,
            source = Diagnostic.Source.Compilation)),
        onPartialCall = call =>
          raise(WarningReport(
            msg"Reference counting for resource function values is not implemented yet." -> call.toLoc :: Nil,
            source = Diagnostic.Source.Compilation)),
      )
    preOptimizeHook(result)
    
    // * We run this pass here first, before inlining so that the @tailrec/@tailcall annotations
    // * can be properly checked.
    runPass("TailRecOpt")(TailRecOpt(true).transform)
    
    val preservedSymbols = symbolsToPreserve ++ extraSymbolsToPreserveFrom(result)
    
    // TODO: can be more aggressive to add another blksimplifier here,
    // which can simplify the variables in branch bodies,
    // see hkmc2/shared/src/test/mlscript/dead-param-elim/todos.mls
    
    runPass("FlowAnalysisBasedRewrite")(otl.givenIn(FlowAnalysisBasedRewrite.apply))
    
    runPass("WorkerWrapper")(WorkerWrapper(preservedSymbols, otl, printer))
    
    // * The simplifier is instantiated once and applied twice below so that both passes draw from
    // * a single automatic-inlining growth budget for this compilation unit.
    val simplifier = BlockSimplifier(preservedSymbols, otl, printer)
    
    // * First simplification pass
    runPass("BlockSimplifier 1")(simplifier.apply)
    
    // * More tailrec opportunities might be revealed after WorkerWrapper + BlockSimplifier,
    // * which might bring split curried recursive calls (such as those coming out of Deforest + EtaExpansion)
    // * into proper tail positions.
    runPass("TailRecOpt")(TailRecOpt(false).transform)
    
    // * Final simplification pass
    runPass("BlockSimplifier 2")(simplifier.apply)
    
    result


object CompilationPipeline:
  /** Visits each source-level resource function value (`FunDefn` with `@rsc`) and
    * resource partial application (`Call` with `call.rsc`) in `block`, deduplicating
    * the lifted implementation/wrapper pair and synthetic call emitted by `Lifter`.
    */
  def visitRscFunctionValues(block: Block)(
    onFunDefn: (FunDefn, Opt[Loc]) => Unit,
    onPartialCall: Call => Unit,
  ): Unit =
    val rscFunSyms = HashSet.empty[BlockMemberSymbol]
    val reportedRscLocs = HashSet.empty[Loc]
    new BlockTraverser:
      applyBlock(block)
      override def applyFunDefn(fun: FunDefn) =
        if fun.rsc then
          rscFunSyms += fun.sym
          val loc = fun.annotations.collectFirst:
            case a @ Annot.Resource(S(true)) => a.toLoc
          .flatten
          // Lifting a capturing resource lambda copies `@rsc` onto both the lifted implementation and its
          // partial-application wrapper with the same location.
          // Only run `onFunDefn` once for source lambda by deduplicating on the location of the lambda.
          if loc.forall(reportedRscLocs.add) then
            onFunDefn(fun, loc)
        super.applyFunDefn(fun)
      override def applyResult(r: Result): Unit =
        r match
          case call: Call if call.rsc =>
            // Skip the synthetic partial application emitted by `Lifter` for a capturing resource lambda, whose
            // definition was already visited above.
            val isLiftedRscLambda = call.fun match
              case Value.MemberRef(l, _) => rscFunSyms.contains(l)
              case _ => false
            if !isLiftedRscLambda then
              onPartialCall(call)
          case _ => ()
        super.applyResult(r)
