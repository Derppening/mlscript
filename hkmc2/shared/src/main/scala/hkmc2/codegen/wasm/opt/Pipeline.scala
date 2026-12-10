package hkmc2
package codegen
package wasm
package opt

import hkmc2.utils.*, shorthands.*

/** A named transformation of a [[WasmModule]] that preserves the module's behaviour, its type definitions and its
  * imports and exports.
  */
final case class Pass(name: Str, run: WasmModule => WasmModule)

/** An ordered list of passes, each of which runs once, in order, on the module the previous one returns. */
final case class Pipeline(passes: Ls[Pass]):
  def apply(module: WasmModule): WasmModule = passes.foldLeft(module)((m, pass) => pass.run(m))

object Pipeline:
  /** The pipeline that returns every module unchanged. */
  val empty: Pipeline = Pipeline(Nil)

  /** The passes of [[Passes]], in the order in which they run. */
  val default: Pipeline = Pipeline(Passes.redundantCasts :: Passes.tailReturns :: Passes.unneededDeclarations :: Nil)

  /** The pipeline that `config` selects: [[default]] if its `wasmOpt` optimization is enabled, otherwise [[empty]]. */
  def forConfig(config: Config): Pipeline = if config.wasmOpt then default else empty
end Pipeline
