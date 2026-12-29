const RuntimeJS = {
  bitand(lhs, rhs) {
    return lhs & rhs;
  },
  bitnot(v) {
    return ~v;
  },
  bitor(lhs, rhs) {
    return lhs | rhs;
  },
  shl(v, sh) {
    return v << sh;
  },
  try_catch(computation, onError) {
    try { return computation() }
    catch (error) { return onError(error) }
  },
  symbols: {
    definitionMetadata: Symbol.for("mlscript.definitionMetadata"),
    prettyPrint: Symbol.for("mlscript.prettyPrint"),
    rscMarker: Symbol.for("mlscript.rscMarker"),
    rscTwin: Symbol.for("mlscript.rscTwin")
  },
  mkRscTwin(cls) {
    function T() {}
    T.prototype = cls.prototype;
    T[RuntimeJS.symbols.rscMarker] = true;
    return T;
  },
  newRsc(cls, args) {
    return Reflect.construct(cls, args, cls[RuntimeJS.symbols.rscTwin]);
  },
  short_and(lhs, rhs) {
    return lhs && rhs();
  },
  short_or(lhs, rhs) {
    return lhs || rhs();
  }
}

export default RuntimeJS;

