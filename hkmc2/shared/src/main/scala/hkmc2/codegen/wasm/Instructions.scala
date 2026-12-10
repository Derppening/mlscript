package hkmc2
package codegen.wasm

import hkmc2.utils.*, shorthands.*

object Instructions:
  /** Creates a `block` instruction. */
  def block(
      label: Opt[Str],
      children: Seq[Expr],
      resultTypes: Seq[Result],
  ): FoldedInstr =
    FoldedInstr(
      op = Op.Block,
      instrargs = label.map(Imm.LabelDef(_)).toSeq :+ Imm.BlockTy(resultTypes),
      stackargs = children,
      resultTypes = resultTypes.map(_.valtype),
    )

  /** Creates a `loop` instruction. */
  def loop(
      label: Opt[Str],
      children: Seq[Expr],
      resultTypes: Seq[Result],
  ): FoldedInstr =
    FoldedInstr(
      op = Op.Loop,
      instrargs = label.map(Imm.LabelDef(_)).toSeq :+ Imm.BlockTy(resultTypes),
      stackargs = children,
      resultTypes = resultTypes.map(_.valtype),
    )

  /** Creates an `if` instruction. */
  def `if`(
      condition: Expr,
      ifTrue: Expr,
      ifFalse: Opt[Expr],
      resultTypes: Seq[Result],
  ): FoldedInstr =
    val thenInstr = FoldedInstr(
      op = Op.Then,
      instrargs = Seq.empty,
      stackargs = Seq(ifTrue),
      resultTypes = ifTrue.resultTypes,
    )
    val elseInstr = ifFalse.map: elseExpr =>
      FoldedInstr(
        op = Op.Else,
        instrargs = Seq.empty,
        stackargs = Seq(elseExpr),
        resultTypes = elseExpr.resultTypes,
      )

    FoldedInstr(
      op = Op.If,
      instrargs = Seq(Imm.BlockTy(resultTypes)),
      stackargs = Seq(condition, thenInstr) ++ elseInstr.toSeq,
      resultTypes = resultTypes.map(_.valtype),
    )
  end `if`

  /** Creates a `call` instruction. */
  def call(
      funcidx: FuncIdx,
      operands: Seq[Expr],
      returnTypes: Seq[Result],
  ): FoldedInstr = FoldedInstr(
    op = Op.Call,
    instrargs = Seq(Imm.Idx(funcidx)),
    stackargs = operands,
    resultTypes = returnTypes.map(_.valtype),
  )

  /** Creates a `call_ref` instruction. */
  def call_ref(
      target: Expr,
      operands: Seq[Expr],
      typeIdx: TypeIdx,
      funcType: FunctionType,
  ): FoldedInstr = FoldedInstr(
    op = Op.CallRef,
    instrargs = Seq(Imm.Idx(typeIdx)),
    stackargs = operands :+ target,
    resultTypes = funcType.sigType.results.map(_.valtype),
  )

  /** Creates a `nop` instruction. */
  def nop: FoldedInstr = FoldedInstr(
    op = Op.Nop,
    instrargs = Seq.empty,
    stackargs = Seq.empty,
    resultType = N,
  )

  /** Creates a `drop` instruction. */
  def drop(value: Expr): FoldedInstr = FoldedInstr(
    op = Op.Drop,
    instrargs = Seq.empty,
    stackargs = Seq(value),
    resultTypes = value.resultTypes.init,
  )

  /** Creates a `return` instruction with an optional return value. */
  def `return`(value: Opt[Expr]): FoldedInstr = FoldedInstr(
    op = Op.Return,
    instrargs = Seq.empty,
    stackargs = value.toSeq,
    resultType = S(UnreachableType),
  )

  /** Creates a `throw` instruction. */
  def `throw`(tag: TagIdx, operands: Seq[Expr]): FoldedInstr = FoldedInstr(
    op = Op.Throw,
    instrargs = Seq(Imm.Idx(tag)),
    stackargs = operands,
    resultType = S(UnreachableType),
  )

  /** Creates an `unreachable` instruction. */
  def unreachable: FoldedInstr = FoldedInstr(
    op = Op.Unreachable,
    instrargs = Seq.empty,
    stackargs = Seq.empty,
    resultType = S(UnreachableType),
  )

  /** Creates a `br` (branch) instruction. */
  def br(label: Str): FoldedInstr = FoldedInstr(
    op = Op.Br,
    instrargs = Seq(Imm.LabelRef(label)),
    stackargs = Seq.empty,
    resultType = S(UnreachableType),
  )

  /** The operators of the instructions that every numeric type family has. */
  final case class NumOps(const: Op, add: Op, sub: Op, mul: Op, eq: Op, ne: Op)

  object NumOps:
    import Op.*

    val i32 = NumOps(const = I32Const, add = I32Add, sub = I32Sub, mul = I32Mul, eq = I32Eq, ne = I32Ne)
    val i64 = NumOps(const = I64Const, add = I64Add, sub = I64Sub, mul = I64Mul, eq = I64Eq, ne = I64Ne)
    val f32 = NumOps(const = F32Const, add = F32Add, sub = F32Sub, mul = F32Mul, eq = F32Eq, ne = F32Ne)
    val f64 = NumOps(const = F64Const, add = F64Add, sub = F64Sub, mul = F64Mul, eq = F64Eq, ne = F64Ne)
  end NumOps

  /** The operators of the instructions that only the integer type families have. */
  final case class IntOps(
      div_s: Op,
      rem_s: Op,
      and: Op,
      or: Op,
      shl: Op,
      shr_s: Op,
      shr_u: Op,
      lt_s: Op,
      le_s: Op,
      gt_s: Op,
      ge_s: Op,
      ge_u: Op,
      eqz: Op,
  )

  object IntOps:
    import Op.*

    val i32 = IntOps(
      div_s = I32DivS,
      rem_s = I32RemS,
      and = I32And,
      or = I32Or,
      shl = I32Shl,
      shr_s = I32ShrS,
      shr_u = I32ShrU,
      lt_s = I32LtS,
      le_s = I32LeS,
      gt_s = I32GtS,
      ge_s = I32GeS,
      ge_u = I32GeU,
      eqz = I32Eqz,
    )
    val i64 = IntOps(
      div_s = I64DivS,
      rem_s = I64RemS,
      and = I64And,
      or = I64Or,
      shl = I64Shl,
      shr_s = I64ShrS,
      shr_u = I64ShrU,
      lt_s = I64LtS,
      le_s = I64LeS,
      gt_s = I64GtS,
      ge_s = I64GeS,
      ge_u = I64GeU,
      eqz = I64Eqz,
    )
  end IntOps

  /** The operators of the instructions that only the floating-point type families have. */
  final case class FloatOps(
      div: Op,
      min: Op,
      max: Op,
      abs: Op,
      neg: Op,
      sqrt: Op,
      lt: Op,
      le: Op,
      gt: Op,
      ge: Op,
  )

  object FloatOps:
    import Op.*

    val f32 = FloatOps(
      div = F32Div,
      min = F32Min,
      max = F32Max,
      abs = F32Abs,
      neg = F32Neg,
      sqrt = F32Sqrt,
      lt = F32Lt,
      le = F32Le,
      gt = F32Gt,
      ge = F32Ge,
    )
    val f64 = FloatOps(
      div = F64Div,
      min = F64Min,
      max = F64Max,
      abs = F64Abs,
      neg = F64Neg,
      sqrt = F64Sqrt,
      lt = F64Lt,
      le = F64Le,
      gt = F64Gt,
      ge = F64Ge,
    )
  end FloatOps

  /** The instructions shared by every Wasm numeric type family (`i32`, `i64`, `f32` and `f64`).
    *
    * All four families have the same instruction shape: the operator comes from the family's operator tables, the
    * operands are the stack arguments, and the result is a value of either the family's own type (arithmetic)
    * or `i32` (comparisons and tests). Deriving the families from a common base keeps them from drifting apart as
    * instructions are added, and leaves only the genuinely per-family parts spelled out: the `const` immediate, the
    * conversions from another family's type, and the operations one of the integer and floating-point types has and the
    * other does not.
    *
    * Each instruction below is created by the method of the same name, on the object of the family it belongs to:
    * `i32.add(l, r)` creates an `i32.add`, `f64.add(l, r)` an `f64.add`, and so on.
    */
  sealed abstract class NumInstrs(valType: NumType, ops: NumOps):

    /** The result type of an instruction that nominally yields a `nominal`-typed value from `operands`.
      *
      * An operand that never yields a value makes the whole instruction unreachable, so `nominal` would misdescribe
      * what this instruction leaves on the stack.
      */
    private def resultTypeOf(nominal: ValType, operands: Seq[Expr]): Type =
      if operands.exists(_.resultTypes.exists(_ is UnreachableType)) then UnreachableType else nominal

    /** Creates a unary instruction of this family nominally yielding a `nominal`-typed value. */
    private def unary(op: Op, nominal: ValType)(value: Expr): FoldedInstr = FoldedInstr(
      op = op,
      instrargs = Seq.empty,
      stackargs = Seq(value),
      resultType = S(resultTypeOf(nominal, Seq(value))),
    )

    /** Creates a binary instruction of this family nominally yielding a `nominal`-typed value. */
    private def binary(op: Op, nominal: ValType)(lhs: Expr, rhs: Expr): FoldedInstr = FoldedInstr(
      op = op,
      instrargs = Seq.empty,
      stackargs = Seq(lhs, rhs),
      resultType = S(resultTypeOf(nominal, Seq(lhs, rhs))),
    )

    /** Creates this family's `const` instruction, carrying the immediate `imm`. */
    protected def constInstr(imm: Imm): FoldedInstr = FoldedInstr(
      op = ops.const,
      instrargs = Seq(imm),
      stackargs = Seq.empty,
      resultType = S(valType),
    )

    /** Creates a unary arithmetic instruction, which yields a value of this family's own type. */
    protected def unaryArith(op: Op): Expr => FoldedInstr = unary(op, valType)

    /** Creates a binary arithmetic instruction, which yields a value of this family's own type. */
    protected def binaryArith(op: Op): (Expr, Expr) => FoldedInstr = binary(op, valType)

    /** Creates a test instruction, which yields the `i32` `0`/`1` the test evaluates to. */
    protected def test(op: Op): Expr => FoldedInstr = unary(op, I32Type)

    /** Creates a comparison instruction, which yields the `i32` `0`/`1` the comparison evaluates to. */
    protected def comparison(op: Op): (Expr, Expr) => FoldedInstr = binary(op, I32Type)

    /** Creates a conversion instruction, which yields a value of this family's own type from an operand of another. */
    protected def conversion(op: Op): Expr => FoldedInstr = unary(op, valType)

    def add(lhs: Expr, rhs: Expr): FoldedInstr = binaryArith(ops.add)(lhs, rhs)
    def sub(lhs: Expr, rhs: Expr): FoldedInstr = binaryArith(ops.sub)(lhs, rhs)
    def mul(lhs: Expr, rhs: Expr): FoldedInstr = binaryArith(ops.mul)(lhs, rhs)

    def eq(lhs: Expr, rhs: Expr): FoldedInstr = comparison(ops.eq)(lhs, rhs)
    def ne(lhs: Expr, rhs: Expr): FoldedInstr = comparison(ops.ne)(lhs, rhs)
  end NumInstrs

  /** The instructions of an integer type family (`i32` and `i64`).
    *
    * Integer division, remainder, right shift and ordering come in a signed and an unsigned flavor; only the ones the
    * backend currently emits are exposed.
    */
  sealed abstract class IntInstrs(valType: NumType, numOps: NumOps, ops: IntOps) extends NumInstrs(valType, numOps):

    def div_s(lhs: Expr, rhs: Expr): FoldedInstr = binaryArith(ops.div_s)(lhs, rhs)
    def rem_s(lhs: Expr, rhs: Expr): FoldedInstr = binaryArith(ops.rem_s)(lhs, rhs)

    def and(lhs: Expr, rhs: Expr): FoldedInstr = binaryArith(ops.and)(lhs, rhs)
    def or(lhs: Expr, rhs: Expr): FoldedInstr = binaryArith(ops.or)(lhs, rhs)
    def shl(lhs: Expr, rhs: Expr): FoldedInstr = binaryArith(ops.shl)(lhs, rhs)
    def shr_s(lhs: Expr, rhs: Expr): FoldedInstr = binaryArith(ops.shr_s)(lhs, rhs)
    def shr_u(lhs: Expr, rhs: Expr): FoldedInstr = binaryArith(ops.shr_u)(lhs, rhs)

    def lt_s(lhs: Expr, rhs: Expr): FoldedInstr = comparison(ops.lt_s)(lhs, rhs)
    def le_s(lhs: Expr, rhs: Expr): FoldedInstr = comparison(ops.le_s)(lhs, rhs)
    def gt_s(lhs: Expr, rhs: Expr): FoldedInstr = comparison(ops.gt_s)(lhs, rhs)
    def ge_s(lhs: Expr, rhs: Expr): FoldedInstr = comparison(ops.ge_s)(lhs, rhs)

    /** Creates this family's `ge_u` instruction (greater than or equal, unsigned). */
    def ge_u(lhs: Expr, rhs: Expr): FoldedInstr = comparison(ops.ge_u)(lhs, rhs)

    /** Creates this family's `eqz` instruction, which tests its operand against zero. */
    def eqz(value: Expr): FoldedInstr = test(ops.eqz)(value)
  end IntInstrs

  /** The instructions of a floating-point type family (`f32` and `f64`).
    *
    * Floats have no remainder or `eqz` instruction, and their comparisons carry no signedness; in exchange they have
    * the unary operations below, which have no integer counterpart - an integer negation is written as a subtraction
    * from zero instead.
    */
  sealed abstract class FloatInstrs(valType: NumType, numOps: NumOps, ops: FloatOps) extends NumInstrs(valType, numOps):

    def div(lhs: Expr, rhs: Expr): FoldedInstr = binaryArith(ops.div)(lhs, rhs)
    def min(lhs: Expr, rhs: Expr): FoldedInstr = binaryArith(ops.min)(lhs, rhs)
    def max(lhs: Expr, rhs: Expr): FoldedInstr = binaryArith(ops.max)(lhs, rhs)

    def abs(value: Expr): FoldedInstr = unaryArith(ops.abs)(value)
    def neg(value: Expr): FoldedInstr = unaryArith(ops.neg)(value)
    def sqrt(value: Expr): FoldedInstr = unaryArith(ops.sqrt)(value)

    def lt(lhs: Expr, rhs: Expr): FoldedInstr = comparison(ops.lt)(lhs, rhs)
    def le(lhs: Expr, rhs: Expr): FoldedInstr = comparison(ops.le)(lhs, rhs)
    def gt(lhs: Expr, rhs: Expr): FoldedInstr = comparison(ops.gt)(lhs, rhs)
    def ge(lhs: Expr, rhs: Expr): FoldedInstr = comparison(ops.ge)(lhs, rhs)
  end FloatInstrs

  object FloatInstrs:
    /** Renders `value` as a WAT floating-point literal.
      *
      * Scala's own rendering is WAT-compatible for every finite value - the two agree on decimal and exponent syntax
      * - but not for the three values that have no decimal spelling at all, which WAT writes as `inf`, `-inf` and
      * `nan`.
      */
    def litWat(value: Float | Double): Str =
      val widened = value match
        case f: Float => f.toDouble
        case d: Double => d
      if widened.isNaN then "nan"
      else if widened.isPosInfinity then "inf"
      else if widened.isNegInfinity then "-inf"
      // * Rendered from the operand itself rather than from `widened`, so that an `f32` is spelled in the shortest
      // * form that round-trips at *its* precision, e.g. `0.1` rather than the widened `0.10000000149011612`.
      else value.toString

  object i32 extends IntInstrs(I32Type, NumOps.i32, IntOps.i32):
    /** Creates an `i32.const` instruction. */
    def const(value: Int): FoldedInstr = constInstr(Imm.I32(value))

    /** Creates an `i32.reinterpret_f32` instruction, which reads the bits of an `f32` as an `i32`. */
    def reinterpret_f32(value: Expr): FoldedInstr = conversion(Op.I32ReinterpretF32)(value)

    /** Creates an `i32.wrap_i64` instruction, which keeps the low 32 bits of an `i64`. */
    def wrap_i64(value: Expr): FoldedInstr = conversion(Op.I32WrapI64)(value)
  end i32

  object i64 extends IntInstrs(I64Type, NumOps.i64, IntOps.i64):
    /** Creates an `i64.const` instruction. */
    def const(value: Long): FoldedInstr = constInstr(Imm.I64(value))

    /** Creates an `i64.reinterpret_f64` instruction, which reads the bits of an `f64` as an `i64`. */
    def reinterpret_f64(value: Expr): FoldedInstr = conversion(Op.I64ReinterpretF64)(value)
  end i64

  object f32 extends FloatInstrs(F32Type, NumOps.f32, FloatOps.f32):
    /** Creates an `f32.const` instruction. */
    def const(value: Float): FoldedInstr = constInstr(Imm.F32(value))

    /** Creates an `f32.reinterpret_i32` instruction, which reads the bits of an `i32` as an `f32`. */
    def reinterpret_i32(value: Expr): FoldedInstr = conversion(Op.F32ReinterpretI32)(value)
  end f32

  object f64 extends FloatInstrs(F64Type, NumOps.f64, FloatOps.f64):
    /** Creates an `f64.const` instruction. */
    def const(value: Double): FoldedInstr = constInstr(Imm.F64(value))

    /** Creates an `f64.reinterpret_i64` instruction, which reads the bits of an `i64` as an `f64`. */
    def reinterpret_i64(value: Expr): FoldedInstr = conversion(Op.F64ReinterpretI64)(value)
  end f64

  object array:
    /** Creates an `array.len` instruction. */
    def len(arrayRef: Expr): FoldedInstr = FoldedInstr(
      op = Op.ArrayLen,
      instrargs = Seq.empty,
      stackargs = Seq(arrayRef),
      resultType = S(I32Type),
    )

    /** Creates an `array.new_fixed` instruction. */
    def new_fixed(arrayType: TypeIdx, items: Seq[Expr]): FoldedInstr = FoldedInstr(
      op = Op.ArrayNewFixed,
      instrargs = Seq(Imm.Idx(arrayType), Imm.Count(items.length)),
      stackargs = items,
      resultType = S(RefType(arrayType, nullable = false)),
    )

    /** Creates an `array.get` instruction. */
    def get(arrayType: TypeIdx, arrayRef: Expr, index: Expr, elemType: Type): FoldedInstr = FoldedInstr(
      op = Op.ArrayGet,
      instrargs = Seq(Imm.Idx(arrayType)),
      stackargs = Seq(arrayRef, index),
      resultType = S(elemType),
    )

    /** Creates an `array.set` instruction. */
    def set(arrayType: TypeIdx, arrayRef: Expr, index: Expr, value: Expr): FoldedInstr = FoldedInstr(
      op = Op.ArraySet,
      instrargs = Seq(Imm.Idx(arrayType)),
      stackargs = Seq(arrayRef, index, value),
      resultType = N,
    )
  end array

  object ref:
    /** Creates a `ref.null` instruction. */
    def `null`(heapType: HeapType): FoldedInstr = FoldedInstr(
      op = Op.RefNull,
      instrargs = Seq(Imm.Heap(heapType)),
      stackargs = Seq.empty,
      resultType = S(RefType(heapType, nullable = true)),
    )

    /** Creates a `ref.is_null` instruction. */
    def is_null(value: Expr): FoldedInstr = FoldedInstr(
      op = Op.RefIsNull,
      instrargs = Seq.empty,
      stackargs = Seq(value),
      resultType = S(I32Type),
    )

    /** Creates a `ref.eq` instruction. */
    def eq(lhs: Expr, rhs: Expr): FoldedInstr = FoldedInstr(
      op = Op.RefEq,
      instrargs = Seq.empty,
      stackargs = Seq(lhs, rhs),
      resultType = S(I32Type),
    )

    /** Creates a `ref.func` instruction. */
    def func(idx: FuncIdx, ty: RefType): FoldedInstr = FoldedInstr(
      op = Op.RefFunc,
      instrargs = Seq(Imm.Idx(idx)),
      stackargs = Seq.empty,
      resultType = S(ty),
    )

    /** Creates a `ref.i31` instruction. */
    def i31(value: Expr): FoldedInstr = FoldedInstr(
      op = Op.RefI31,
      instrargs = Seq.empty,
      stackargs = Seq(value),
      resultType = S(RefType.i31ref),
    )

    /** Creates a `ref.test` instruction. */
    def test(value: Expr, castType: RefType): FoldedInstr = FoldedInstr(
      op = Op.RefTest,
      instrargs = Seq(Imm.Ref(castType)),
      stackargs = Seq(value),
      resultType = S(I32Type),
    )

    /** Creates a `ref.cast` instruction. */
    def cast(value: Expr, castType: RefType): FoldedInstr = FoldedInstr(
      op = Op.RefCast,
      instrargs = Seq(Imm.Ref(castType)),
      stackargs = Seq(value),
      resultType = S(castType),
    )
  end ref

  object i31:
    def get(i31: Expr, signed: Bool): FoldedInstr = FoldedInstr(
      op = if signed then Op.I31GetS else Op.I31GetU,
      instrargs = Seq.empty,
      stackargs = Seq(i31),
      resultType = S(I32Type),
    )

    /** Creates an `i31.get_s` instruction. */
    def get_s(i31: Expr): FoldedInstr = get(i31, true)

    /** Creates an `i31.get_u` instruction. */
    def get_u(i31: Expr): FoldedInstr = get(i31, false)
  end i31

  object local:
    /** Creates a `local.get` instruction. */
    def get(index: LocalIdx, ty: Type): FoldedInstr = FoldedInstr(
      op = Op.LocalGet,
      instrargs = Seq(Imm.Idx(index)),
      stackargs = Seq.empty,
      resultType = S(ty),
    )

    /** Creates a `local.tee` instruction. */
    def tee(index: LocalIdx, value: Expr): FoldedInstr = FoldedInstr(
      op = Op.LocalTee,
      instrargs = Seq(Imm.Idx(index)),
      stackargs = Seq(value),
      resultTypes = value.resultTypes,
    )

    /** Creates a `local.set` instruction. */
    def set(index: LocalIdx, value: Expr): FoldedInstr = FoldedInstr(
      op = Op.LocalSet,
      instrargs = Seq(Imm.Idx(index)),
      stackargs = Seq(value),
      resultType = N,
    )
  end local

  object global:
    /** Creates a `global.get` instruction. */
    def get(index: GlobalIdx, ty: Type): FoldedInstr = FoldedInstr(
      op = Op.GlobalGet,
      instrargs = Seq(Imm.Idx(index)),
      stackargs = Seq.empty,
      resultType = S(ty),
    )

    /** Creates a `global.set` instruction. */
    def set(index: GlobalIdx, value: Expr): FoldedInstr = FoldedInstr(
      op = Op.GlobalSet,
      instrargs = Seq(Imm.Idx(index)),
      stackargs = Seq(value),
      resultType = N,
    )
  end global

  object struct:
    /** The struct type that `ref` refers to, which `struct.get` and `struct.set` take as their type immediate. */
    private def structTypeOf(ref: Expr): TypeIdx = ref.resultType match
      case S(RefType(idx: TypeIdx, _)) => idx
      case ty => lastWords(s"Struct field access through a reference without a defined type: $ty")

    /** Creates a `struct.new` instruction. */
    def `new`(ty: TypeIdx, fields: Seq[Expr]): FoldedInstr = FoldedInstr(
      op = Op.StructNew,
      instrargs = Seq(Imm.Idx(ty)),
      stackargs = fields,
      resultType = S(RefType(ty, nullable = false)),
    )

    /** Creates a `struct.new_default` instruction. */
    def new_default(ty: TypeIdx): FoldedInstr = FoldedInstr(
      op = Op.StructNewDefault,
      instrargs = Seq(Imm.Idx(ty)),
      stackargs = Seq.empty,
      resultType = S(RefType(ty, nullable = false)),
    )

    /** Creates a `struct.set` instruction. */
    def set(index: FieldIdx, ref: Expr, value: FoldedInstr): FoldedInstr = FoldedInstr(
      op = Op.StructSet,
      instrargs = Seq(Imm.Idx(structTypeOf(ref)), Imm.Idx(index)),
      stackargs = Seq(ref, value),
      resultType = N,
    )

    /** Creates a `struct.get` instruction. */
    def get(index: FieldIdx, ref: Expr, ty: Type): FoldedInstr = FoldedInstr(
      op = Op.StructGet,
      instrargs = Seq(Imm.Idx(structTypeOf(ref)), Imm.Idx(index)),
      stackargs = Seq(ref),
      resultType = S(ty),
    )

  end struct

end Instructions
