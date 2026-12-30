// {"kind":"emit-silgen","original":"31243194","signature":"(anonymous namespace)::RValueEmitter::visitTupleElementExpr(swift::TupleElementExpr*, swift::Lowering::SGFContext)","signatureAssert":"Assertion failed: (isa<To>(Val) && \"cast<Ty>() argument of incompatible type!\"), function cast","signatureNext":"Lowering::SILGenFunction::emitExprInto"}
// RUN: not --crash %target-swift-frontend -emit-silgen -o /dev/null %s
func a<c, each d>(_: c, b: repeat each d) -> (c, repeat each d) {
  lazy var e = a(7).0
}
