// {"frontendArgs":["-emit-silgen","-enable-library-evolution","-experimental-lazy-typecheck"],"kind":"custom","signature":"(anonymous namespace)::RValueEmitter::visitTupleExpr(swift::TupleExpr*, swift::Lowering::SGFContext)","signatureAssert":"Assertion failed: (isa<To>(Val) && \"cast<Ty>() argument of incompatible type!\"), function cast","signatureNext":"Lowering::SILGenFunction::emitRValue"}
// RUN: not --crash %target-swift-frontend -emit-silgen -enable-library-evolution -experimental-lazy-typecheck %s
struct S {
  var v: (some Int, Int) = (0, 0)
}
