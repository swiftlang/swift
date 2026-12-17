// {"extraArgs":["-enable-library-evolution","-experimental-lazy-typecheck"],"kind":"emit-silgen","signature":"(anonymous namespace)::CallEmission::forApplyExpr(swift::Lowering::SILGenFunction&, swift::ApplyExpr*)","signatureAssert":"Assertion failed: (isa<To>(Val) && \"cast<Ty>() argument of incompatible type!\"), function cast","signatureNext":"Lowering::SILGenFunction::emitApplyExpr"}
// RUN: not --crash %target-swift-frontend -emit-silgen -o /dev/null -enable-library-evolution -experimental-lazy-typecheck %s
public func a(b: c) {
}
@frozen public struct d {
  public var e = a()
}
