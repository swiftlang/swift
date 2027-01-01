// {"extraArgs":["-enable-library-evolution","-experimental-lazy-typecheck"],"kind":"emit-silgen","original":"72221119","signature":"(anonymous namespace)::SILGenApply::visitExpr(swift::Expr*)","signatureAssert":"Assertion failed: (isa<To>(Val) && \"cast<Ty>() argument of incompatible type!\"), function cast","signatureNext":"Lowering::CallEmission::forApplyExpr"}
// RUN: not --crash %target-swift-frontend -emit-silgen -o /dev/null -enable-library-evolution -experimental-lazy-typecheck %s
// REQUIRES: OS=macosx
@backDeployed(before: macOS 52.1)
public func a() {
  let b
  b()
}
