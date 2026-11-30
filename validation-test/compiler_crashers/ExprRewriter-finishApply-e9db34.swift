// {"kind":"typecheck","signature":"(anonymous namespace)::ExprRewriter::finishApply(swift::ApplyExpr*, swift::Type, swift::constraints::ConstraintLocatorBuilder, swift::constraints::ConstraintLocatorBuilder)","signatureAssert":"Assertion failed: (isa<To>(Val) && \"cast<Ty>() argument of incompatible type!\"), function cast","signatureNext":"ExprRewriter::visitApplyExpr"}
// RUN: not --crash %target-swift-frontend -typecheck %s
class a {
  init(b: Int)
  class c: a {
    struct e {
      var callAsFunction: (a) -> a
      func callAsFunction(d: e) {
        let btn = c(b: 0)
        d(btn)
      }
    }
  }
}
