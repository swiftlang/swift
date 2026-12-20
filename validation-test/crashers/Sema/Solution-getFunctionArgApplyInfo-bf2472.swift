// {"kind":"typecheck","original":"960f4018","signature":"swift::constraints::Solution::getFunctionArgApplyInfo(swift::constraints::ConstraintLocator*) const","signatureAssert":"Assertion failed: (isa<To>(Val) && \"cast<Ty>() argument of incompatible type!\"), function cast","signatureNext":"InvalidPackExpansion::diagnoseAsError"}
// RUN: not --crash %target-swift-frontend -typecheck %s
struct a<each b> {
  struct f {
    func callAsFunction(c: repeat each b) {}
  }
  func d(e: Int) {
    \a.f(c: e)
  }
}
