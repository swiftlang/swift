// {"kind":"typecheck","original":"6eb456ed","signature":"swift::constraints::Solution::getFunctionArgApplyInfo(swift::constraints::ConstraintLocator*) const","signatureAssert":"Assertion failed: (isa<To>(Val) && \"cast<Ty>() argument of incompatible type!\"), function cast","signatureNext":"ArgumentMismatchFailure::buildInfo"}
// RUN: not --crash %target-swift-frontend -typecheck %s
struct a {
  struct b {
    func callAsFunction(d: Int) {}
  }
}
\a.b(d: "")
