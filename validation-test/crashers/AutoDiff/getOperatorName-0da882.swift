// {"kind":"typecheck","original":"01d010d9","signature":"swift::constraints::getOperatorName(swift::Expr*)","signatureAssert":"Assertion failed: (!isSpecial() && \"Cannot retrieve identifier from special names\"), function getIdentifier","signatureNext":"isPatternMatchingOperator"}
// RUN: not --crash %target-swift-frontend -typecheck %s
// REQUIRES: OS=macosx
// REQUIRES: differentiable_programming
import _Differentiation
protocol a
  enum b
    enum c<d: a {
      struct e
      }
      extension c.e: Differentiable where d == b {
        @differentiable  f: Self
