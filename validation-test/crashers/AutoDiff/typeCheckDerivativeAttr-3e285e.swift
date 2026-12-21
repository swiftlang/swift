// {"kind":"typecheck","original":"09a0e8a0","signature":"typeCheckDerivativeAttr(swift::DerivativeAttr*)","signatureAssert":"Assertion failed: (Index < Length && \"Invalid index!\"), function operator[]","signatureNext":"TypeChecker::checkDeclAttributes"}
// RUN: not --crash %target-swift-frontend -typecheck %s
// REQUIRES: OS=macosx
// REQUIRES: differentiable_programming
import _Differentiation
public func a( Float) -> Float
@derivative(of: a) public func b( Float) -> ((value: Float pullback: (
