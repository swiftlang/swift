// {"kind":"typecheck","signature":"maybeDiagnoseUnsupportedDifferentiableConversion(swift::constraints::ConstraintSystem&, swift::Expr*, swift::AnyFunctionType*)","signatureAssert":"Assertion failed: (detail::isPresent(Val) && \"dyn_cast on a non-existent value\"), function dyn_cast","signatureNext":"ExprRewriter::coerceToType"}
// RUN: not --crash %target-swift-frontend -typecheck %s
// REQUIRES: OS=macosx
import _Differentiation
func a -> [Int: @differentiable Float -> Float] {
  [
    0: {
      $0
    } {
      $0
