// {"kind":"emit-irgen","signature":"maybeDiagnoseUnsupportedDifferentiableConversion(swift::constraints::ConstraintSystem&, swift::Expr*, swift::AnyFunctionType*)","signatureAssert":"Assertion failed: (detail::isPresent(Val) && \"dyn_cast on a non-existent value\"), function dyn_cast","signatureNext":"ExprRewriter::coerceToType"}
// RUN: not --crash %target-swift-frontend -emit-irgen %s
// REQUIRES: OS=macosx
// REQUIRES: differentiable_programming
import _Differentiation
func a -> [Int: @differentiable Float -> Float] {
  [
    0: {
      $0
    } {
      $0
