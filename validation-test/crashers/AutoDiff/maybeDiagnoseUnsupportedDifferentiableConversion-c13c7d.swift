// {"kind":"typecheck","original":"00223f08","signature":"maybeDiagnoseUnsupportedDifferentiableConversion(swift::constraints::ConstraintSystem&, swift::Expr*, swift::AnyFunctionType*)","signatureAssert":"Assertion failed: (isa<To>(Val) && \"cast<Ty>() argument of incompatible type!\"), function cast","signatureNext":"ExprRewriter::coerceToType"}
// The crash depends on the C++ parser's handling of this input, which ASTGen
// handles differently. Expect it to fail, so that we notice if it crashes again.
// XFAIL: parser_astgen
// RUN: not --crash %target-swift-frontend -typecheck %s
// REQUIRES: OS=macosx
// REQUIRES: differentiable_programming
import _Differentiation
func a<b: Differentiable & FloatingPoint>(c: (b -> b)) where b.TangentVector == b {
  valueWithGradient(at: .zero
  of
  :c
