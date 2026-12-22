// {"kind":"typecheck","original":"7f82362b","signature":"swift::autodiff::getFunctionSemanticResults(swift::AnyFunctionType const*, swift::IndexSubset const*, llvm::SmallVectorImpl<swift::AutoDiffSemanticFunctionResultType>&)","signatureAssert":"Assertion failed: (functionType->getNumParams() == 1 && \"unexpected function type\"), function getFunctionSemanticResults","signatureNext":"AnyFunctionType::getAutoDiffDerivativeFunctionLinearMapType"}
// RUN: not --crash %target-swift-frontend -typecheck %s
// REQUIRES: OS=macosx
// REQUIRES: differentiable_programming
import _Differentiation
struct a
  struct b<c, d>: Differentiable
    @differentiable func e(f: b<Float, Double>, _: a ) -> () -> Float
