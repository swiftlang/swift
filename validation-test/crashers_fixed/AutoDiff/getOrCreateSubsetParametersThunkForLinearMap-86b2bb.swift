// {"extraArgs":["-enable-library-evolution"],"kind":"emit-sil","original":"d36195ce","signature":"swift::autodiff::getOrCreateSubsetParametersThunkForLinearMap(swift::SILOptFunctionBuilder&, swift::SILFunction*, swift::CanTypeWrapper<swift::SILFunctionType>, swift::CanTypeWrapper<swift::SILFunctionType>, swift::CanTypeWrapper<swift::SILFunctionType>, swift::AutoDiffDerivativeFunctionKind, swift::AutoDiffConfig const&, swift::AutoDiffConfig const&, swift::autodiff::ADContext&)","signatureAssert":"Assertion failed: (Index < Length && \"Invalid index!\"), function operator[]","signatureNext":"getOrCreateSubsetParametersThunkForDerivativeFunction"}
// RUN: not %target-swift-frontend -emit-sil -enable-library-evolution %s
// REQUIRES: OS=macosx
// REQUIRES: differentiable_programming
import _Differentiation
public struct a: Differentiable {
}
@differentiable()
func b(_: a) -> (Float, Double) {
}
@differentiable()
func c(d: a) -> Float {
  b(d).0
}
