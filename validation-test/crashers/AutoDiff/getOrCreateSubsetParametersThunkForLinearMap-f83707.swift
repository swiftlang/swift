// {"kind":"emit-sil","signature":"swift::autodiff::getOrCreateSubsetParametersThunkForLinearMap(swift::SILOptFunctionBuilder&, swift::SILFunction*, swift::CanTypeWrapper<swift::SILFunctionType>, swift::CanTypeWrapper<swift::SILFunctionType>, swift::CanTypeWrapper<swift::SILFunctionType>, swift::AutoDiffDerivativeFunctionKind, swift::AutoDiffConfig const&, swift::AutoDiffConfig const&, swift::autodiff::ADContext&)","signatureAssert":"Assertion failed: (toIndirectResultsIter == thunk->getIndirectResults().end()), function getOrCreateSubsetParametersThunkForLinearMap","signatureNext":"getOrCreateSubsetParametersThunkForDerivativeFunction"}
// RUN: not --crash %target-swift-frontend -emit-sil -o /dev/null %s
// REQUIRES: OS=macosx
import _Differentiation
@differentiable()
func a<b: Differentiable>(_: b) -> (Float, b) {
}
@differentiable()
func c<b: Differentiable>(d: b) -> b {
  a(d).1
}
