// {"kind":"emit-sil","signature":"swift::autodiff::getOrCreateSubsetParametersThunkForLinearMap(swift::SILOptFunctionBuilder&, swift::SILFunction*, swift::CanTypeWrapper<swift::SILFunctionType>, swift::CanTypeWrapper<swift::SILFunctionType>, swift::CanTypeWrapper<swift::SILFunctionType>, swift::AutoDiffDerivativeFunctionKind, swift::AutoDiffConfig const&, swift::AutoDiffConfig const&, swift::autodiff::ADContext&)","signatureAssert":"Assertion failed: (Index < Length && \"Invalid index!\"), function operator[]","signatureNext":"getOrCreateSubsetParametersThunkForDerivativeFunction"}
// RUN: not --crash %target-swift-frontend -emit-sil -o /dev/null %s
// REQUIRES: OS=macosx
import _Differentiation
@differentiable()
func a(_: inout Float) -> (Float, (Float, Float)) {
}
@differentiable()
func b(c: Float) -> Float {
  var d = c
  return a(&d).0
}
