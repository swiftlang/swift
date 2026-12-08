// {"kind":"emit-sil","signature":"swift::autodiff::getOrCreateSubsetParametersThunkForLinearMap(swift::SILOptFunctionBuilder&, swift::SILFunction*, swift::CanTypeWrapper<swift::SILFunctionType>, swift::CanTypeWrapper<swift::SILFunctionType>, swift::CanTypeWrapper<swift::SILFunctionType>, swift::AutoDiffDerivativeFunctionKind, swift::AutoDiffConfig const&, swift::AutoDiffConfig const&, swift::autodiff::ADContext&)","signatureAssert":"Assertion failed: (Index < Length && \"Invalid index!\"), function operator[]","signatureNext":"getOrCreateSubsetParametersThunkForDerivativeFunction"}
// RUN: not --crash %target-swift-frontend -emit-sil %s
// REQUIRES: OS=macosx
// REQUIRES: differentiable_programming
import _Differentiation
struct a<b> {
  var c: b
}
struct d<b> {
  var c: b
  var e: Double
}
extension d: Differentiable {
}
@differentiable()
func f<l>(_: d<a<l>>) -> (l, Double) {
}
func g(_ h: d<a<Float>>) -> Float {
  f(h).0
}
func i<l>() -> WritableKeyPath<d<a<l>>, Bool> {
  let l = a(c: Float())
  let h = d(c: l, e: 3.5)
  var j = h
  valueWithGradient(at: j) { k in
    g(k)
  }
}
