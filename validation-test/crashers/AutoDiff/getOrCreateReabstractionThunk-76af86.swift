// {"kind":"emit-sil","original":"fcdb4853","signature":"swift::autodiff::getOrCreateReabstractionThunk(swift::SILOptFunctionBuilder&, swift::SILModule&, swift::SILLocation, swift::SILFunction*, swift::CanTypeWrapper<swift::SILFunctionType>, swift::CanTypeWrapper<swift::SILFunctionType>)","signatureAssert":"Assertion failed: (fromType->getNumResults() == toType->getNumResults()), function getOrCreateReabstractionThunk","signatureNext":"reabstractFunction"}
// RUN: not --crash %target-swift-frontend -emit-sil %s
// REQUIRES: OS=macosx
// REQUIRES: differentiable_programming
import _Differentiation
protocol a: Differentiable {
  associatedtype b
  func f(_: Float, c: b) -> Float
}
extension a where b == (Float, Float) {
  @differentiable()
  func d(e: b) -> Float {
    f(e.0, c: e)
  }
}
