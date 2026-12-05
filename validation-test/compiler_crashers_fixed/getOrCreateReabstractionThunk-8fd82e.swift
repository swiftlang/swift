// {"kind":"emit-sil","original":"edd73fdf","signature":"swift::autodiff::getOrCreateReabstractionThunk(swift::SILOptFunctionBuilder&, swift::SILModule&, swift::SILLocation, swift::SILFunction*, swift::CanTypeWrapper<swift::SILFunctionType>, swift::CanTypeWrapper<swift::SILFunctionType>)","signatureAssert":"Assertion failed: (fromType->getNumResults() == toType->getNumResults()), function getOrCreateReabstractionThunk","signatureNext":"reabstractFunction"}
// RUN: not %target-swift-frontend -emit-sil %s
// REQUIRES: OS=macosx
// REQUIRES: differentiable_programming
// Crash fixed in https://github.com/swiftlang/swift/pull/94941
import _Differentiation
struct a<b> {
  func c(d: b, e: b) -> b {
  }
}
func f(
  block: a<Float>
) {
  let g = gradient { h in
    let i: @differentiable(      Float, @noDerivative Float)  -> Float = block.c
    return i(h, 2.0)
  }
}
