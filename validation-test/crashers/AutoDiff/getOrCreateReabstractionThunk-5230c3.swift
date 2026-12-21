// {"kind":"emit-sil","signature":"swift::autodiff::getOrCreateReabstractionThunk(swift::SILOptFunctionBuilder&, swift::SILModule&, swift::SILLocation, swift::SILFunction*, swift::CanTypeWrapper<swift::SILFunctionType>, swift::CanTypeWrapper<swift::SILFunctionType>)","signatureAssert":"Assertion failed: (fromParameters.size() == toParameters.size()), function forwardFunctionArgumentsConvertingOwnership","signatureNext":"reabstractFunction"}
// RUN: not --crash %target-swift-frontend -emit-sil %s
// REQUIRES: OS=macosx
// REQUIRES: differentiable_programming
import _Differentiation
struct a: AdditiveArithmetic, Differentiable {
  static func + (b: Self, c: Self) -> Self {
  }
}
protocol d {
  associatedtype e
  associatedtype f
}
protocol h: d
where e == f, e == a {
}
func g<j: h>(
  i: j,
  l: j.e,
  m: j.f
) {
  valueWithPullback(at: l) { k in
    k + m
  }
}
