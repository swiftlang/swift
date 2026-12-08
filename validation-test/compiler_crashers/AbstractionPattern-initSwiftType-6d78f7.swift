// {"kind":"emit-sil","signature":"swift::Lowering::AbstractionPattern::initSwiftType(swift::SubstitutionMap, swift::CanGenericSignature, swift::CanType, swift::Lowering::AbstractionPattern::Kind)","signatureAssert":"Assertion failed: (signature || !origType->hasTypeParameter()), function initSwiftType","signatureNext":"VJPCloner::Implementation::createEmptyPullback"}
// RUN: not --crash %target-swift-frontend -emit-sil %s
// REQUIRES: OS=macosx
// REQUIRES: differentiable_programming
import _Differentiation
struct a {
}
struct b<c> {
  var d: c
}
extension b: Differentiable {
}
protocol e {
  associatedtype m: Differentiable
  var f: m {
    get
  }
  func g(_: m) -> Double
}
struct h: e {
  var f: b<Double>
  var i: a
  func g(_: b<Double>) -> Double {
  }
}
func n() -> some e {
  h(f: b(d: 3.0), i: a())
}
func j() {
  let k = n()
  valueWithGradient(at: k.f) { l in
    k.g(l)
  }
}
