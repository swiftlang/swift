// {"extraArgs":["-enable-sil-opaque-values"],"kind":"emit-sil","original":"f7d07abe","signature":"swift::autodiff::PullbackCloner::Implementation::visitStructInst(swift::StructInst*)","signatureAssert":"Assertion failed: (Index < Size && \"Index out of bounds\"), function operator[]","signatureNext":"PullbackCloner::Implementation::visit"}
// RUN: not --crash %target-swift-frontend -emit-sil -enable-sil-opaque-values %s
// REQUIRES: OS=macosx
// REQUIRES: differentiable_programming
import _Differentiation
struct a {
  typealias b = Float
}
protocol c {
  associatedtype d where d == a
}
struct e<d, f: Differentiable>: Differentiable {
  var p: d
  var g: Int
  var h: f
  func q(i: d, o: f) -> d {
  }
}
func j<k: c>(_: k, i: k.d.b, l: Float) -> Float {
  let m = e(p: i, g: 1, h: l)
  return m.q(i: i, o: l)
}
func n<k: c>(r: k, i: Float, l: Float) {
  valueWithGradient(at: i) { s in
    j(r, i: s, l: l)
  }
}
