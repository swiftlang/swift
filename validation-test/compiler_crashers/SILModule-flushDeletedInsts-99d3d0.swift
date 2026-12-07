// {"extraArgs":["-O"],"kind":"emit-ir","signature":"swift::SILModule::flushDeletedInsts()","signatureAssert":"Assertion failed: (result->use_empty() && \"deleted instruction is still used\"), function flushDeletedInsts","signatureNext":"SILPassManager::runTransformBody"}
// RUN: not --crash %target-swift-frontend -emit-ir -O %s
// REQUIRES: OS=macosx
// REQUIRES: differentiable_programming
import _Differentiation
func a(_: Float, _ b: Float) -> Float {
  b
}
struct c<d> {
  struct e<f: Differentiable>: Differentiable {
    var g: f
    var h: d
  }
}
func p<d, f>(
  _ v: c<d>.e<f>
) -> (f, f.TangentVector) {
  let w: (f) -> f = {
    $0
  }
  let (i, n) = (v.g, w)
  return (i, .zero)
}
func j() -> [Int: @differentiable(  Float)  -> Float] {
  [
    0: {
      a($0, 3.0)
    }
  ]
}
func k(
  _ l: Float,
  _: (Float) -> Float
) -> Float {
  var u = l
  return u
}
func o<d>(box: c<d>.e<Float>) -> Float {
  1.0
}
public func driver(l: Float) -> (Float, Float) {
  let r = c.e(g: l, h: "")
  let (q, _) = p(r)
  let m = j()
  let s = k(
    q,
    m[0] ?? {
      $0
    }
  )
  let t = gradient(at: r, of: o)
  return (s, t.g)
}
