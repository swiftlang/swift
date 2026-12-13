// {"extraArgs":["-O","-enable-sil-opaque-values"],"kind":"emit-sil","original":"617c5025","signature":"swift::OSSACanonicalizeOwned::insertDestroysOnBoundary(swift::PrunedLivenessBoundary const&, llvm::SmallVectorImpl<swift::DestroyValueInst*>&)::$_0::operator()(swift::SILInstruction*) const","signatureAssert":"Assertion failed: (deadEnds->isDeadEnd(block)), function isDeadEndDestroy","signatureNext":"OSSACanonicalizeOwned::rewriteLifetimes"}
// RUN: not --crash %target-swift-frontend -emit-sil -O -enable-sil-opaque-values %s
// REQUIRES: OS=macosx
// REQUIRES: differentiable_programming
import _Differentiation
protocol a {
  associatedtype b
}
protocol c {
  associatedtype d
  func e() -> d
}
protocol f {
  @differentiable()
  func g(_: Float) -> Float
}
protocol h {
  associatedtype i: c where i.d: f
  func j() -> i
}
struct k<l>: a {
  typealias b = l
}
struct m<l>: f {
  var n: Float
  func g(_: Float) -> Float {
    n
  }
}
struct o<l> {
  struct p: c {
    var y: Float
    init(_: l, y: Float) {
      self.y = y
    }
    func e() -> m<l> {
      m(n: y)
    }
  }
}
struct u<l, q: a>: h where q.b == l {
  var r: l
  var s: Float
  func j() -> o<l>.p {
    o.p(r, y: s)
  }
}
func t<l>(
  _: l?,
  z: @autoclosure () throws -> l
) rethrows -> l {
  try z()
}
func v<w: h>(
  _ aa: w,
  ab: Float?
) -> Float {
  let ac = aa.j().e()
  let ad = t(ab, z: 1.0)
  return ac.g(ad)
}
func x<l>(
  r: l,
  s: Float,
  ae: Float?
) -> (Float, Optional<Float>.TangentVector) {
  let aa = u<l, k>(r: r, s: s)
  return valueWithGradient(at: ae) { ab in
    v(aa, ab: ab)
  }
}
