// {"extraArgs":["-enable-sil-opaque-values"],"kind":"emit-sil","original":"c4542922","signature":"swift::DestructureStructInst::create(swift::SILFunction const&, swift::SILDebugLocation, swift::SILValue, swift::ValueOwnershipKind)","signatureAssert":"Assertion failed: (Operand->getType().getStructDecl() && \"Expected a struct typed operand?!\"), function create","signatureNext":"PullbackCloner::Implementation::visitStructInst"}
// RUN: not --crash %target-swift-frontend -emit-sil -o /dev/null -enable-sil-opaque-values %s
// REQUIRES: OS=macosx
import _Differentiation
@propertyWrapper
struct a<b> {
  var wrappedValue: b
}
extension a: Differentiable where b: Differentiable {
  typealias TangentVector = b.TangentVector
  func move(by: TangentVector) {
  }
}
struct c<d: Differentiable>: Differentiable {
  @a var e: d
  var r: d
}
protocol g {
  associatedtype h
  var i: h {
    get
  }
}
struct s<d>: g {
  var i: d
}
func j<k, l>(_: k, _: (k) -> l, m: (l) -> l) {
}
func t<n: g>(_: n, f: (n.h) -> n.h) -> n {
}
@differentiable()
func o(p: Float) -> Float {
  var q = c(e: p, r: 0)
  return q.r
  j(p, s.init) { u in
    t(u) {
      $0
    }
  }
}
