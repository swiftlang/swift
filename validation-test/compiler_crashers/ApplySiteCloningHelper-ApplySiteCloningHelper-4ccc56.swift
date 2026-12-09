// {"extraArgs":["-O"],"kind":"emit-sil","signature":"swift::TypeSubstCloner<swift::GenericCloner>::ApplySiteCloningHelper::ApplySiteCloningHelper(swift::ApplySite, swift::TypeSubstCloner<swift::GenericCloner>&)","signatureAssert":"Assertion failed: (Subs.empty() || SubstCalleeSILType == Callee->getType().substGenericArgs( AI.getModule(), Subs, Builder.getTypeExpansionContext())), function ApplySiteCloningHelper","signatureNext":"TypeSubstCloner::visitPartialApplyInst"}
// RUN: not --crash %target-swift-frontend -emit-sil -O %s
protocol a {
  associatedtype b
}
class c<d>: a, ExpressibleByFloatLiteral {
  typealias b = (d) -> Float
  required init(floatLiteral: Float) {
  }
  func e() -> b {
    { _ in
      2.0
    }
  }
}
class f<s>: c<s> {
}
struct g<h: a> {
  var i: h.b
  init(_ i: h.b) {
    self.i = i
  }
}
struct t<h: c<d>, d> {
  var z: g<h>
  init(_ y: h) {
    z = g(y.e())
  }
}
func j<h, d>(
  k: h = 1.0
) -> t<h, d> {
  t(k)
}
@available(SwiftStdlib 6.0, *)
struct l<each h> {
}
@available(SwiftStdlib 6.0, *)
struct m<each h> {
  static func n(_: repeat each h) {
  }
}
func o<p, w>(_ k: w) -> (p) -> w {
  { _ in
    k
  }
}
@available(SwiftStdlib 6.0, *)
func u<h, d, each q>(
  _ z: t<h, d>,
  _: repeat each q
) -> l<> {
  let r: () -> (h.b, repeat (each q) -> g<h>) = {
    (z.z.i, repeat o<each q, g<h>>(z.z))
  }
  m.n(r)
  return l()
}
@available(SwiftStdlib 6.0, *)
public func v() {
  let x: t<f, ()> = j()
  u(x, 1)
}
