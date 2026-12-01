// {"extraArgs":["-O"],"kind":"emit-sil","signature":"swift::TypeSubstCloner<swift::GenericCloner>::ApplySiteCloningHelper::ApplySiteCloningHelper(swift::ApplySite, swift::TypeSubstCloner<swift::GenericCloner>&)","signatureAssert":"Assertion failed: (Subs.empty() || SubstCalleeSILType == Callee->getType().substGenericArgs( AI.getModule(), Subs, Builder.getTypeExpansionContext())), function ApplySiteCloningHelper","signatureNext":"TypeSubstCloner::visitApplyInst"}
// RUN: not --crash %target-swift-frontend -emit-sil -O %s
public protocol a {
}
class c: a {
  let b: Int
  init(b: Int) {
    self.b = b
  }
}
class d: c {
  let e: String
  init(b: Int, e: String) {
    self.e = e
    super.init(b: b)
  }
}
struct f<g: a> {
  var h: g
}
class i<ga> {
  func r() -> a {
    c(b: 1)
  }
}
func k<g: c>(
  _: i<g>,
  _: (f<g>) -> f<g>
) {
}
func j<g: c>(_ n: i<g>, _ o: (f<g>) -> f<g>) {
  k(n, o)
}
public func m() -> (a, Int) {
  let p = i<d>()
  let q: (f<d>) -> f = { l in
    f(h: d(b: l.h.b, e: l.h.e))
  }
  j(p, q)
  return (p.r(), 0)
}
