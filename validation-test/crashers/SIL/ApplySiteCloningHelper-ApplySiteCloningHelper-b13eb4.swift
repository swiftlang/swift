// {"kind":"emit-sil","signature":"swift::TypeSubstCloner<swift::SILInlineCloner>::ApplySiteCloningHelper::ApplySiteCloningHelper(swift::ApplySite, swift::TypeSubstCloner<swift::SILInlineCloner>&)","signatureAssert":"Assertion failed: (Subs.empty() || SubstCalleeSILType == Callee->getType().substGenericArgs( AI.getModule(), Subs, Builder.getTypeExpansionContext())), function ApplySiteCloningHelper","signatureNext":"TypeSubstCloner::visitApplyInst"}
// RUN: not --crash %target-swift-frontend -emit-sil %s
protocol a {
  associatedtype b
}
protocol c {
  associatedtype d: e where Self == d.f
}
protocol e {
  associatedtype f: a
}
protocol g<h, i> {
  associatedtype h
  associatedtype i
}
extension c {
  @_transparent
  func j(n: Int) {
    let o: [Int: g<Self, Self.b>]
    o.lazy.compactMap {
      $0.value
    }
  }
}
func k(l: c, m: Int) {
  l.j(n: m)
}
