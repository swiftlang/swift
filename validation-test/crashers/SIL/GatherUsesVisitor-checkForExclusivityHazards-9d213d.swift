// {"extraArgs":["-unavailable-decl-optimization=stub"],"kind":"emit-sil","signature":"(anonymous namespace)::GatherUsesVisitor::checkForExclusivityHazards(swift::LoadInst*)","signatureAssert":"Assertion failed: (accessPath.isValid() && \"Invalid access path?!\"), function checkForExclusivityHazards","signatureNext":"GatherUsesVisitor::visitUse"}
// RUN: not --crash %target-swift-frontend -emit-sil -o /dev/null -unavailable-decl-optimization=stub %s
struct a: ~Copyable {
  var b: AnyObject
}
func c(_: borrowing a) {
}
@available(*, unavailable)
struct d {
  static let e = a(b: 0 as AnyObject)
  let f = c(e)
}
