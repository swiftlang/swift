// {"extraArgs":["-enable-sil-opaque-values","-enable-experimental-feature","Lifetimes"],"kind":"emit-sil","original":"690773da","signature":"(anonymous namespace)::GatherUsesVisitor::checkForExclusivityHazards(swift::LoadInst*)","signatureAssert":"Assertion failed: (accessPath.isValid() && \"Invalid access path?!\"), function checkForExclusivityHazards","signatureNext":"GatherUsesVisitor::visitUse"}
// RUN: not %target-swift-frontend -emit-sil -o /dev/null -enable-sil-opaque-values -enable-experimental-feature Lifetimes %s
// REQUIRES: swift_feature_Lifetimes
protocol a {
  associatedtype b: ~Copyable, ~Escapable
  var c: b {
    get
  }
}
func d<e: a>(f: borrowing e) {
  let g = f.c
}
