// {"extraArgs":["-enable-sil-opaque-values","-enable-experimental-feature","Lifetimes"],"kind":"emit-sil","original":"7e275f45","signature":"(anonymous namespace)::GatherUsesVisitor::checkForExclusivityHazards(swift::LoadInst*)","signatureAssert":"Assertion failed: (accessPath.isValid() && \"Invalid access path?!\"), function checkForExclusivityHazards","signatureNext":"GatherUsesVisitor::visitUse"}
// RUN: not --crash %target-swift-frontend -emit-sil -enable-sil-opaque-values -enable-experimental-feature Lifetimes %s
// REQUIRES: swift_feature_Lifetimes
public struct a: ~Copyable, ~Escapable {
}
public struct b<c>: ~Copyable, ~Escapable {
  public let e: a
  var d: c
  @_lifetime(immortal)
  init() {
  }
}
