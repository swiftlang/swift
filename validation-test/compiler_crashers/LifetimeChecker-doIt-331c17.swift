// {"extraArgs":["-enable-experimental-feature","ReferenceBindings"],"kind":"emit-sil","signature":"(anonymous namespace)::LifetimeChecker::doIt()","signatureAssert":"Assertion failed: (!CA->isInitializationOfDest() && \"should not modify copy_addr that already knows it is initialized\"), function updateInstructionForInitState","signatureNext":"DefiniteInitialization::run"}
// RUN: not --crash %target-swift-frontend -emit-sil -enable-experimental-feature ReferenceBindings %s
// REQUIRES: swift_feature_ReferenceBindings
protocol a {
  init(b: Int)
}
protocol c: a {
}
extension c {
  init(d: Int) {
    self.init(b: d)
    inout e = self
  }
}
