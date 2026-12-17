// {"extraArgs":["-enable-experimental-feature","LifetimeDependence","-enable-experimental-feature","NewMoveChecker"],"kind":"emit-sil","original":"1f79e28f","signature":"(anonymous namespace)::DiagnoseStaticExclusivity::run()","signatureAssert":"Assertion failed: (Storage && \"unidentified formal access\"), function checkForViolationsAtInstruction","signatureNext":"SILPassManager::runTransformBody"}
// RUN: %target-swift-frontend -emit-sil -enable-experimental-feature LifetimeDependence -enable-experimental-feature NewMoveChecker %s
// REQUIRES: swift_feature_LifetimeDependence
// REQUIRES: swift_feature_NewMoveChecker
struct a<b: ~Copyable & ~Escapable>: ~Copyable {
  var c: b?
}
extension a: Escapable where b: Escapable, b: ~Copyable {
}
extension a where b: ~Copyable, b: ~Escapable {
  func d() {
    switch c {
    case .none:
      0
    case .some:
      1
    }
  }
}
