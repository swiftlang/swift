// {"extraArgs":["-enable-experimental-feature","NewMoveChecker"],"kind":"emit-sil","signature":"(anonymous namespace)::RawSILInstLowering::run()","signatureAssert":"Assertion failed: (b.getASTContext().hadError() && \"DI diagnoses a re-initialization without a setter\"), function lowerAssignOrInitInstruction","signatureNext":"SILPassManager::runPassOnFunction"}
// RUN: not --crash %target-swift-frontend -emit-sil -o /dev/null -enable-experimental-feature NewMoveChecker %s
// REQUIRES: swift_feature_NewMoveChecker
struct a<b> {
  var c: b {
    init {
    }
    get {
    }
  }
  init(d: b) {
    c = d
  }
}
