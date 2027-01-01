// {"extraArgs":["-enable-experimental-feature","NewMoveChecker","-sil-verify-all"],"kind":"emit-sil","signature":"swift::verificationFailure(llvm::Twine const&, swift::SILInstruction const*, llvm::function_ref<void (swift::SILPrintContext&)>)","signatureNext":"SILVerifierBase::visitStoreInst"}
// RUN: not --crash %target-swift-frontend -emit-sil -o /dev/null -enable-experimental-feature NewMoveChecker -sil-verify-all %s
// REQUIRES: swift_feature_NewMoveChecker
struct a<b> {
  var c: b
  init() {
  }
}
