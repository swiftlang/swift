// {"extraArgs":["-sil-verify-all","-enable-experimental-feature","OnceFunctions","-enable-experimental-feature","NewMoveChecker"],"kind":"emit-sil","original":"4c6e912d","signature":"swift::verificationFailure(llvm::Twine const&, swift::SILInstruction const*, llvm::function_ref<void (swift::SILPrintContext&)>)","signatureNext":"SILVerifierBase::visitCopyValueInst"}
// RUN: not --crash %target-swift-frontend -emit-sil -sil-verify-all -enable-experimental-feature OnceFunctions -enable-experimental-feature NewMoveChecker %s
// REQUIRES: swift_feature_NewMoveChecker
// REQUIRES: swift_feature_OnceFunctions
func a<b>(c: @once () -> b) {
  let d = c
  d()
}
