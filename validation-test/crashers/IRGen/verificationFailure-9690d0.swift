// {"extraArgs":["-sil-verify-all","-enable-experimental-feature","NewMoveChecker"],"kind":"emit-irgen","original":"1d2d83f4","signature":"swift::verificationFailure(llvm::Twine const&, swift::SILInstruction const*, llvm::function_ref<void (swift::SILPrintContext&)>)","signatureNext":"SILVerifierBase::visitBeginAccessInst"}
// RUN: not --crash %target-swift-frontend -emit-irgen -o /dev/null -sil-verify-all -enable-experimental-feature NewMoveChecker %s
// REQUIRES: swift_feature_NewMoveChecker
class a {
  var b: a {
    willSet {
      consume b
    }
  }
  init(c: a) {
    b = c
  }
}
