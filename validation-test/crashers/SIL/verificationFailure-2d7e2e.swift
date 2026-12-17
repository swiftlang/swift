// {"extraArgs":["-enable-sil-opaque-values","-sil-verify-all"],"kind":"emit-sil","original":"0a5f2d40","signature":"swift::verificationFailure(llvm::Twine const&, swift::SILInstruction const*, llvm::function_ref<void (swift::SILPrintContext&)>)","signatureNext":"SILVerifierBase::visitDestructureStructInst"}
// RUN: not --crash %target-swift-frontend -emit-sil -o /dev/null -enable-sil-opaque-values -sil-verify-all %s
struct a<b: ~Copyable>: ~Copyable {
  var c: b
  deinit {
    _ = {
      c
    }
  }
}
