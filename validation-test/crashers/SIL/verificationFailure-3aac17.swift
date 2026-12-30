// {"extraArgs":["-enable-sil-opaque-values","-sil-verify-all"],"kind":"emit-sil","signature":"swift::verificationFailure(llvm::Twine const&, swift::SILInstruction const*, llvm::function_ref<void (swift::SILPrintContext&)>)","signatureNext":"SILVerifierBase::visitStoreBorrowInst"}
// RUN: not --crash %target-swift-frontend -emit-sil -o /dev/null -enable-sil-opaque-values -sil-verify-all %s
@available(SwiftStdlib 6.2, *)
struct a {
  var b: InlineArray<1, String>
  var c: String {
    borrow {
      b[0]
    }
  }
}
