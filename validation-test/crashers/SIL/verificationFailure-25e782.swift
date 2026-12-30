// {"extraArgs":["-sil-verify-all"],"kind":"emit-sil","original":"145be25d","signature":"swift::verificationFailure(llvm::Twine const&, swift::SILInstruction const*, llvm::function_ref<void (swift::SILPrintContext&)>)","signatureNext":"SILVerifierBase::visitInitBorrowAddrInst"}
// RUN: not --crash %target-swift-frontend -emit-sil -o /dev/null -sil-verify-all %s
@available(SwiftStdlib 6.2, *)
struct a {
  static func b() {
    Ref(self)
  }
}
