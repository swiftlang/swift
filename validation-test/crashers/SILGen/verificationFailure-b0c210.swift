// {"extraArgs":["-enable-sil-opaque-values","-enable-implicit-dynamic"],"kind":"emit-silgen","original":"0dbe55e5","signature":"swift::verificationFailure(llvm::Twine const&, swift::SILInstruction const*, llvm::function_ref<void (swift::SILPrintContext&)>)","signatureNext":"SILVerifierBase::visitUncheckedBitwiseCastInst"}
// RUN: not --crash %target-swift-frontend -emit-silgen -o /dev/null -enable-sil-opaque-values -enable-implicit-dynamic %s
protocol a {
}
struct b<c: a> {
  func d(e: borrowing c) -> some a {
    e
  }
}
