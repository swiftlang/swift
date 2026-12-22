// {"extraArgs":["-enable-sil-opaque-values"],"kind":"emit-silgen","signature":"swift::verificationFailure(llvm::Twine const&, swift::SILInstruction const*, llvm::function_ref<void (swift::SILPrintContext&)>)","signatureNext":"SILVerifierBase::visitUncheckedAddrCastInst"}
// RUN: %target-swift-frontend -emit-silgen -enable-sil-opaque-values %s
@available(SwiftStdlib 6.2, *)
struct a {
  var b: InlineArray<2, a>
  init(c: a, d: a) {
    b = [c, d]
  }
}
