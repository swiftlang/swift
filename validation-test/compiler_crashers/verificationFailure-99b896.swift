// {"extraArgs":["-sil-verify-all"],"kind":"emit-ir","signature":"swift::verificationFailure(llvm::Twine const&, swift::SILInstruction const*, llvm::function_ref<void (swift::SILPrintContext&)>)","signatureNext":"SILVerifierBase::visitAllocPackMetadataInst"}
// RUN: not --crash %target-swift-frontend -emit-ir -sil-verify-all %s
@available(SwiftStdlib 6.0, *)
class a<each b> {
  var c: a?
}
