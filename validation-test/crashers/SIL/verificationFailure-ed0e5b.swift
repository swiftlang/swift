// {"extraArgs":["-enable-sil-opaque-values"],"kind":"emit-sil","signature":"swift::verificationFailure(llvm::Twine const&, swift::SILInstruction const*, llvm::function_ref<void (swift::SILPrintContext&)>)","signatureNext":"SILVerifierBase::visitStoreInst"}
// RUN: not --crash %target-swift-frontend -emit-sil -o /dev/null -enable-sil-opaque-values %s
public
  protocol a
{
}
extension Int: a {
  @_borrowed public var b: some a {
    1
  }
}
