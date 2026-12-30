// {"extraArgs":["-enable-sil-opaque-values"],"kind":"emit-sil","signature":"swift::verificationFailure(llvm::Twine const&, swift::SILInstruction const*, llvm::function_ref<void (swift::SILPrintContext&)>)","signatureNext":"SILVerifierBase::visitTupleInst"}
// RUN: not --crash %target-swift-frontend -emit-sil -o /dev/null -enable-sil-opaque-values %s
class a {
}
func b<c>(d: c) -> (c, some AnyObject, Int) {
  (d, a(), 0)
}
