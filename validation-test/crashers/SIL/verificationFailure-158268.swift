// {"extraArgs":["-enable-sil-opaque-values","-sil-verify-all"],"kind":"emit-sil","original":"f422b5f4","signature":"swift::verificationFailure(llvm::Twine const&, swift::SILInstruction const*, llvm::function_ref<void (swift::SILPrintContext&)>)","signatureNext":"SILVerifierBase::visitTupleInst"}
// RUN: not --crash %target-swift-frontend -emit-sil -o /dev/null -enable-sil-opaque-values -sil-verify-all %s
func a<b, c: AnyObject>(
  d: Any
) -> (b?, Bool, c?, Bool) {
  let e = d as? b
  let f = d is b
  let g = d as? c
  let h = d is c
  return (e, f, g, h)
}
