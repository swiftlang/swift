// {"extraArgs":["-enable-sil-opaque-values"],"kind":"emit-silgen","signature":"swift::verificationFailure(llvm::Twine const&, swift::SILInstruction const*, llvm::function_ref<void (swift::SILPrintContext&)>)","signatureNext":"SILVerifierBase::visitPartialApplyInst"}
// RUN: not --crash %target-swift-frontend -emit-silgen -o /dev/null -enable-sil-opaque-values %s
struct a {
  var b: Int
  var c: Int {
    @storageRestrictions(accesses: b)
    init {
      newValue == 0 || b == 0
    }
    get {
    }
  }
}
