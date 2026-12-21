// {"extraArgs":["-enable-sil-opaque-values","-O"],"kind":"emit-sil","signature":"swift::verificationFailure(llvm::Twine const&, swift::SILInstruction const*, llvm::function_ref<void (swift::SILPrintContext&)>)","signatureNext":"SILVerifierBase::visitLoadInst"}
// RUN: not --crash %target-swift-frontend -emit-sil -enable-sil-opaque-values -O %s
class a<b> {
  var c: b
  init(c: b) {
    self.c = c
  }
}
class d<b, e>: a<(b, e)> {
  var f: e
  init(c: b, f: e) {
    self.f = f
    super.init(c: (c, f))
  }
}
