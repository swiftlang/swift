// {"kind":"emit-sil","original":"a17af8c6","signature":"swift::verificationFailure(llvm::Twine const&, swift::SILInstruction const*, llvm::function_ref<void (swift::SILPrintContext&)>)","signatureNext":"SILVerifierBase::visitStoreInst"}
// RUN: %target-swift-frontend -emit-sil %s
protocol a {
  associatedtype b
  @_borrowed
  var c: (b, b) {
    get
  }
}
func d<e: a>(f: e) where e.b == Int {
  f.c
}
