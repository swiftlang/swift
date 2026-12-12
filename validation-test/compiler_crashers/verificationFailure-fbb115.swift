// {"extraArgs":["-cross-module-optimization","-sil-verify-all"],"kind":"emit-sil","original":"4dd7edf6","signature":"swift::verificationFailure(llvm::Twine const&, swift::SILInstruction const*, llvm::function_ref<void (swift::SILPrintContext&)>)","signatureNext":"SILVerifier::checkGlobalAccessInst"}
// RUN: not --crash %target-swift-frontend -emit-sil -cross-module-optimization -sil-verify-all %s
protocol a {
}
class b {
  var c: Int
  init(_ c: Int) {
    self.c = c
  }
}
struct d: a {
  let h: b
}
func e(f: Int) -> some a {
  d(h: b(f))
}
let g = e
