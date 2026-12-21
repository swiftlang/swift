// {"extraArgs":["-sil-verify-all"],"kind":"emit-sil","signature":"swift::verificationFailure(llvm::Twine const&, swift::SILInstruction const*, llvm::function_ref<void (swift::SILPrintContext&)>)","signatureNext":"SILVerifier::checkSwitchEnumInst"}
// RUN: not --crash %target-swift-frontend -emit-sil -sil-verify-all %s
struct a: ~Copyable {
  var b: Int
}
struct d: ~Copyable {
  var e: a?
}
func f(c: consuming d?) {
  (consume c)!.e?.b
}
