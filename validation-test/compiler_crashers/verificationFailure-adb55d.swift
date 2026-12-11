// {"kind":"emit-silgen","signature":"swift::verificationFailure(llvm::Twine const&, swift::SILInstruction const*, llvm::function_ref<void (swift::SILPrintContext&)>)","signatureNext":"SILVerifier::verifyLocalArchetype"}
// RUN: not --crash %target-swift-frontend -emit-silgen %s
func a<b, c>(_: b, d: (b) -> c) {
}
class e {
  func g() {
    let h = {
      () -> Self in
    }
    a(h) {
      f in
    }
  }
}
