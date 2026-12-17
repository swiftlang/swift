// {"extraArgs":["-enable-experimental-feature","Lifetimes","-sil-verify-all"],"kind":"emit-sil","original":"7482f9eb","signature":"swift::verificationFailure(llvm::Twine const&, swift::SILInstruction const*, llvm::function_ref<void (swift::SILPrintContext&)>)","signatureNext":"BBState::handleScopeEndingInst"}
// RUN: not --crash %target-swift-frontend -emit-sil -o /dev/null -enable-experimental-feature Lifetimes -sil-verify-all %s
// REQUIRES: swift_feature_Lifetimes
struct a<b>: ~Escapable {
}
enum c<b>: ~Copyable {
  case d(Cell<b>)
  case e
}
func f<b>(_: borrowing Cell<b>) -> a<b> {
}
func g<b>(h: borrowing c<b>) -> a<b>? {
  switch h {
  case .d(let i):
    return f(i)
  case .e:
    return nil
  }
}
