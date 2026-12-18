// {"kind":"emit-silgen","original":"1efc5c89","signature":"swift::verificationFailure(llvm::Twine const&, swift::SILInstruction const*, llvm::function_ref<void (swift::SILPrintContext&)>)","signatureNext":"SILVerifierBase::visitUnconditionalCheckedCastInst"}
// RUN: not --crash %target-swift-frontend -emit-silgen -o /dev/null %s
class a {
  func b<c: AnyObject>(d: borrowing c) {
    e {
      d as! Self
    }
  }
}
func e(f: () -> Void) {
}
