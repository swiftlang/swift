// {"kind":"emit-silgen","original":"b6d37453","signature":"swift::verificationFailure(llvm::Twine const&, swift::SILInstruction const*, llvm::function_ref<void (swift::SILPrintContext&)>)","signatureNext":"SILVerifierBase::visitThrowInst"}
// RUN: not --crash %target-swift-frontend -emit-silgen %s
enum a: Error {
}
func b(_: Int8, _: UnsafeRawPointer) throws(a) {
}
func c(d: UnsafeRawPointer) {
  Task { () throws(a) in
    try b(1, d)
  }
}
