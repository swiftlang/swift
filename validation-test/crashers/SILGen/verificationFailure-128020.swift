// {"kind":"emit-silgen","signature":"swift::verificationFailure(llvm::Twine const&, swift::SILInstruction const*, llvm::function_ref<void (swift::SILPrintContext&)>)","signatureNext":"SILVerifierBase::visitBranchInst"}
// RUN: not --crash %target-swift-frontend -emit-silgen %s
func a(b: borrowing Int, c: Bool) -> Int {
  if c {
    return b
  } else {
    let d = b
    return d
  }
}
