// {"kind":"emit-silgen","signature":"swift::verificationFailure(llvm::Twine const&, swift::SILInstruction const*, llvm::function_ref<void (swift::SILPrintContext&)>)","signatureNext":"SILVerifierBase::visitStoreInst"}
// RUN: not --crash %target-swift-frontend -emit-silgen -o /dev/null %s
func a<b>(_ c: (inout b) -> ()) {}
func d() {
  a { (e: inout (Any, () -> ())) in }
}
