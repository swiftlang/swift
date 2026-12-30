// {"kind":"emit-sil","signature":"swift::SILInstruction::getStackDeallocation() const","signatureAssert":"Assertion failed: (isa_and_nonnull<BeginApplyInst>( alloc->getDefiningInstructionOrTerminator()) || isa_and_nonnull<TryBeginApplyInst>( alloc->getDefiningInstructionOrTerminator())), function getStackDeallocation","signatureNext":"StackNesting::fixNesting"}
// RUN: not --crash %target-swift-frontend -emit-sil -o /dev/null %s
var p: Any {
  _read {
  }
}
func i(_: Any) {
}
@_noLocks func j() {
  i(p)
}
