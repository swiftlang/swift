// {"kind":"emit-silgen","signature":"swift::SILInstruction::verifyOperandOwnership(swift::SILAddressConventions*) const","signatureNext":"SILBuilder::insertImpl"}
// RUN: not --crash %target-swift-frontend -emit-silgen %s
func a(b: borrowing Bool) {
  if b {
  }
}
