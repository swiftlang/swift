// {"kind":"emit-silgen","signature":"swift::SILInstruction::verifyOperandOwnership(swift::SILAddressConventions*) const","signatureNext":"SILBuilder::insertImpl"}
// RUN: not --crash %target-swift-frontend -emit-silgen %s
@main
struct S {
  static func main() throws(DecodingError) {
  }
}
