// {"extraArgs":["-enable-library-evolution"],"kind":"emit-silgen","signature":"(anonymous namespace)::OperandOwnershipClassifier::visitFullApply(swift::FullApplySite)","signatureAssert":"Assertion failed: (false && \"Illegal convention for non-address types\"), function getFunctionArgOwnership","signatureNext":"Operand::getOperandOwnership"}
// RUN: not --crash %target-swift-frontend -emit-silgen -o /dev/null -enable-library-evolution %s
public enum a: Error {
}
@main struct b {
  static func main() throws(a) {
  }
}
