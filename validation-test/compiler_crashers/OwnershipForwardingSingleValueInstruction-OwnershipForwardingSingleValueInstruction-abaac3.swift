// {"kind":"emit-silgen","signature":"swift::OwnershipForwardingSingleValueInstruction::OwnershipForwardingSingleValueInstruction(swift::SILInstructionKind, swift::SILDebugLocation, swift::SILType, swift::ValueOwnershipKind, bool)","signatureAssert":"Assertion failed: (ownershipKind && \"invalid forwarding ownership\"), function ForwardingInstruction","signatureNext":"TupleInst::create"}
// RUN: not --crash %target-swift-frontend -emit-silgen %s
enum a {
}
typealias b = (String, () -> Int)
class c<g, d> {
  func e(f: g) async -> g {
  }
}
class h: c<b, a> {
  override func e(f: b?) async -> b {
  }
}
