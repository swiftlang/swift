// {"extraArgs":["-enable-sil-opaque-values"],"kind":"emit-sil","original":"b554398c","signature":"getProjectedDefOperand(swift::SILValue)","signatureAssert":"Assertion failed: (value->getOwnershipKind() == OwnershipKind::Guaranteed), function getProjectedDefOperand","signatureNext":"lowerAddress"}
// RUN: not --crash %target-swift-frontend -emit-sil -enable-sil-opaque-values %s
@available(SwiftStdlib 6.2, *)
struct a<let b: Int> {
  var c: InlineArray<b, UInt8>
}
