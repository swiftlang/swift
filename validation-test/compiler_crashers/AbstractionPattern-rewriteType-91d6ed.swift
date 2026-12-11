// {"kind":"emit-silgen","signature":"swift::Lowering::AbstractionPattern::rewriteType(swift::CanGenericSignature, swift::CanType)","signatureAssert":"Assertion failed: (hasSameBasicTypeStructure(OrigType, type)), function rewriteType","signatureNext":"getIndirectApplyAbstractionPattern"}
// RUN: not --crash %target-swift-frontend -emit-silgen %s
struct a<b> {
  var d: b
}
func e<f>(c: f, g: a<@convention(c) () -> OpaquePointer>) {
  g.d()
}
