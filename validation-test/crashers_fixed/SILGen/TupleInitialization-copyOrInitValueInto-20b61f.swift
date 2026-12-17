// {"extraArgs":["-enable-sil-opaque-values"],"kind":"emit-silgen","original":"46eb62f6","signature":"swift::Lowering::TupleInitialization::copyOrInitValueInto(swift::Lowering::SILGenFunction&, swift::SILLocation, swift::Lowering::ManagedValue, bool)","signatureAssert":"Assertion failed: (!containsPackExpansion), function copyOrInitValueInto","signatureNext":"copyOrInitValuesInto"}
// RUN: %target-swift-frontend -emit-silgen -enable-sil-opaque-values %s
@available(SwiftStdlib 6.0, *)
struct a<each b> {
  var c: (repeat each b)
}
