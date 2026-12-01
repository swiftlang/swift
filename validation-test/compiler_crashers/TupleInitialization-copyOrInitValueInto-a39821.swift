// {"extraArgs":["-enable-sil-opaque-values"],"kind":"emit-silgen","original":"27bc7b6b","signature":"swift::Lowering::TupleInitialization::copyOrInitValueInto(swift::Lowering::SILGenFunction&, swift::SILLocation, swift::Lowering::ManagedValue, bool)","signatureAssert":"Assertion failed: (!containsPackExpansion), function copyOrInitValueInto","signatureNext":"copyOrInitValuesInto"}
// RUN: not --crash %target-swift-frontend -emit-silgen -enable-sil-opaque-values %s
func a<each b>(c: repeat each b) -> (repeat each b) {
  let d = (repeat each c)
  return d
}
