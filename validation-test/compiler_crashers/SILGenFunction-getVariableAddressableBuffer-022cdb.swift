// {"extraArgs":["-enable-experimental-feature","AddressableParameters"],"kind":"emit-silgen","signature":"swift::Lowering::SILGenFunction::getVariableAddressableBuffer(swift::VarDecl*, swift::SILLocation, swift::ValueOwnership)","signatureAssert":"Assertion failed: (addressableBuffer && addressableBuffer->insertPoint && \"didn't find an insertion point for the addressable buffer\"), function getVariableAddressableBuffer","signatureNext":"Lowering::SILGenFunction::tryEmitAddressableParameterAsAddress"}
// RUN: not --crash %target-swift-frontend -emit-silgen -enable-experimental-feature AddressableParameters %s
// REQUIRES: swift_feature_AddressableParameters
struct a {
}
func b(_: @_addressable a) {
}
func c<d>(_: d, _: Bool) -> (a, d) {
}
func e<d, f>(
  h: d,
  j: f,
  k: Bool
) {
  var l: Int
  guard let (m, _) = c(h, k) else {
  }
  switch (m, l) {
  case (var g, let i):
    fallthrough
  case (let g, var i):
    b(g)
  }
}
