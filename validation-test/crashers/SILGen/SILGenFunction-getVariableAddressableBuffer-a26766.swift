// {"extraArgs":["-enable-experimental-feature","AddressableParameters"],"kind":"emit-silgen","signature":"swift::Lowering::SILGenFunction::getVariableAddressableBuffer(swift::VarDecl*, swift::SILLocation, swift::ValueOwnership)","signatureAssert":"Assertion failed: (ownership == ValueOwnership::Shared), function getVariableAddressableBuffer","signatureNext":"Lowering::SILGenFunction::tryEmitAddressableParameterAsAddress"}
// RUN: not --crash %target-swift-frontend -emit-silgen -enable-experimental-feature AddressableParameters %s
// REQUIRES: swift_feature_AddressableParameters
struct a {
}
struct b {
  var c: a
}
struct d {
  var e: b
}
struct f {
  init(_: @_addressable a) {
  }
}
func g<h>(i: h, j: d) {
  f(j.e.c)
}
