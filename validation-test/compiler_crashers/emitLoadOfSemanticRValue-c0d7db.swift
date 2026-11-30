// {"extraArgs":["-enable-experimental-feature","AddressableParameters"],"kind":"emit-silgen","signature":"emitLoadOfSemanticRValue(swift::Lowering::SILGenFunction&, swift::SILLocation, swift::SILValue, swift::Lowering::TypeLowering const&, swift::IsTake_t)","signatureAssert":"Assertion failed: (isa<To>(Val) && \"cast<Ty>() argument of incompatible type!\"), function cast","signatureNext":"Lowering::SILGenFunction::emitSemanticLoad"}
// RUN: not --crash %target-swift-frontend -emit-silgen -enable-experimental-feature AddressableParameters %s
// REQUIRES: swift_feature_AddressableParameters
func a(b: @_addressable(Int)  -> Int) {
  b(2)
}
