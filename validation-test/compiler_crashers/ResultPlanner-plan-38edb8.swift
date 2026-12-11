// {"extraArgs":["-enable-experimental-feature","AddressableParameters"],"kind":"emit-silgen","signature":"(anonymous namespace)::ResultPlanner::plan(swift::Lowering::AbstractionPattern, swift::CanType, swift::Lowering::AbstractionPattern, swift::CanType, swift::CanTypeWrapper<swift::SILFunctionType>, swift::CanTypeWrapper<swift::SILFunctionType>)","signatureAssert":"Assertion failed: (AllInnerResults.empty()), function plan","signatureNext":"buildThunkBody"}
// RUN: not --crash %target-swift-frontend -emit-silgen -enable-experimental-feature AddressableParameters %s
// REQUIRES: swift_feature_AddressableParameters
func a(_: () -> Void, b: (@_addressable()  -> Void) -> Void) {
  a({
  }) { c in
  }
}
