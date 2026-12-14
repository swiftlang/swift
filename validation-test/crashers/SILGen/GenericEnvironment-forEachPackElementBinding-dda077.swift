// {"extraArgs":["-enable-experimental-feature","SameElementRequirements"],"kind":"emit-silgen","signature":"void llvm::function_ref<void (swift::GenericTypeParamType*)>::callback_fn<swift::GenericEnvironment::forEachPackElementBinding(llvm::function_ref<void (swift::ElementArchetypeType*, swift::PackType*)>) const::$_0>(long, swift::GenericTypeParamType*)","signatureAssert":"Assertion failed: (isa<To>(Val) && \"cast<Ty>() argument of incompatible type!\"), function cast","signatureNext":"GenericEnvironment::forEachPackElementGenericTypeParam"}
// RUN: not --crash %target-swift-frontend -emit-silgen -enable-experimental-feature SameElementRequirements %s
// REQUIRES: swift_feature_SameElementRequirements
func g<each T, U>(t: repeat each T) where repeat each T == U {
  _ = (repeat each t)
}
