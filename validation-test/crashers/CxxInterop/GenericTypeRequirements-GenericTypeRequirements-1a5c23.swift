// {"extraArgs":["-experimental-allow-module-with-compiler-errors","-emit-objc-header-path","/dev/null","-cxx-interoperability-mode=default"],"kind":"typecheck","signature":"void llvm::function_ref<void (swift::GenericRequirement)>::callback_fn<swift::irgen::GenericTypeRequirements::GenericTypeRequirements(swift::irgen::IRGenModule&, swift::GenericSignature)::$_0>(long, swift::GenericRequirement)","signatureAssert":"Assertion failed: (generics->isReducedType(reqt.getTypeParameter())), function operator()","signatureNext":"PolymorphicConvention::enumerateUnfulfilledRequirements"}
// RUN: not --crash %target-swift-frontend -typecheck -experimental-allow-module-with-compiler-errors -emit-objc-header-path /dev/null -cxx-interoperability-mode=default %s
protocol a where b == Self {
}
class c<g: a> {
}
public struct d<f>: a {
  public var e: c<d>
}
