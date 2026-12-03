// {"extraArgs":["-experimental-allow-module-with-compiler-errors","-enable-library-evolution","-cxx-interoperability-mode=default","-emit-clang-header-path","/dev/null"],"kind":"typecheck","original":"544199eb","signature":"void llvm::function_ref<void (swift::GenericRequirement)>::callback_fn<swift::irgen::GenericTypeRequirements::GenericTypeRequirements(swift::irgen::IRGenModule&, swift::GenericSignature)::$_0>(long, swift::GenericRequirement)","signatureAssert":"Assertion failed: (generics->isReducedType(reqt.getTypeParameter())), function operator()","signatureNext":"PolymorphicConvention::enumerateUnfulfilledRequirements"}
// RUN: not %target-swift-frontend -typecheck -experimental-allow-module-with-compiler-errors -enable-library-evolution -cxx-interoperability-mode=default -emit-clang-header-path /dev/null %s
public
  protocol a where b == Self
  public struct c<d
    extension c where d: a {
      public
        struct e
