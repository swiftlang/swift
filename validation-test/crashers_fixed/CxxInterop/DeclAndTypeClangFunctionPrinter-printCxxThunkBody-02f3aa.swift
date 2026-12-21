// {"extraArgs":["-experimental-allow-module-with-compiler-errors","-cxx-interoperability-mode=default","-emit-clang-header-min-access","internal","-emit-clang-header-path","/dev/null"],"kind":"typecheck","original":"e7101bd9","signature":"void llvm::function_ref<void (swift::LoweredFunctionSignature::GenericRequirementParameter const&)>::callback_fn<swift::DeclAndTypeClangFunctionPrinter::printCxxThunkBody(swift::AbstractFunctionDecl const*, swift::LoweredFunctionSignature const&, llvm::StringRef, swift::NominalTypeDecl const*, swift::ModuleDecl const*, swift::Type, swift::ParameterList const*, bool, swift::AnyFunctionType const*, bool, std::__1::optional<swift::IRABIDetailsProvider::MethodDispatchInfo>)::$_16::operator()(std::__1::optional<llvm::StringRef>) const::'lambda'(swift::LoweredFunctionSignature::GenericRequirementParameter const&)>(long, swift::LoweredFunctionSignature::GenericRequirementParameter const&)","signatureAssert":"Assertion failed: (genericRequirement.isAnyMetadata()), function operator()","signatureNext":"LoweredFunctionSignature::visitParameterList"}
// RUN: not %target-swift-frontend -typecheck -experimental-allow-module-with-compiler-errors -cxx-interoperability-mode=default -emit-clang-header-min-access internal -emit-clang-header-path /dev/null %s
protocol a
  struct b<c {
    d: c
  }
  extension b where c: a {
    enum e {
      case g
      case f
