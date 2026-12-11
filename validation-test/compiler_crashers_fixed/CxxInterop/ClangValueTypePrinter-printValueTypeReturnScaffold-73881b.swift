// {"extraArgs":["-experimental-allow-module-with-compiler-errors","-cxx-interoperability-mode=default","-emit-clang-header-path","/dev/null"],"kind":"typecheck","original":"99f598ef","signature":"swift::ClangValueTypePrinter::printValueTypeReturnScaffold(swift::NominalTypeDecl const*, swift::ModuleDecl const*, llvm::function_ref<void ()>, llvm::function_ref<void (llvm::StringRef)>)","signatureAssert":"Assertion failed: (!result.isUnsupported()), function printTypeImplTypeSpecifier","signatureNext":"DeclAndTypeClangFunctionPrinter::printCxxThunkBody"}
// RUN: %target-swift-frontend -typecheck -experimental-allow-module-with-compiler-errors -cxx-interoperability-mode=default -emit-clang-header-path /dev/null %s
public struct a {
  public var b: ()?
}
