// {"extraArgs":["-experimental-allow-module-with-compiler-errors","-emit-clang-header-path","/dev/null"],"kind":"typecheck","original":"3d0db245","signature":"(anonymous namespace)::ModuleWriter::forwardDeclare(swift::EnumDecl const*)","signatureAssert":"Assertion failed: (ED->isCCompatibleEnum() || ED->hasClangNode()), function forwardDeclare","signatureNext":"ModuleWriter::writeFunc"}
// RUN: not --crash %target-swift-frontend -typecheck -experimental-allow-module-with-compiler-errors -emit-clang-header-path /dev/null %s
enum a
  @_cdecl("") func b -> a
