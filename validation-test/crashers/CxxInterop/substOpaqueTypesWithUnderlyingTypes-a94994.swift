// {"extraArgs":["-experimental-allow-module-with-compiler-errors","-cxx-interoperability-mode=default","-emit-clang-header-min-access","internal","-emit-clang-header-path","/dev/null"],"kind":"typecheck","original":"2d964991","signature":"swift::substOpaqueTypesWithUnderlyingTypes(swift::CanType, swift::TypeExpansionContext)","signatureNext":"Lowering::TypeConverter::computeLoweredRValueType::LoweredRValueTypeVisitor::visitType"}
// The crash depends on the C++ parser's handling of this input, which ASTGen
// handles differently. Expect it to fail, so that we notice if it crashes again.
// XFAIL: parser_astgen
// RUN: not --crash %target-swift-frontend -typecheck -experimental-allow-module-with-compiler-errors -cxx-interoperability-mode=default -emit-clang-header-min-access internal -emit-clang-header-path /dev/null %s
protocol a
  func b<c: a>(c ) -> some a {
    b(d(
  }
  func d -> some a {
    b(d(
