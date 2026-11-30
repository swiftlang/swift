// {"extraArgs":["-experimental-allow-module-with-compiler-errors","-cxx-interoperability-mode=default","-emit-clang-header-path","/dev/null"],"kind":"typecheck","original":"b0fe2115","signature":"swift::DeclAndTypePrinter::Implementation::visitEnumDeclCxx(swift::EnumDecl*)::'lambda'(swift::EnumElementDecl*)::operator()(swift::EnumElementDecl*) const","signatureAssert":"Assertion failed: (!empty()), function front","signatureNext":"ClangValueTypePrinter::printValueTypeDecl"}
// RUN: %target-swift-frontend -typecheck -experimental-allow-module-with-compiler-errors -cxx-interoperability-mode=default -emit-clang-header-path /dev/null %s
public enum a {
  case b
  case c()
}
