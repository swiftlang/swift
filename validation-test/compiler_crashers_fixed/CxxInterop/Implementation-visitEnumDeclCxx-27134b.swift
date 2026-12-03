// {"extraArgs":["-experimental-allow-module-with-compiler-errors","-cxx-interoperability-mode=default","-emit-clang-header-min-access","internal","-emit-clang-header-path","/dev/null"],"kind":"typecheck","original":"00e0f063","signature":"swift::DeclAndTypePrinter::Implementation::visitEnumDeclCxx(swift::EnumDecl*)::'lambda'(swift::EnumElementDecl*)::operator()(swift::EnumElementDecl*) const","signatureAssert":"Assertion failed: (!empty()), function front","signatureNext":"ClangValueTypePrinter::printValueTypeDecl"}
// RUN: %target-swift-frontend -typecheck -verify -experimental-allow-module-with-compiler-errors -cxx-interoperability-mode=default -emit-clang-header-min-access internal -emit-clang-header-path /dev/null %s
enum a {
  case b()
  // expected-error@-1 {{enum element with associated values must have at least one associated value}}
  // expected-note@-2 {{did you mean to remove the empty associated value list?}}
  // expected-note@-3 {{did you mean to explicitly add a 'Void' associated value?}}
  case c
}
