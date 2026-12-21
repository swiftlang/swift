// {"extraArgs":["-experimental-allow-module-with-compiler-errors","-cxx-interoperability-mode=default","-emit-clang-header-min-access","internal","-emit-clang-header-path","/dev/null"],"kind":"typecheck","original":"0bfc4b2f","signature":"swift::Mangle::ASTMangler::appendDeclName(swift::ValueDecl const*, swift::DeclBaseName, bool)","signatureAssert":"Assertion failed: (AllowNamelessEntities && \"attempt to mangle unnamed decl\"), function appendDeclName","signatureNext":"Mangle::ASTMangler::appendEntity"}
// The C++ parser builds a bare 'case' as an enum element with an empty name, which no
// identifier can spell; ASTGen drops the element.
// XFAIL: parser_astgen
// RUN: not --crash %target-swift-frontend -typecheck -experimental-allow-module-with-compiler-errors -cxx-interoperability-mode=default -emit-clang-header-min-access internal -emit-clang-header-path /dev/null %s
enum a {
  case b
  case
}
struct f<c, d> {
  var e: a
  func f() where c == <#type#>
}
