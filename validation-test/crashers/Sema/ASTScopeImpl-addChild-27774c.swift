// {"kind":"typecheck","original":"3391810c","signature":"swift::ast_scope::ASTScopeImpl::addChild(swift::ast_scope::ASTScopeImpl*, swift::ASTContext&)","signatureNext":"PatternEntryDeclScope::expandAScopeThatCreatesANewInsertionPoint"}
// The crash depends on the C++ parser's handling of this input, which ASTGen
// handles differently. Expect it to fail, so that we notice if it crashes again.
// XFAIL: parser_astgen
// RUN: not --crash %target-swift-frontend -typecheck %s
extension a {
  b { "\( { 0 > String in struct d return "\({ var c = ({) )" }0 )"
  }
