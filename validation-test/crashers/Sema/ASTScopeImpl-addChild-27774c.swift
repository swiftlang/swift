// {"kind":"typecheck","original":"3391810c","signature":"swift::ast_scope::ASTScopeImpl::addChild(swift::ast_scope::ASTScopeImpl*, swift::ASTContext&)","signatureNext":"PatternEntryDeclScope::expandAScopeThatCreatesANewInsertionPoint"}
// The C++ parser ends the unclosed '({)' paren at the interpolation's closing ')', past the end
// of the unterminated closure that holds 'var c'; ASTGen's ranges nest.
// XFAIL: parser_astgen
// RUN: not --crash %target-swift-frontend -typecheck %s
extension a {
  b { "\( { 0 > String in struct d return "\({ var c = ({) )" }0 )"
  }
