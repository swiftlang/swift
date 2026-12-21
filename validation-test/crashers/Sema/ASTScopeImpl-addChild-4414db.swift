// {"kind":"typecheck","signature":"swift::ast_scope::ASTScopeImpl::addChild(swift::ast_scope::ASTScopeImpl*, swift::ASTContext&)","signatureNext":"ScopeCreator::addToScopeTreeAndReturnInsertionPoint"}
// The C++ parser starts a top-level node inside the split '>>' token, overlapping the func.
// XFAIL: parser_astgen
// RUN: not --crash %target-swift-frontend -typecheck %s
func a < >>
