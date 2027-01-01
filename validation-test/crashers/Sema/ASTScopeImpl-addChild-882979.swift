// {"extraArgs":["-enable-experimental-feature","ParserASTGen"],"kind":"typecheck","signature":"swift::ast_scope::ASTScopeImpl::addChild(swift::ast_scope::ASTScopeImpl*, swift::ASTContext&)","signatureNext":"ParameterListScope::expandAScopeThatDoesNotCreateANewInsertionPoint"}
// RUN: not --crash %target-swift-frontend -typecheck -enable-experimental-feature ParserASTGen %s
// REQUIRES: swift_feature_ParserASTGen
// REQUIRES: swift_swift_parser
func a(: <#type#> = "\( #/ " /# )");
