// {"extraArgs":["-enable-experimental-feature","ParserASTGen"],"kind":"typecheck","signature":"swift::DeclAttribute::createSimple(swift::ASTContext const&, swift::DeclAttrKind, swift::SourceLoc, swift::SourceLoc)","signatureNext":"BridgedDeclAttribute_createSimple"}
// RUN: not --crash %target-swift-frontend -typecheck -enable-experimental-feature ParserASTGen %s
// REQUIRES: swift_feature_ParserASTGen
// REQUIRES: swift_swift_parser
@nonexhaustive enum E {
}
