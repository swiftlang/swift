// {"extraArgs":["-enable-experimental-feature","ParserASTGen"],"kind":"typecheck","signature":"swift::DeclAttribute::createSimple(swift::ASTContext const&, swift::DeclAttrKind, swift::SourceLoc, swift::SourceLoc)","signatureNext":"$s11swiftASTGen0B7VisitorV22generateSimpleDeclAttr9attribute4kindSo07BridgedF9AttributeVSg20_CompilerSwiftSyntax0kN0V_So0A0O0fG4KindVtF"}
// RUN: not --crash %target-swift-frontend -typecheck -enable-experimental-feature ParserASTGen %s
// REQUIRES: swift_feature_ParserASTGen
// REQUIRES: swift_swift_parser
@nonexhaustive enum E {
}
