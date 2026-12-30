// {"extraArgs":["-enable-experimental-feature","ParserASTGen"],"kind":"typecheck","original":"dcfe228c","signature":"$s11swiftASTGen0B7VisitorV8generate15memberBlockItemSo11BridgedDeclVSg20_CompilerSwiftSyntax06MemberfgL0V_tF","signatureNext":"$s11swiftASTGen0B7VisitorV8generate19memberBlockItemListSaySo11BridgedDeclVG20_CompilerSwiftSyntax06MemberfghM0V_tFyAI0nfgM0VXEfU0_"}
// RUN: not --crash %target-swift-frontend -typecheck -enable-experimental-feature ParserASTGen %s
// REQUIRES: swift_feature_ParserASTGen
// REQUIRES: swift_swift_parser
struct a {
  #dsohandle
}
