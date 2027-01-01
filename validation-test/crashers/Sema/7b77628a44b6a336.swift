// {"extraArgs":["-experimental-skip-all-function-bodies","-enable-experimental-feature","ParserASTGen"],"kind":"typecheck","original":"a6bd16a6","signature":"$s11swiftASTGen14DelayedRegionsC4node2at2asx20_CompilerSwiftSyntax16AbsolutePositionV_xmtAG0J8ProtocolRzlFAG011MemberBlockJ0V_Tt1g5","signatureNext":"$s11swiftASTGen12buildMembers10diagEngine13sourceFilePtr4decl0J7Context3ctx9bodyStart06outputK08callbackSo18BridgedFingerprintVSo0q10DiagnosticF0V_SvSo0Q4DeclVSo0qtK0VSo0Q10ASTContextVSo0A0O9SourceLocVSvyAP_SvtXCtFTf4nndnnnnn_n"}
// RUN: not --crash %target-swift-frontend -typecheck -experimental-skip-all-function-bodies -enable-experimental-feature ParserASTGen %s
// REQUIRES: swift_feature_ParserASTGen
// REQUIRES: swift_swift_parser
struct a> {
}
