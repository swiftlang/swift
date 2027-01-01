// {"extraArgs":["-enable-experimental-feature","ParserASTGen"],"kind":"typecheck","original":"ee2d6669","signature":"bool (anonymous namespace)::StmtChecker::typeCheckStmt<swift::Stmt>(swift::Stmt*&)","signatureNext":"StmtChecker::typeCheckASTNode"}
// RUN: not --crash %target-swift-frontend -typecheck -enable-experimental-feature ParserASTGen %s
// REQUIRES: swift_feature_ParserASTGen
yield a
