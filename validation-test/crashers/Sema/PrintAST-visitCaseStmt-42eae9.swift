// {"extraArgs":["-language-mode","6","-enable-library-evolution","-emit-module-interface-path","/dev/null","-experimental-lazy-typecheck"],"kind":"typecheck","original":"7d89e8d4","signature":"(anonymous namespace)::PrintAST::visitCaseStmt(swift::CaseStmt*)","signatureNext":"PrintAST::printASTNodes"}
// RUN: not --crash %target-swift-frontend -typecheck -language-mode 6 -enable-library-evolution -emit-module-interface-path /dev/null -experimental-lazy-typecheck %s
do {
} catch is a {
}
