// {"kind":"typecheck","original":"f2ee8d19","signature":"(anonymous namespace)::Verifier::checkSourceRanges(swift::SourceRange, swift::ASTWalker::ParentTy, llvm::function_ref<void ()>)","signatureNext":"Verifier::walkToStmtPost"}
// The C++ parser puts the operand-less 'yield''s ErrorExpr at EOF, past the end of the
// unterminated accessor body; swift-syntax parses 'yield' there as an identifier.
// XFAIL: parser_astgen
// RUN: not --crash %target-swift-frontend -typecheck %s
var a {
  _modify {
    yield
