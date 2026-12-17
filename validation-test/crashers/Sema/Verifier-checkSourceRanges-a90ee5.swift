// {"kind":"typecheck","original":"f2ee8d19","signature":"(anonymous namespace)::Verifier::checkSourceRanges(swift::SourceRange, swift::ASTWalker::ParentTy, llvm::function_ref<void ()>)","signatureNext":"Verifier::walkToStmtPost"}
// RUN: not --crash %target-swift-frontend -typecheck %s
var a {
  _modify {
    yield
