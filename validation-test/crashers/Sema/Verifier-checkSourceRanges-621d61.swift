// {"kind":"typecheck","original":"bd10060a","signature":"(anonymous namespace)::Verifier::checkSourceRanges(swift::SourceRange, swift::ASTWalker::ParentTy, llvm::function_ref<void ()>)","signatureNext":"Verifier::walkToStmtPost"}
// The C++ parser ends the unclosed '(of value[' tuple at the interpolation's closing ')', past
// the end of the unterminated closure that holds it; ASTGen's ranges nest.
// XFAIL: parser_astgen
// RUN: not --crash %target-swift-frontend -typecheck %s
actor a {
  b {
  "\( active type { (of value[ ))"
  }
