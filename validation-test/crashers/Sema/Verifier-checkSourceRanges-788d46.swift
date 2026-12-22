// {"kind":"typecheck","original":"441eb0b8","signature":"(anonymous namespace)::Verifier::checkSourceRanges(swift::SourceRange, swift::ASTWalker::ParentTy, llvm::function_ref<void ()>)","signatureNext":"Verifier::dispatchVisitPost"}
// The C++ parser ends the unclosed 'String(' at the interpolation's closing ')', past the end
// of the unterminated closure that holds it; ASTGen's ranges nest.
// XFAIL: parser_astgen
// RUN: not --crash %target-swift-frontend -typecheck %s
"""
registers \(each as separator * transform { String( { $0
radix
6 ) })
"""})
"""
