// {"kind":"typecheck","original":"e61d1199","signature":"swift::PackType::get(swift::ASTContext const&, llvm::ArrayRef<swift::Type>)","signatureAssert":"Assertion failed: (!eltTy->is<PackType>() && \"Cannot have pack directly inside another pack\"), function get","signatureNext":"TypeBase::getContextSubstitutions"}
// The crash depends on the C++ parser's handling of this input, which ASTGen
// handles differently. Expect it to fail, so that we notice if it crashes again.
// XFAIL: parser_astgen
// RUN: not --crash %target-swift-frontend -typecheck %s
actor a<each b {
    c<each d>(repeat each b -> each d)
    -> (repeat each d)
    e<g, f>(h: a<g>) -> f
  {
    h.c(
