// {"kind":"typecheck","original":"ac662051","signature":"swift::TypeDecl::getName() const","signatureAssert":"Assertion failed: (CapturedExpansions.count(func) == 0 && \"Cannot reset captured expansions\"), function setCapturedExpansions"}
// The crash depends on the C++ parser's handling of this input, which ASTGen
// handles differently. Expect it to fail, so that we notice if it crashes again.
// XFAIL: parser_astgen
// RUN: not --crash %target-swift-frontend -typecheck %s
extension {
a {
{ ( repeat {
