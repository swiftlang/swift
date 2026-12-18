// {"kind":"typecheck","original":"b523a00a","signature":"swift::TypeDecl::getName() const","signatureAssert":"Assertion failed: (elementTy->mayEscape()), function applyElementTypeToBinding"}
// The crash depends on the C++ parser's handling of this input, which ASTGen
// handles differently. Expect it to fail, so that we notice if it crashes again.
// XFAIL: parser_astgen
// RUN: not --crash %target-swift-frontend -typecheck %s
enum a
  extension {
    b(c:) {
      a + c + 1000
