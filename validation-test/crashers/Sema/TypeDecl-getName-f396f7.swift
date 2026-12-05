// {"kind":"typecheck","original":"aef0bffd","signature":"swift::TypeDecl::getName() const","signatureAssert":"Assertion failed: (!bool(ActiveChoice)), function ~ConjunctionStep"}
// The crash depends on the C++ parser's handling of this input, which ASTGen
// handles differently. Expect it to fail, so that we notice if it crashes again.
// XFAIL: parser_astgen
// RUN: not --crash %target-swift-frontend -typecheck %s
extension {
  a(b: Bool) -> (Equatable, some FloatingPoint) {&
    if b {
      return (1
      1.0
