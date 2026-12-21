// {"kind":"typecheck","original":"aef0bffd","signature":"swift::TypeDecl::getName() const","signatureAssert":"Assertion failed: (!bool(ActiveChoice)), function ~ConjunctionStep"}
// RUN: not --crash %target-swift-frontend -typecheck %s
extension {
  func a(b: Bool) -> (Equatable, some FloatingPoint) {
    ^if b {
      return (1, 1.0)
