// {"kind":"typecheck","original":"b523a00a","signature":"swift::TypeDecl::getName() const","signatureAssert":"Assertion failed: (elementTy->mayEscape()), function applyElementTypeToBinding"}
// RUN: not --crash %target-swift-frontend -typecheck %s
enum a
  extension {
    func b(c:) {
      a + c + 1000
