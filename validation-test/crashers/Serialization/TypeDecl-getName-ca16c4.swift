// {"extraArgs":["-experimental-allow-module-with-compiler-errors"],"kind":"emit-module","original":"53abf90f","signature":"swift::TypeDecl::getName() const","signatureAssert":"Assertion failed: (Index < this->size() && \"Invalid index!\"), function operator[]"}
// RUN: not --crash %target-swift-frontend -emit-module -o /dev/null -experimental-allow-module-with-compiler-errors %s
extension {
  enum a: b, Codable {
    case c(
