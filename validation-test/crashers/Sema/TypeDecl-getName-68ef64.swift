// {"kind":"typecheck","original":"3814c510","signature":"swift::TypeDecl::getName() const","signatureAssert":"Assertion failed: (getFromType()->is<AnyFunctionType>() && getToType()->is<AnyFunctionType>()), function FunctionTypeMismatch"}
// The crash depends on the C++ parser's handling of this input, which ASTGen
// handles differently. Expect it to fail, so that we notice if it crashes again.
// XFAIL: parser_astgen
// RUN: not --crash %target-swift-frontend -typecheck %s
extension {
  a < b {
    enum c {
      case d(Int, e : (
    }
    func f -> (() (), (), (Int (b)) -> c) {
      (i
      g, h, c.d
