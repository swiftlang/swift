// {"kind":"typecheck","original":"9356f220","signature":"swift::Mangle::ASTMangler::appendType(swift::Type, swift::GenericSignature, swift::ValueDecl const*)","signatureAssert":"Assertion failed: (subs.isIdentity()), function appendOpaqueTypeArchetype","signatureNext":"Mangle::ASTMangler::appendBoundGenericArgs"}
// The crash depends on the C++ parser's handling of this input, which ASTGen
// handles differently. Expect it to fail, so that we notice if it crashes again.
// XFAIL: parser_astgen
// RUN: not --crash %target-swift-frontend -typecheck %s
protocol a
  protocol b {
    associatedtype c
  }
  struct d < each e
    struct i < each c : b {
      f < each g where repeat (each c).c == each g {
        func h -> d<some a>
