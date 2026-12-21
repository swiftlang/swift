// {"kind":"typecheck","original":"9356f220","signature":"swift::Mangle::ASTMangler::appendType(swift::Type, swift::GenericSignature, swift::ValueDecl const*)","signatureAssert":"Assertion failed: (subs.isIdentity()), function appendOpaqueTypeArchetype","signatureNext":"Mangle::ASTMangler::appendBoundGenericArgs"}
// RUN: not --crash %target-swift-frontend -typecheck %s
protocol a
  protocol b {
    associatedtype c
  }
  struct d < each e
    struct i < each c : b {
      func f < each g where repeat (each c).c == each g {
        func h -> d<some a>
