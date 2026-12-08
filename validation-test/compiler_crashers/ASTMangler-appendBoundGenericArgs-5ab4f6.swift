// {"kind":"typecheck","signature":"swift::Mangle::ASTMangler::appendBoundGenericArgs(swift::Type, swift::GenericSignature, bool&, swift::ValueDecl const*)","signatureAssert":"Assertion failed: (subs.isIdentity()), function appendOpaqueTypeArchetype","signatureNext":"Mangle::ASTMangler::appendType"}
// RUN: not --crash %target-swift-frontend -typecheck %s
protocol a: b
  class b: a
    struct c<e: a {  d: c<some a>
