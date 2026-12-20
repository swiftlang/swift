// {"kind":"typecheck","original":"0d102a5f","signature":"swift::Mangle::ASTMangler::appendType(swift::Type, swift::GenericSignature, swift::ValueDecl const*)","signatureAssert":"Assertion failed: (subs.isIdentity()), function appendOpaqueTypeArchetype","signatureNext":"Mangle::ASTMangler::appendFunctionSignature"}
// RUN: not --crash %target-swift-frontend -typecheck %s
func a<each b, each c>(_: repeat (each b, each c)) -> some Sendable?
