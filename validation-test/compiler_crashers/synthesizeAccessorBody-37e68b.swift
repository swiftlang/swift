// {"kind":"typecheck","original":"e0675ac8","signature":"synthesizeAccessorBody(swift::AbstractFunctionDecl*, void*)","signatureAssert":"Assertion failed: (getter->getStorage()->getParsedAccessor(AccessorKind::Read)), function synthesizeReadCoroutineGetterBody","signatureNext":"ParseAbstractFunctionBodyRequest::evaluate"}
// RUN: not --crash %target-swift-frontend -typecheck %s
@abi(var a) var a: Int {
  _read
}
