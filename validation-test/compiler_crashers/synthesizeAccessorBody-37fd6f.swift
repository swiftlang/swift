// {"kind":"typecheck","original":"e0675ac8","signature":"synthesizeAccessorBody(swift::AbstractFunctionDecl*, void*)","signatureAssert":"Assertion failed: (read->getStorage()->getReadImpl() != ReadImplKind::Read), function synthesizeReadCoroutineBody","signatureNext":"ParseAbstractFunctionBodyRequest::evaluate"}
// RUN: not --crash %target-swift-frontend -typecheck %s
@abi(var a) var a {
  _read
}
