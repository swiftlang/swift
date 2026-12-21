// {"kind":"typecheck","original":"4df2c2e8","signature":"superclassConformsTo(swift::ClassDecl*, swift::KnownProtocolKind)","signatureAssert":"Assertion failed: (Ptr && \"Cannot dereference a null Type!\"), function operator->","signatureNext":"addImplicitCodingKeys"}
// RUN: not --crash %target-swift-frontend -typecheck %s
class a {
  class b: a<>, Codable {
  }
}
