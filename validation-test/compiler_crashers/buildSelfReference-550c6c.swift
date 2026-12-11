// {"kind":"typecheck","original":"167935d7","signature":"swift::buildSelfReference(swift::VarDecl*, swift::SelfAccessorKind, bool, swift::Type)","signatureAssert":"Assertion failed: (convertTy->isExactSuperclassOf(selfTy)), function buildSelfReference","signatureNext":"buildStorageReference"}
// RUN: not --crash %target-swift-frontend -typecheck %s
class a {
  var b: Int
  class c: a<> {
    class d: c {
      override var b: Int {
        willSet
      }
    }
  }
}
