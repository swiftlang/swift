// {"kind":"typecheck","signature":"swift::TypeBase::getSuperclassForDecl(swift::ClassDecl const*, bool)","signatureAssert":"Assertion failed: (nominalDecl && \"expected nominal type here\"), function getSuperclassForDecl","signatureNext":"TypeChecker::substMemberTypeWithBase"}
// RUN: not --crash %target-swift-frontend -typecheck %s
class a<b {
  struct c
  }
  protocol
    d
  {
    associatedtype b
    associatedtype e: a<b>
  }
  protocol f: d
    protocol g: f
      struct h<each i: g { func j { repeat(each i).e.c(
