// {"kind":"typecheck","original":"e2b551a8","signature":"swift::TypeBase::getSuperclassForDecl(swift::ClassDecl const*, bool)","signatureAssert":"Assertion failed: (baseClass->isSuperclassOf(currentClass) && \"no inheritance relationship between given classes\"), function getSuperclassForDecl","signatureNext":"TypeChecker::substMemberTypeWithBase"}
// RUN: not --crash %target-swift-frontend -typecheck %s
protocol a
  class b
    class c {
      typealias d =
      extension a
      where
        Self: c,
        Self: b
      {        func e->d
