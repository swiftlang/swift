// {"extraArgs":["-experimental-allow-module-with-compiler-errors"],"kind":"emit-module","original":"4b15da54","signature":"swift::TypeBase::replaceSelfParameterType(swift::Type)","signatureAssert":"Assertion failed: (isa<To>(Val) && \"cast<Ty>() argument of incompatible type!\"), function cast","signatureNext":"TypeBase::adjustSuperclassMemberDeclType"}
// RUN: not --crash %target-swift-frontend -emit-module -o /dev/null -experimental-allow-module-with-compiler-errors %s
class a {
  var b: String {
    get;
  }
  class c: a {
    var b: String {
      {
      }
    }
  }
}
