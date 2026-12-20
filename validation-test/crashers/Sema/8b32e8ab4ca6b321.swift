// {"kind":"typecheck","signature":"swift::AnyFunctionType* swift::TypeBase::castTo<swift::AnyFunctionType>()","signatureAssert":"Assertion failed: (isa<To>(Val) && \"cast<Ty>() argument of incompatible type!\"), function cast","signatureNext":"MissingOptionalUnwrapFailure::diagnoseAsError"}
// RUN: not --crash %target-swift-frontend -typecheck %s
subscript(a: Int?) -> <#type#> { get {
  var b = a
  Float(b)
};}
