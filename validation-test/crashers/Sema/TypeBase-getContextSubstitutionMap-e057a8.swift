// {"kind":"typecheck","signature":"swift::TypeBase::getContextSubstitutionMap()","signatureAssert":"Assertion failed: (isa<To>(Val) && \"cast<Ty>() argument of incompatible type!\"), function cast","signatureNext":"ExprRewriter::buildMemberRef"}
// RUN: not --crash %target-swift-frontend -typecheck %s
class a<let b: Int> {
  func c {
  Self.b
  }
