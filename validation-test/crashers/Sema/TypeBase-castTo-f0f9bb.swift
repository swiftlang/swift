// {"kind":"typecheck","original":"ecc16ce8","signature":"swift::NominalType* swift::TypeBase::castTo<swift::NominalType>()","signatureAssert":"Assertion failed: (isa<To>(Val) && \"cast<Ty>() argument of incompatible type!\"), function cast","signatureNext":"ExprRewriter::visitKeyPathExpr"}
// RUN: not --crash %target-swift-frontend -typecheck %s
class a<b {
  typealias c = b
  func d<each e>(f: repeat each e) -> (repeat (each e c)) {
    (repeat (each f,
    \Double.description
