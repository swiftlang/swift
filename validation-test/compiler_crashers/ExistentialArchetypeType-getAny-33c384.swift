// {"kind":"typecheck","signature":"swift::ExistentialArchetypeType::getAny(swift::Type)","signatureAssert":"Assertion failed: (isa<To>(Val) && \"cast<Ty>() argument of incompatible type!\"), function cast","signatureNext":"ExprRewriter::coerceExistential"}
// RUN: not --crash %target-swift-frontend -typecheck %s
class C {
}
protocol Q where Self == C {
}
func g(_ r: Q) {
  let _: Any = r
}
