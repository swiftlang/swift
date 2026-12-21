// {"kind":"typecheck","signature":"swift::ExistentialArchetypeType::get(swift::CanType)","signatureAssert":"Assertion failed: (isa<To>(Val) && \"cast<Ty>() argument of incompatible type!\"), function cast","signatureNext":"ExistentialArchetypeType::getAny"}
// RUN: not --crash %target-swift-frontend -typecheck %s
class C {
}
protocol Q where Self == C {
}
func g(_ r: Q) {
  let _: Any = r
}
