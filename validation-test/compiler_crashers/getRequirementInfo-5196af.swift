// {"kind":"typecheck","signature":"getRequirementInfo(swift::constraints::ConstraintSystem&, swift::constraints::ConstraintLocator*)","signatureAssert":"Assertion failed: (openedGeneric), function getRequirementInfo","signatureNext":"ConstraintSystem::isFixedRequirement"}
// RUN: not --crash %target-swift-frontend -typecheck %s
protocol P {
  mutating func f()
}
struct S<T: ~Escapable>: ~Escapable {
  mutating func f() {
  }
}
extension S: Escapable, P where T == Int {
}
