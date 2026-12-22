// {"kind":"typecheck","signature":"swift::constraints::ConstraintSystem::isFixedRequirement(swift::constraints::ConstraintLocator*, swift::Type)","signatureAssert":"Assertion failed: (openedGeneric), function getRequirementInfo","signatureNext":"ConstraintSystem::repairFailures"}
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
