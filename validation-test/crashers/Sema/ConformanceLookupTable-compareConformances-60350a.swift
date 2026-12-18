// {"kind":"typecheck","signature":"swift::ConformanceLookupTable::compareConformances(swift::ConformanceLookupTable::ConformanceEntry*, swift::ConformanceLookupTable::ConformanceEntry*, bool&)","signatureAssert":"Assertion failed: (lhs->getDeclContext()->getParentModule() == rhs->getDeclContext()->getParentModule() && \"conformances should be in the same module\"), function compareConformances","signatureNext":"ConformanceLookupTable::resolveConformances"}
// RUN: not --crash %target-swift-frontend -typecheck %s
extension Hasher: Sendable {
}
