// {"extraArgs":["-default-isolation","MainActor"],"kind":"typecheck","signature":"swift::inferConformanceIsolation(swift::NormalProtocolConformance*, bool)","signatureAssert":"Assertion failed: (isConcrete()), function getConcrete","signatureNext":"ConformanceIsolationRequest::evaluate"}
// RUN: not --crash %target-swift-frontend -typecheck -default-isolation MainActor %s
struct a: ~Copyable, CaseIterable {
}
func f<T: CaseIterable>(_: T.Type) {
}
func g() {
  f(a.self)
}
