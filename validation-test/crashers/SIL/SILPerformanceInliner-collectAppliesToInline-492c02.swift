// {"extraArgs":["-O"],"kind":"emit-sil","signature":"(anonymous namespace)::SILPerformanceInliner::collectAppliesToInline(swift::SILFunction*, llvm::SmallVectorImpl<swift::FullApplySite>&)","signatureAssert":"Assertion failed: (Index < Length && \"Invalid index!\"), function operator[]","signatureNext":"SILPerformanceInlinerPass::run"}
// RUN: not --crash %target-swift-frontend -emit-sil -O %s
struct a {
  var b: [Int]
  func k() -> Int {
    b.count
  }
}
func d(_ j: a) -> Int {
  j.k()
}
@_semantics("array.uninitialized")
func e()
func f(i: a) -> Int {
  let c = d(i)
  return c
}
public func g() -> Int {
  e()
  let h = 1
  return h
}
