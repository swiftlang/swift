// {"extraArgs":["-O"],"kind":"emit-sil","signature":"swift::SwiftPassInvocation::finishedInstructionPassRun()","signatureAssert":"Assertion failed: (!needFixStackNesting && \"Stack nesting not fixed\"), function verifyEverythingIsCleared","signatureNext":"SILCombiner::visitKeyPathInst"}
// RUN: not --crash %target-swift-frontend -emit-sil -O %s
class a {
}
struct b<c: Hashable> {
  var d: [c: a]
}
public func e<f: Hashable>(i: f, g: Int) -> Int {
  let h = \b.d[i]
  let j = h
  return g
}
