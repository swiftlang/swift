// {"extraArgs":["-O"],"kind":"emit-sil","original":"b930bd8f","signature":"swift::SILCombiner::eraseApply(swift::FullApplySite, llvm::SmallVector<swift::SILInstruction*, 4u> const&)","signatureAssert":"Assertion failed: (FuncType->getParameters().size() == FAS.getNumArguments() && \"mismatching number of arguments\"), function eraseApply","signatureNext":"SILCombiner::legacyVisitApplyInst"}
// RUN: not --crash %target-swift-frontend -emit-sil -o /dev/null -O %s
protocol d {
  associatedtype e
  associatedtype f: Error
  func g(_: e) async throws(f) -> e
}
struct h<i> {
  var j: i
  init(_ k: i) {
    j = k
  }
  var k: i {
    _read {
      yield j
    }
  }
}
actor l<c>: d {
  var m: Int
  init(u: Int) {
    m = 0
  }
  func g(_ v: h<Int>) -> h<Int> {
    var w = v
    return w
  }
  func n() -> Int {
    let a = h(0)
    let b = a.k
    return b
  }
}
struct o<p> {
  @_effects(readonly) func x<q>(
    _: inout h<Int>,
    r: q.Type
  ) throws(q) {
  }
}
func s<t: d>(
  _: t,
  y: t.e
) -> t.e {
  y
}
public func z<p>(
  aa: p,
  u: Int
) -> Int {
  let ab = l<p>(u: u)
  var ac = h(u)
  o<p>()
    .x(&ac, r: Never.self)
  let ad = s(ab, y: ac)
  return ad.k
}
