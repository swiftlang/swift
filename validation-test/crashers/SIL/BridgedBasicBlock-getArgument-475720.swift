// {"extraArgs":["-O","-enable-library-evolution"],"kind":"emit-sil","original":"a93ee980","signature":"BridgedBasicBlock::getArgument(long) const","signatureAssert":"Assertion failed: (!Val.isNull() && \"can't index into an empty vector\"), function operator[]","signatureNext":"$s3SIL12TryApplyInstC18singleDirectResultAA5Value_pSgvgTm"}
// RUN: not --crash %target-swift-frontend -emit-sil -O -enable-library-evolution %s
@usableFromInline enum a: Error {
  case b
}
protocol c {
}
protocol d: c {
}
extension c {
  static func i(
    e: (Self) -> Void
  ) throws(a) {
  }
}
class f: d {
}
func h() throws {
  let j: c.Type = f.self
  try j.i(e: { g in
  })
}
