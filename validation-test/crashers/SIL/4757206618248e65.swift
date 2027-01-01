// {"extraArgs":["-O","-enable-library-evolution"],"kind":"emit-sil","original":"a93ee980","signature":"$s3SIL12TryApplyInstC18singleDirectResultAA5Value_pSgvgTm","signatureAssert":"Assertion failed: (!Val.isNull() && \"can't index into an empty vector\"), function operator[]","signatureNext":"$s9Optimizer30tryReplaceExistentialArchetype33_250C814354C9DA12A2D3C5BC9DA22E99LL2of_Sb3SIL12TryApplyInstC_AA15SimplifyContextVtF"}
// RUN: not --crash %target-swift-frontend -emit-sil -o /dev/null -O -enable-library-evolution %s
// REQUIRES: swift_swift_parser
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
