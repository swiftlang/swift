// {"extraArgs":["-O","-enable-testing"],"kind":"emit-sil","original":"9c30cf98","signature":"$s9Optimizer20PackExplodedFunction33_3A110FF8D008FE5FE43AFD6EE7AACA95LLV4from_AD3SIL0D0C_AA0D11PassContextVtcfCTf4nnd_n","signatureAssert":"Assertion failed: (We should have walked through all the indirect results, and no further.), function computeResults(for:)","signatureNext":"$s9Optimizer18packSpecializationAA12FunctionPassVvpfiy3SIL0D0C_AA0dE7ContextVtcfU_"}
// RUN: not --crash %target-swift-frontend -emit-sil -O -enable-testing %s
// REQUIRES: swift_swift_parser
struct a: Error {
  let b: Int
}
struct c {
  var d: Int
}
class e<f> {
  enum g<h, i> {
    case j(h)
  }
}
struct k<h> {
  let s: h
}
func l<each t, u, i>(
  _ v: repeat k<each t>,
  w: ((repeat each t)) throws(i) -> u
) throws {
  try w((repeat (each v).s))
}
func m<i, n>(
  x: (i) -> n
) {
}
func y<n>(
  _ x: () throws -> n
) throws -> n {
  try x()
}
func o() throws -> c {
  throw a(b: 2)
}
func p() throws -> Int {
  let q = try y(o)
  try l(k(s: 0)) {
    r -> e<Int>.g<c, a> in
    .j(c(d: r))
  }
  return q.d
}
