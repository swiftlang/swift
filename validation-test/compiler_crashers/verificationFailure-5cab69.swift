// {"extraArgs":["-O"],"kind":"emit-sil","signature":"swift::verificationFailure(llvm::Twine const&, swift::SILInstruction const*, llvm::function_ref<void (swift::SILPrintContext&)>)","signatureNext":"SILVerifierBase::visitKeyPathInst"}
// RUN: not --crash %target-swift-frontend -emit-sil -O %s
enum a: Error {
}
public struct b {
  var c: Int
}
struct e<f> {
  var g: f
}
typealias h<each f> = (repeat each f)
struct i<j, d: Error> {
  var k: @Sendable (j) throws(d) -> j
  var v: j
  init(k: @escaping (j) throws(d) -> j, v: j) {
    self.k = k
    self.v = v
  }
}
@available(SwiftStdlib 6.0, *)
func l<j, d>(
  _: i<j, d>,
  m n: j,
  o: KeyPath<i<j, d>, @Sendable (j) throws(d) -> j>
) -> j {
  n
}
@available(SwiftStdlib 6.0, *)
func p<each j, d>(
  _ w: repeat each j,
  q: repeat i<each j, d>
) throws -> h<repeat each j> {
  (repeat l(each q, m: each w, o: \.k))
}
@available(SwiftStdlib 6.0, *)
public func r(x: b) throws -> b {
  let y = e(g: x)
  let t = i(
    k: { n throws(a) in
      b(c: n.c)
    },
    v: x
  )
  let s = i<Int, a>(
    k: {
      $0
    }, v: 0)
  let (u, _) = try p(y.g, 2, q: t, s)
  return u
}
