// {"extraArgs":["-enable-sil-opaque-values","-sil-verify-all"],"kind":"emit-sil","original":"b2a7911d","signature":"swift::SILInstruction::verifyOperandOwnership(swift::SILAddressConventions*) const","signatureNext":"SILVerifier::visitSILBasicBlock"}
// RUN: not --crash %target-swift-frontend -emit-sil -o /dev/null -enable-sil-opaque-values -sil-verify-all %s
protocol a {
  associatedtype b
  associatedtype c
}
protocol d: a {
  func e(_: b) -> c
}
class
  f<h>
{
  init(_: h) {
  }
}
enum g<h> {
  case p(f<h>)
  var q: h {
    _read {
    }
  }
}
@available(SwiftStdlib 5.9, *)
struct i<each h> {
  var r: (repeat each h)
  init(_: repeat each h) {
  }
}
@available(SwiftStdlib 5.9, *)
func j<k: d>(
  l: k,
  s: k.b
) where k.c == String {
  let m = l.e(s)
  let n = i(m)
  let o: g =
    .p(f(n))
  o.q.r
}
