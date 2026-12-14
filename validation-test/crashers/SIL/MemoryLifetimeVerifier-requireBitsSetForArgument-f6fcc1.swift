// {"kind":"emit-sil","original":"7189f9d8","signature":"(anonymous namespace)::MemoryLifetimeVerifier::requireBitsSetForArgument(llvm::SmallBitVector const&, swift::Operand*)","signatureNext":"MemoryLifetimeVerifier::checkBlock"}
// RUN: not --crash %target-swift-frontend -emit-sil %s
var a = 0
protocol b {
  mutating func c()
}
class d {
}
@_effects(readnone)
func e<f>(_ g: f) -> f {
  g
}
func h<f>(_: Any, i: inout f, j: d) -> () -> Int {
  let k = 0
  return {
    withExtendedLifetime(k) {
      a
    }
  }
}
func l<f: b>(
  n: inout f,
  j: d,
  m: Any
) -> Int {
  var o = e(n)
  o.c()
  let p = h(m, i: &n, j: j)
  return p()
}
