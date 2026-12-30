// {"extraArgs":["-O","-enable-sil-opaque-values"],"kind":"emit-irgen","original":"7dedebfb","signature":"swift::irgen::EnumPayload::zero(swift::irgen::IRGenModule&, swift::irgen::EnumPayloadSchema)","signatureAssert":"Assertion failed: (BitSize >= 0 && \"payload size must not be dynamic\"), function forEachType","signatureNext":"MultiPayloadEnumImplStrategy::emitValueInjection"}
// RUN: not --crash %target-swift-frontend -emit-irgen -o /dev/null -O -enable-sil-opaque-values %s
protocol a {
}
extension a {
  func c() -> Int {
    1
  }
}
struct f<h> {
  enum g<j>: a {
    typealias b = (h, j)
    case d(b)
    indirect case w(b, g)
    func e() -> (b, g?) {
      switch self {
      case .d(let i):
        return (i, nil)
      case .w(let i, let l):
        return (i, l)
      }
    }
  }
}
func k<p: a>(_ m: p) -> Int {
  m.c()
}
func n<t, o>(
  x: f<t>.g<o>
) -> (Int, Bool) {
  let u = k(x)
  let r = {
  }
  return (u, r != nil)
}
public func s<q>(v: q) {
  let y = f.g.d((v, 2))
  let z = f.g.w((v, 0), y)
  preconditionFailure()
}
