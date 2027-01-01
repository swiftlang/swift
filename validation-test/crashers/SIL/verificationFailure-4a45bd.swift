// {"extraArgs":["-O","-sil-verify-all"],"kind":"emit-sil","original":"1ce1dde2","signature":"swift::verificationFailure(llvm::Twine const&, swift::SILArgument const*, llvm::function_ref<void (swift::SILPrintContext&)>)","signatureNext":"SILVerifier::checkLegalType"}
// RUN: not --crash %target-swift-frontend -emit-sil -o /dev/null -O -sil-verify-all %s
struct a: Error {
  let b: Int
}
protocol c {
}
class d: c {
  let u: Int
  init(u: Int) {
    self.u = u
  }
}
enum f<g, h, i> {
  case j(i)
  case v(h)
  case k
}
@available(SwiftStdlib 5.9, *)
struct l<each i> {
  var m: (repeat f<Int, a, each i>)
}
@available(SwiftStdlib 5.9, *)
func n<each i>(
  _ w: l<repeat each i>,
  x: c
) throws -> Int {
  var o = 0
  for y in repeat each w.m {
    switch y {
    case .j:
      0
    case .v(let e):
      throw e
    case .k:
      break
    }
  }
  return o
}
func p<each i>(
  z: (repeat f<String, a, each i>),
  q: (repeat f<String, a, each i>)
) -> () -> Bool {
  {
    true
  }
}
@available(SwiftStdlib 5.9, *)
@main
struct r {
  static func main() throws {
    let w = l(
      m: (
        .j(1),
        f<Int, a, String>.k
      ))
    let t = d(u: 2)
    let o = try n(w, x: t)
    let s = p(
      z: (.j(o), .k),
      q: (.j(2), .j(true))
    )
  }
}
