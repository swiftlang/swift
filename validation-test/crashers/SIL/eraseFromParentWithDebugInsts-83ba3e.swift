// {"extraArgs":["-O"],"kind":"emit-sil","original":"cb103562","signature":"swift::eraseFromParentWithDebugInsts(swift::SILInstruction*, swift::InstModCallbacks)","signatureAssert":"Assertion failed: (user->isDebugInstruction()), function eraseFromParentWithDebugInsts","signatureNext":"SwiftPassInvocation::eraseInstruction"}
// RUN: not --crash %target-swift-frontend -emit-sil -o /dev/null -O %s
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
) async throws -> Int {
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
@available(SwiftStdlib 5.9, *)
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
  static func main() async throws {
    let w = l(
      m: (
        .j(1),
        f<Int, a, String>.k
      ))
    let t = d(u: 2)
    let o = try await n(w, x: t)
    let s = p(
      z: (.j(o), .k),
      q: (.j(2), .j(true))
    )
  }
}
