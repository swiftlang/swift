// {"extraArgs":["-O"],"kind":"emit-sil","original":"61302df6","signature":"unrollLoop((anonymous namespace)::UnrollRegion&, swift::SILBasicBlock*, swift::SILBasicBlock*, swift::SILBasicBlock*, (anonymous namespace)::CountedLoopExit const&, swift::DeadEndBlocks*, swift::DominanceInfo*, swift::SILLoopInfo*)","signatureAssert":"Assertion failed: (canSink), function sinkAddressProjections","signatureNext":"LoopUnrolling::run"}
// RUN: not --crash %target-swift-frontend -emit-sil -o /dev/null -O %s
// REQUIRES: OS=macosx
import Synchronization
@available(SwiftStdlib 6.0, *)
public struct b: ~Copyable {
  let a: Atomic<Int>
}
@available(SwiftStdlib 6.0, *)
public enum c: ~Copyable {
  case s(b)
  case d
  func e() -> Int {
    switch self {
    case .s(let f):
      let g = f.a.load(ordering: .relaxed)
      return g
    case .d:
      return 0
    }
  }
}
struct h<k> {
  var a: k?
}
public struct j<k, l> {
}
func q<k>(_: k) -> AsyncStream<k> {
  AsyncStream { t in
  }
}
@available(SwiftStdlib 6.0, *)
public func m<k, n>(
  u: k,
  o: consuming c,
  v: j<k, n>
) async -> Int {
  for i in 0..<2 {
    for await r in q(u) {
      var p = h<k>()
      p.a = r
      fatalError()
    }
  }
  return o.e()
}
