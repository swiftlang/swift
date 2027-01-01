// {"extraArgs":["-enable-experimental-feature","CoroutineAccessors","-enable-experimental-feature","Lifetimes"],"kind":"emit-sil","original":"68441e16","signature":"swift::StackNesting::fixNesting(swift::SILFunction*)","signatureNext":"BridgedPassContext::fixStackNesting"}
// RUN: not --crash %target-swift-frontend -emit-sil -o /dev/null -enable-experimental-feature CoroutineAccessors -enable-experimental-feature Lifetimes %s
// REQUIRES: OS=macosx
// REQUIRES: swift_feature_CoroutineAccessors
// REQUIRES: swift_feature_Lifetimes
import Synchronization
struct a: ~Escapable {
}
struct b<c>: ~Escapable {
  @_lifetime(copy d)
  init(d: a, e: c) {
  }
  var d: a {
    @_lifetime(borrow self)
    yielding borrow {
    }
  }
}
@available(SwiftStdlib 6.0, *)
func f<i>(
  g: Int,
  j: (borrowing Atomic<Int>, a) throws(i) -> Int
) throws {
  let k = Atomic(g)
  let d = a()
  let h = b(d: d, e: g)
  try j(k, h.d)
}
