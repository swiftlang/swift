// RUN: %target-run-simple-swift(-Xfrontend -enable-sil-opaque-values -Xfrontend -sil-verify-all) | %FileCheck %s
// RUN: %target-run-simple-swift(-O -Xfrontend -enable-sil-opaque-values) | %FileCheck %s
// RUN: %target-run-simple-swift | %FileCheck %s

// REQUIRES: executable_test

// A forced cast of a generic closure to another function type must still work
// at runtime with opaque values: the cast succeeds, the closure runs, and what
// it captures is released exactly once. Count live objects instead of printing
// from deinit, so the check does not depend on when the optimizer shortens
// lifetimes.

var live = 0
var calls = 0

final class Token {
  init() { live += 1 }
  deinit { live -= 1 }
}

@inline(never)
func castToVoid<V, N>(_ callback: @escaping @Sendable (V) -> N, _ value: V) -> Bool {
  if N.self == Void.self {
    let cb = callback as! @Sendable (V) -> Void
    cb(value)
    return true
  }
  return false
}

func run() {
  let token = Token()
  _ = castToVoid({ (x: Int) -> Void in calls += x + (token === token ? 1 : 0) }, 41)
  // `N` is not `Void`, so there is no cast.
  _ = castToVoid({ (x: Int) -> Int in x }, 7)
  let token2 = Token()
  _ = castToVoid({ (s: String) -> Void in _ = token2; calls += s.count }, "abc")
}

run()

// 41 + 1, then 3.
// CHECK: calls 45 live 0
print("calls", calls, "live", live)
