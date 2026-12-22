// RUN: %empty-directory(%t)
// RUN: %target-build-swift -O -module-name main %s -o %t/a.out
// RUN: %target-codesign %t/a.out
// RUN: %target-run %t/a.out | %FileCheck %s --check-prefix=OUTPUT
// RUN: %target-swift-frontend -O -module-name main -emit-sil %s | %FileCheck %s --check-prefix=SIL

// REQUIRES: executable_test
// REQUIRES: optimized_stdlib
// REQUIRES: OS=macosx

// This test measures heap growth, which ASan invalidates by keeping freed memory in quarantine.
// UNSUPPORTED: asan
// UNSUPPORTED: executable_test_asan

// Objects to which a weak reference is formed must not be stack promoted.
//
// Forming a weak reference allocates a side table for the object. The object
// releases its side table when its memory is freed, which never happens for a
// stack object, so each call of these functions used to leak a side table.
// This test measures the heap to check that nothing leaks.

import Darwin

final class Tracked {
  var x: Int
  init(_ x: Int) { self.x = x }
}

@inline(never) func look(_ t: Tracked) -> Int { t.x }

// The weak reference is formed in the allocating function.
// SIL-LABEL: sil hidden [noinline] @$s4main9weakLocalyS2iF :
// SIL-NOT:     [stack]
// SIL:       } // end sil function '$s4main9weakLocalyS2iF'
@inline(never) func weakLocal(_ n: Int) -> Int {
  let t = Tracked(n)
  weak let w = t
  return (w?.x ?? -1) + look(t)
}

// The weak reference is formed in a callee.
@inline(never) func weakLook(_ t: Tracked) -> Int {
  weak let w = t
  return w?.x ?? -1
}
// SIL-LABEL: sil hidden [noinline] @$s4main12weakInCalleeyS2iF :
// SIL-NOT:     [stack]
// SIL:       } // end sil function '$s4main12weakInCalleeyS2iF'
@inline(never) func weakInCallee(_ n: Int) -> Int {
  let t = Tracked(n)
  return weakLook(t)
}

// The object is captured weakly by a non-escaping closure.
@inline(never) func callIt(_ f: () -> Int) -> Int { f() }
// SIL-LABEL: sil hidden [noinline] @$s4main11weakCaptureyS2iF :
// SIL-NOT:     [stack]
// SIL:       } // end sil function '$s4main11weakCaptureyS2iF'
@inline(never) func weakCapture(_ n: Int) -> Int {
  let t = Tracked(n)
  return callIt { [weak t] in t?.x ?? -1 }
}

func bytesInUse() -> Int {
  var stats = malloc_statistics_t()
  malloc_zone_statistics(nil, &stats)
  return Int(stats.size_in_use)
}

// Calls `f` many times and reports whether the heap grew by more than a few
// bytes per call. A leaked side table takes at least 32 bytes.
func check(_ name: String, _ f: (Int) -> Int) {
  let iterations = 10_000
  var sum = 0
  // Warm up, so that one-time allocations are not counted.
  for i in 0..<100 { sum &+= f(i) }
  let before = bytesInUse()
  for i in 0..<iterations { sum &+= f(i) }
  let growth = bytesInUse() - before
  print("\(name): sum=\(sum) leaked=\(growth > iterations * 8)")
}

// OUTPUT: weakLocal: sum=99999900 leaked=false
check("weakLocal", weakLocal)
// OUTPUT: weakInCallee: sum=49999950 leaked=false
check("weakInCallee", weakInCallee)
// OUTPUT: weakCapture: sum=49999950 leaked=false
check("weakCapture", weakCapture)
// RUN: %target-swift-frontend -enable-sil-opaque-values -O -module-name main -emit-sil %s > /dev/null
