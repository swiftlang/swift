// RUN: %target-swift-frontend -Xllvm -sil-full-demangle -profile-generate -profile-coverage-mapping -emit-sorted-sil -emit-sil -module-name coverage_ternary %s | %FileCheck %s
// RUN: %target-swift-frontend -profile-generate -profile-coverage-mapping -emit-ir %s

// coverage_ternary.bar.init() -> coverage_ternary.bar
// CHECK-LABEL: sil hidden @$s16coverage_ternary3barCACycfc
// CHECK-NOT: return
// CHECK: increment_profiler_counter

// CHECK-LABEL: sil hidden @$s16coverage_ternary8filtered
// CHECK: increment_profiler_counter 2,

// rdar://problem/23256795 - Avoid crash if an ternary_expr has no parent
// CHECK: sil_coverage_map {{.*}}// variable initialization expression of coverage_ternary.bar.m1 : Swift.String
class bar {
  var m1 = flag == 0   // CHECK: [[@LINE]]:12 -> [[@LINE+2]]:22 : 0
             ? "false" // CHECK: [[@LINE]]:16 -> [[@LINE]]:23 : 1
             : "true"; // CHECK: [[@LINE]]:16 -> [[@LINE]]:22 : (0 - 1)
}

// Note: We didn't instantiate bar, but we still expect to see instrumentation
// for its *structors, and coverage mapping information for it.

var flag: Int = 0

// CHECK-LABEL: sil_coverage_map {{.*}}// coverage_ternary.foo
func foo(_ x : Int32) -> Int32 { // CHECK: [[@LINE]]:32 -> [[@LINE+4]]:2 : 0
  return x == 3
             ? 9000 // CHECK: [[@LINE]]:16 -> [[@LINE]]:20 : 1
             : 1234 // CHECK: [[@LINE]]:16 -> [[@LINE]]:20 : (0 - 1)
}

foo(1)
foo(2)
foo(3)

// The where clause runs once per element, even when the loop body is skipped.
// CHECK-LABEL: sil_coverage_map {{.*}}// coverage_ternary.filtered
func filtered(_ values: [Bool]) -> Int {
  var count = 0
  // CHECK: [[@LINE+4]]:29 -> [[@LINE+4]]:49 : 2
  // CHECK-NEXT: [[@LINE+3]]:38 -> [[@LINE+3]]:39 : 3
  // CHECK-NEXT: [[@LINE+2]]:42 -> [[@LINE+2]]:43 : (2 - 3)
  // CHECK-NEXT: [[@LINE+1]]:50 -> [[@LINE+3]]:4 : 1
  for value in values where (value ? 1 : 0) == 0 {
    count += 1
  }
  return count
}
