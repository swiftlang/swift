// RUN: %target-swift-frontend %s -emit-sil -O \
// RUN:   -disable-availability-checking \
// RUN:   -enable-experimental-feature Lifetimes \
// RUN:   | %FileCheck %s

// REQUIRES: swift_feature_Lifetimes
// REQUIRES: swift_stdlib_no_asserts, optimized_stdlib

// CHECK-LABEL: sil {{.*}}@{{.*}}span_udiv_index
// CHECK: cond_fail {{.*}}, "Division by zero"
// CHECK: builtin "udiv_Int64"
// CHECK-LABEL: } // end sil function
public func span_udiv_index(_ s: Span<Int>, _ x: UInt, _ d: UInt) -> Int {
  let v = s[0]
  let q = Int(bitPattern: x / d)
  return v &+ s[q]
}
