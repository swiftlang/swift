// RUN: %target-swift-emit-ir %s -module-name main -enable-experimental-feature Embedded -wmo -Onone | %FileCheck %s
// RUN: %target-swift-emit-ir %s -module-name main -enable-experimental-feature Embedded -wmo -O | %FileCheck %s

// REQUIRES: swift_feature_Embedded

// Stdlib associated conformances of specialized witness tables are emitted.

protocol B {
  associatedtype D: Equatable
}

struct C<D: Equatable>: B {}

protocol H {
  associatedtype D: Hashable
}

struct G<D: Hashable>: H {}

// CHECK-DAG: @"$eSiSQsWP" = linkonce_odr hidden constant
// CHECK-DAG: @"$eSbSQsWP" = linkonce_odr hidden constant
// CHECK-DAG: @"$eSbSHsWP" = linkonce_odr hidden constant
// CHECK-DAG: @"$eSaySiGSQsWP" = linkonce_odr hidden constant
// CHECK-NOT: = external {{.*}}global ptr

let b1: any B = C<Int>()
let b2: any B = C<Bool>()
let b3: any B = C<[Int]>()
let h1: any H = G<Bool>()
