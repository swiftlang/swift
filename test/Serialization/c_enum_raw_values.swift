// RUN: %empty-directory(%t)
// RUN: split-file %s %t

/// The tags of a C-compatible enum are its raw values, so a client of the
/// module that declares the enum needs the raw values to lower its cases.
// RUN: %target-swift-frontend -emit-module %t/Lib.swift -module-name Lib \
// RUN:   -o %t
// RUN: %target-swift-frontend -emit-ir -module-name main %t/main.swift -I %t \
// RUN:   | %FileCheck %s

//--- Lib.swift

@c public enum E: Int32 {
  case a = 5
  case b = 7
  case c // 8
  case d = -1
}

//--- main.swift

import Lib

// CHECK-LABEL: define hidden swiftcc i32 @"$s4main5makeB{{.*}}F"()
// CHECK: ret i32 7
func makeB() -> E { .b }

// CHECK-LABEL: define hidden swiftcc i32 @"$s4main5makeD{{.*}}F"()
// CHECK: ret i32 -1
func makeD() -> E { .d }

// CHECK-LABEL: define hidden swiftcc i32 @"$s4main3use{{.*}}F"(i32 %0)
func use(_ x: E) -> Int32 {
  // CHECK: switch i32 %0, label %{{.+}} [
  // CHECK-DAG: i32 5, label %[[CASE_A:.+]]
  // CHECK-DAG: i32 7, label %[[CASE_B:.+]]
  // CHECK-DAG: i32 8, label %[[CASE_C:.+]]
  // CHECK-DAG: i32 -1, label %[[CASE_D:.+]]
  // CHECK: ]
  switch x {
  case .a: return 10
  case .b: return 11
  case .c: return 12
  case .d: return 13
  }
}
