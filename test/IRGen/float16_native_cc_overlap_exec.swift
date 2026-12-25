// RUN: %target-run-simple-swift(-Onone) | %FileCheck %s
// RUN: %target-run-simple-swift(-O) | %FileCheck %s

// REQUIRES: executable_test
// REQUIRES: CPU=arm64 || CPU=arm64e || CPU=aarch64

// rdar://186339599
//
// Values of structs whose native calling convention components overlap a
// 'half' must survive being passed to and returned from a function.

struct P { var a: UInt64; var b: Float16; var c: UInt16; var d: UInt8 }
struct S { var a: Int32; var b: Int16; var c: Float16 }
struct T {
  var a: UInt32; var b: UInt8; var c: Float16; var d: Float16; var e: UInt8
  var f: UInt16
}

@inline(never) func passP(_ x: P) -> P { x }
@inline(never) func passS(_ x: S) -> S { x }
@inline(never) func passT(_ x: T) -> T { x }

// CHECK: P(a: 1, b: 2.5, c: 4660, d: 86)
print(passP(P(a: 1, b: 2.5, c: 0x1234, d: 0x56)))
// CHECK: S(a: 286331153, b: 8738, c: 1.5)
print(passS(S(a: 0x11111111, b: 0x2222, c: 1.5)))
// CHECK: T(a: 286331153, b: 34, c: 1.5, d: 2.5, e: 51, f: 17476)
print(passT(T(a: 0x11111111, b: 0x22, c: 1.5, d: 2.5, e: 0x33, f: 0x4444)))
