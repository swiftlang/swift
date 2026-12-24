// RUN: %target-swiftc_driver %s -Onone -g -sanitize=thread -o %t_tsan-binary
// RUN: %target-codesign %t_tsan-binary
// RUN: env %env-TSAN_OPTIONS=abort_on_error=0 %target-run %t_tsan-binary 2>&1 | %FileCheck %s --implicit-check-not='ThreadSanitizer'
// REQUIRES: executable_test
// REQUIRES: tsan_runtime
// UNSUPPORTED: OS=tvos
// UNSUPPORTED: threading_none

// rdar://101876380
// UNSUPPORTED: OS=ios

// FIXME: This should be covered by "tsan_runtime"; older versions of Apple OSs
// don't support TSan.
// UNSUPPORTED: remote_run

// Test that mutating or passing a zero-sized type inout through a generic
// parameter does not pass an undef/uninitialized address to
// __tsan_external_write and crash inside TSan.
// Loosely based on the SystemRandomNumberGenerator reproducers in:
//   https://github.com/swiftlang/swift/issues/66099
//   https://github.com/swiftlang/swift/issues/93589

protocol Mutatable: ~Copyable {
  mutating func mutate()
}

struct Empty: Mutatable { mutating func mutate() {} }
struct EmptyNC: ~Copyable, Mutatable { mutating func mutate() {} }
struct NonEmpty: Mutatable { var x = 0; mutating func mutate() { x &+= 1 } }
struct Wrapper<T> { var value: T }

@inline(never) func touch<T: ~Copyable>(_ x: inout T) {}
@inline(never) func mutateGeneric<T: Mutatable & ~Copyable>(_ x: inout T) { x.mutate() }
@inline(never) func forwardWrapper<T>(_ w: inout Wrapper<T>) { touch(&w) }
@inline(never) func randomValue<G: RandomNumberGenerator>(using g: inout G) -> UInt32 {
  UInt32.random(in: UInt32.min...UInt32.max, using: &g)
}

// Poison stack slots so an uninitialized address loaded for a zero-sized local
// faults in __tsan::MemoryAccess.
@inline(never) func poisonStack(_ v: UInt64) -> UInt64 {
  let buf = (v, v, v, v, v, v, v, v, v, v, v, v, v, v, v, v)
  return buf.0 &+ buf.15
}

@inline(never) func runRNG() { var g = SystemRandomNumberGenerator(); _ = randomValue(using: &g) }
@inline(never) func runWrapper() { var w = Wrapper(value: Empty()); forwardWrapper(&w) }
@inline(never) func runNC() { var nc = EmptyNC(); mutateGeneric(&nc) }
@inline(never) func runExistential() { var ex: any Mutatable = Empty(); ex.mutate() }
@inline(never) func runNonEmpty() { var ne = NonEmpty(); mutateGeneric(&ne); assert(ne.x == 1) }

let poison: UInt64 = 0xaaaa_aaaa_aa01_0000
_ = poisonStack(poison); runRNG()
_ = poisonStack(poison); runWrapper()
_ = poisonStack(poison); runNC()
_ = poisonStack(poison); runExistential()
_ = poisonStack(poison); runNonEmpty()

print("Done!")
// CHECK: Done!
