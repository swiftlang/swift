// RUN: %empty-directory(%t)
// RUN: %target-build-swift -target %target-future-triple -enable-experimental-feature OnceFunctions -Onone %s -o %t/onone.out
// RUN: %target-build-swift -target %target-future-triple -enable-experimental-feature OnceFunctions -O %s -o %t/opt.out
// RUN: %target-codesign %t/onone.out %t/opt.out

// Each case except forwardOrDropForwarded drops a closure and terminates the
// program. Dropping goes through withoutActuallyDeiniting, which is the only
// way to drop an exactly-once closure. Cases that only call exactly-once
// closures are in once_attr.swift.
//
// RUN: %target-run %t/onone.out forwardOrDropForwarded | %FileCheck %s --check-prefix=CALL-forwardOrDrop
// RUN: %target-run %t/opt.out forwardOrDropForwarded | %FileCheck %s --check-prefix=CALL-forwardOrDrop
// RUN: not --crash env %env-SWIFT_BACKTRACE=enable=no %target-run %t/onone.out drop 2>&1 | %FileCheck %s --check-prefix=DROP
// RUN: not --crash env %env-SWIFT_BACKTRACE=enable=no %target-run %t/opt.out drop 2>&1 | %FileCheck %s --check-prefix=DROP
// RUN: not --crash env %env-SWIFT_BACKTRACE=enable=no %target-run %t/onone.out dropWithResource 2>&1 | %FileCheck %s --check-prefix=DROP
// RUN: not --crash env %env-SWIFT_BACKTRACE=enable=no %target-run %t/opt.out dropWithResource 2>&1 | %FileCheck %s --check-prefix=DROP
// RUN: not --crash env %env-SWIFT_BACKTRACE=enable=no %target-run %t/onone.out forwardOrDropDropped 2>&1 | %FileCheck %s --check-prefix=DROP
// RUN: not --crash env %env-SWIFT_BACKTRACE=enable=no %target-run %t/opt.out forwardOrDropDropped 2>&1 | %FileCheck %s --check-prefix=DROP
// RUN: not --crash env %env-SWIFT_BACKTRACE=enable=no %target-run %t/onone.out dropEscaping 2>&1 | %FileCheck %s --check-prefix=DROP
// RUN: not --crash env %env-SWIFT_BACKTRACE=enable=no %target-run %t/opt.out dropEscaping 2>&1 | %FileCheck %s --check-prefix=DROP
// RUN: not --crash env %env-SWIFT_BACKTRACE=enable=no %target-run %t/onone.out dropCaptureless 2>&1 | %FileCheck %s --check-prefix=DROP
// RUN: not --crash env %env-SWIFT_BACKTRACE=enable=no %target-run %t/opt.out dropCaptureless 2>&1 | %FileCheck %s --check-prefix=DROP
// RUN: not --crash env %env-SWIFT_BACKTRACE=enable=no %target-run %t/onone.out dropEscapingCaptureless 2>&1 | %FileCheck %s --check-prefix=DROP
// RUN: not --crash env %env-SWIFT_BACKTRACE=enable=no %target-run %t/opt.out dropEscapingCaptureless 2>&1 | %FileCheck %s --check-prefix=DROP
// RUN: not --crash env %env-SWIFT_BACKTRACE=enable=no %target-run %t/onone.out dropGlobal 2>&1 | %FileCheck %s --check-prefix=DROP
// RUN: not --crash env %env-SWIFT_BACKTRACE=enable=no %target-run %t/opt.out dropGlobal 2>&1 | %FileCheck %s --check-prefix=DROP
// RUN: not --crash env %env-SWIFT_BACKTRACE=enable=no %target-run %t/onone.out dropAfterCalls 2>&1 | %FileCheck %s --check-prefix=DROP
// RUN: not --crash env %env-SWIFT_BACKTRACE=enable=no %target-run %t/opt.out dropAfterCalls 2>&1 | %FileCheck %s --check-prefix=DROP
// RUN: not --crash env %env-SWIFT_BACKTRACE=enable=no %target-run %t/onone.out dropGeneric 2>&1 | %FileCheck %s --check-prefix=DROP
// RUN: not --crash env %env-SWIFT_BACKTRACE=enable=no %target-run %t/opt.out dropGeneric 2>&1 | %FileCheck %s --check-prefix=DROP
// RUN: not --crash env %env-SWIFT_BACKTRACE=enable=no %target-run %t/onone.out dropGenericEscaping 2>&1 | %FileCheck %s --check-prefix=DROP
// RUN: not --crash env %env-SWIFT_BACKTRACE=enable=no %target-run %t/opt.out dropGenericEscaping 2>&1 | %FileCheck %s --check-prefix=DROP
// RUN: not --crash env %env-SWIFT_BACKTRACE=enable=no %target-run %t/onone.out dropGenericInout 2>&1 | %FileCheck %s --check-prefix=DROP
// RUN: not --crash env %env-SWIFT_BACKTRACE=enable=no %target-run %t/opt.out dropGenericInout 2>&1 | %FileCheck %s --check-prefix=DROP
// RUN: not --crash env %env-SWIFT_BACKTRACE=enable=no %target-run %t/onone.out dropGenericConsumingAndInout 2>&1 | %FileCheck %s --check-prefix=DROP
// RUN: not --crash env %env-SWIFT_BACKTRACE=enable=no %target-run %t/opt.out dropGenericConsumingAndInout 2>&1 | %FileCheck %s --check-prefix=DROP
// RUN: not --crash env %env-SWIFT_BACKTRACE=enable=no %target-run %t/onone.out dropMixed 2>&1 | %FileCheck %s --check-prefix=DROP
// RUN: not --crash env %env-SWIFT_BACKTRACE=enable=no %target-run %t/opt.out dropMixed 2>&1 | %FileCheck %s --check-prefix=DROP

// REQUIRES: swift_feature_OnceFunctions
// REQUIRES: executable_test

// The message comes from a runtime entry point that older, OS-resident runtimes
// don't have.
// UNSUPPORTED: use_os_stdlib
// UNSUPPORTED: back_deployment_runtime

// The simulator's launcher reports a crash as an ordinary failure, so
// `not --crash` can't tell that the program crashed.
// UNSUPPORTED: DARWIN_SIMULATOR={{.*}}

// DROP: Fatal error: Exactly-once closure was destroyed without being called

final class Box {
  var count = 0
}

struct Resource: ~Copyable {
  let name: String
  deinit { print("Resource \(name) deinit") }
}

@inline(never)
func callEscaping(_ f: @escaping @once () -> Void) {
  f()
  print("called")
}

@inline(never)
func drop(_ f: consuming @once () -> Void) {
  withoutActuallyDeiniting(f) { _ in }
}

@inline(never)
func callAtMostOnce(_ f: @callable(once) () -> Void) {
  f()
  print("called")
}

// One path forwards the closure and the other drops it, so the drop must not
// be deleted after the forwarded call is specialized.
@inline(__always)
func forwardOrDrop(_ doForward: Bool, _ f: consuming @once () -> Void) {
  withoutActuallyDeiniting(f) { g in
    if doForward { callAtMostOnce(g) }
  }
}

@inline(never)
func dropEscaping(_ f: consuming @escaping @once () -> Void) {
  withoutActuallyDeiniting(f) { _ in }
}

@inline(never)
func hello() { print("hello") }

struct Generic<T>: ~Copyable {
  var value: T
  let name: String
  deinit { print("Generic \(name) deinit") }
  consuming func use() { print("Generic \(name) used") }
  mutating func mutate() { print("Generic \(name) mutated") }
}

// A generic noncopyable value is address-only, so a closure that consumes it
// captures it indirectly, and a closure that mutates it captures it inout.
@inline(never)
func dropGenericConsuming<T>(_ value: T, _ generic: consuming Generic<T>) {
  drop { generic.use() }
}

@inline(never)
func dropGenericConsumingEscaping<T>(_ value: T, _ generic: consuming Generic<T>) {
  dropEscaping { generic.use() }
}

@inline(never)
func dropGenericInout<T>(_ value: T) {
  var generic = Generic(value: value, name: "inout")
  drop { generic.mutate() }
  generic.use()
}

// A closure that consumes one generic noncopyable value and mutates another
// owns only the consumed value.
@inline(never)
func dropGenericConsumingAndInout<T>(_ value: T) {
  let consumed = Generic(value: value, name: "consumed")
  var mutated = Generic(value: value, name: "mutated")
  drop {
    consumed.use()
    mutated.mutate()
  }
  mutated.use()
}

// One capture is consumed by the closure and the other is only borrowed.
@inline(never)
func dropMixed(_ consumed: consuming Resource, _ borrowed: consuming Resource) {
  drop {
    _ = consume consumed
    print(borrowed.name)
  }
}

@inline(never)
func run(_ which: String, _ box: Box, _ resource: consuming Resource) {
  switch which {
  case "drop":
    drop { box.count += 1 }
  case "dropWithResource":
    drop { _ = consume resource }
  case "dropEscaping":
    dropEscaping { box.count += 1 }
  case "forwardOrDropForwarded", "forwardOrDropDropped":
    forwardOrDrop(which == "forwardOrDropForwarded") { box.count += 1 }
  case "dropCaptureless":
    drop { print("never") }
  case "dropEscapingCaptureless":
    dropEscaping { print("never") }
  case "dropGlobal":
    dropEscaping(hello)
  case "dropAfterCalls":
    // Closures that share a context must not change the outcome of a later
    // drop.
    for _ in 0..<10 { callEscaping { print("many") } }
    dropEscaping { print("never") }
  default:
    fatalError("unknown case")
  }
}

switch CommandLine.arguments[1] {
case "dropGeneric":
  dropGenericConsuming(1, Generic(value: 1, name: "g"))
case "dropGenericEscaping":
  dropGenericConsumingEscaping(1, Generic(value: 1, name: "g"))
case "dropGenericInout":
  dropGenericInout(1)
case "dropGenericConsumingAndInout":
  dropGenericConsumingAndInout(1)
case "dropMixed":
  dropMixed(Resource(name: "consumed"), Resource(name: "borrowed"))
default:
  run(CommandLine.arguments[1], Box(), Resource(name: "r"))
}

// CALL-forwardOrDrop: called
// CALL-forwardOrDrop-NEXT: Resource r deinit
