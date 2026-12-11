// RUN: %empty-directory(%t)
// RUN: split-file %s %t
// RUN: %target-build-swift-dylib(%t/%target-library-name(Lib)) -enable-experimental-feature OnceFunctions -O -parse-as-library %t/Lib.swift -module-name Lib -emit-module -emit-module-path %t/Lib.swiftmodule
// RUN: %target-codesign %t/%target-library-name(Lib)
// RUN: %target-build-swift -enable-experimental-feature OnceFunctions -Onone %t/main.swift -I %t -L %t -lLib %target-rpath(%t) -o %t/onone.out
// RUN: %target-build-swift -enable-experimental-feature OnceFunctions -O -Xfrontend -sil-verify-all %t/main.swift -I %t -L %t -lLib %target-rpath(%t) -o %t/opt.out
// RUN: %target-codesign %t/onone.out %t/opt.out
// RUN: %target-run %t/onone.out %t/%target-library-name(Lib) | %FileCheck %t/main.swift
// RUN: %target-run %t/opt.out %t/%target-library-name(Lib) | %FileCheck %t/main.swift

// REQUIRES: executable_test
// REQUIRES: swift_feature_OnceFunctions

// The library is optimized, so the parameters of its transparent functions
// don't live in stack slots, and MandatoryInlining inlines the calls of the
// client's at-most-once autoclosures, including escaping ones.

//--- Lib.swift

public struct Resource: ~Copyable {
  public let tag: String
  public init(_ tag: String) { self.tag = tag }
  deinit { print("Resource(\(tag)) deinit") }
}

public final class Tracker {
  public let tag: String
  public init(_ tag: String) { self.tag = tag }
  deinit { print("Tracker(\(tag)) deinit") }
}

@inline(never)
public func consume(_ resource: consuming Resource) -> Bool {
  print("Resource(\(resource.tag)) consumed")
  return true
}

@inline(never)
public func check(_ tracker: Tracker) -> Bool {
  print("Tracker(\(tracker.tag)) checked")
  return true
}

@_transparent
public func and(_ lhs: Bool, _ rhs: @autoclosure @callable(once) () -> Bool) -> Bool {
  lhs ? rhs() : false
}

@_transparent
public func andEscaping(
  _ lhs: Bool, _ rhs: @escaping @autoclosure @callable(once) () -> Bool
) -> Bool {
  lhs ? rhs() : false
}

@_transparent
public func evaluateEscapingOnEitherPath(
  _ first: Bool, _ rhs: @escaping @autoclosure @callable(once) () -> Bool
) -> Bool {
  if first { return rhs() }
  return !rhs()
}

//--- main.swift

import Lib

// The inlined call consumes the resource, and the path that drops the closure
// destroys the resource instead.
@inline(never)
func testConsumed(_ flag: Bool, _ tag: String) -> Bool {
  let r = Resource(tag)
  return and(flag, consume(r))
}

// CHECK: Resource(consumed called) consumed
// CHECK-NEXT: Resource(consumed called) deinit
// CHECK-NEXT: true
print(testConsumed(true, "consumed called"))
// CHECK-NEXT: Resource(consumed dropped) deinit
// CHECK-NEXT: false
print(testConsumed(false, "consumed dropped"))

// An escaping closure's context owns its borrowed capture, which is destroyed
// after the inlined call.
@inline(never)
func testEscapingBorrowed(_ flag: Bool, _ tag: String) -> Bool {
  let t = Tracker(tag)
  return andEscaping(flag, check(t))
}

// CHECK-NEXT: Tracker(escaping borrowed called) checked
// CHECK-NEXT: Tracker(escaping borrowed called) deinit
// CHECK-NEXT: true
print(testEscapingBorrowed(true, "escaping borrowed called"))
// CHECK-NEXT: Tracker(escaping borrowed dropped) deinit
// CHECK-NEXT: false
print(testEscapingBorrowed(false, "escaping borrowed dropped"))

@inline(never)
func testEscapingConsumed(_ flag: Bool, _ tag: String) -> Bool {
  let r = Resource(tag)
  return andEscaping(flag, consume(r))
}

// CHECK-NEXT: Resource(escaping consumed called) consumed
// CHECK-NEXT: Resource(escaping consumed called) deinit
// CHECK-NEXT: true
print(testEscapingConsumed(true, "escaping consumed called"))
// CHECK-NEXT: Resource(escaping consumed dropped) deinit
// CHECK-NEXT: false
print(testEscapingConsumed(false, "escaping consumed dropped"))

// With a call on each of two paths, a copyable capture is copied for the first
// inlined call. A noncopyable capture can't be copied, so neither call is
// inlined.
@inline(never)
func testEscapingOnEitherPathBorrowed(_ first: Bool, _ tag: String) -> Bool {
  let t = Tracker(tag)
  return evaluateEscapingOnEitherPath(first, check(t))
}

// CHECK-NEXT: Tracker(either borrowed first) checked
// CHECK-NEXT: Tracker(either borrowed first) deinit
// CHECK-NEXT: true
print(testEscapingOnEitherPathBorrowed(true, "either borrowed first"))
// CHECK-NEXT: Tracker(either borrowed second) checked
// CHECK-NEXT: Tracker(either borrowed second) deinit
// CHECK-NEXT: false
print(testEscapingOnEitherPathBorrowed(false, "either borrowed second"))

@inline(never)
func testEscapingOnEitherPathConsumed(_ first: Bool, _ tag: String) -> Bool {
  let r = Resource(tag)
  return evaluateEscapingOnEitherPath(first, consume(r))
}

// CHECK-NEXT: Resource(either consumed first) consumed
// CHECK-NEXT: Resource(either consumed first) deinit
// CHECK-NEXT: true
print(testEscapingOnEitherPathConsumed(true, "either consumed first"))
// CHECK-NEXT: Resource(either consumed second) consumed
// CHECK-NEXT: Resource(either consumed second) deinit
// CHECK-NEXT: false
print(testEscapingOnEitherPathConsumed(false, "either consumed second"))

print("done")
// CHECK-NEXT: done
