// RUN: %target-run-simple-swift(-target %target-future-triple) | %FileCheck %s

// REQUIRES: executable_test
// REQUIRES: objc_interop
// UNSUPPORTED: use_os_stdlib
// UNSUPPORTED: back_deployment_runtime

// The `AnyObject` cases of noncopyable_is_relaxed_targets.swift, which depend on
// `__SwiftValue` boxing and so need Objective-C interop. The rest of those
// cases run on every platform.

protocol P: ~Copyable {}

struct OnlyP: P, ~Copyable { var t = 1 }
struct Copy: P { var t = 3 }
final class Ref: P { var t = 4 }

// MARK: - A. existential source, AnyObject target

func isAnyObject(_ x: consuming any P & ~Copyable) -> Bool { x is AnyObject }

// `AnyObject` takes a class directly and boxes other Copyable values.
// CHECK: A OnlyP is AnyObject: false
print("A OnlyP is AnyObject:", isAnyObject(OnlyP() as any P & ~Copyable))
// CHECK: A Copy  is AnyObject: true
print("A Copy  is AnyObject:", isAnyObject(Copy() as any P & ~Copyable))
// CHECK: A Ref   is AnyObject: true
print("A Ref   is AnyObject:", isAnyObject(Ref() as any P & ~Copyable))

// MARK: - B. concrete noncopyable source, AnyObject target

func concreteIsAnyObject(_ x: consuming OnlyP) -> Bool { x is AnyObject }

// CHECK: B OnlyP is AnyObject: false
print("B OnlyP is AnyObject:", concreteIsAnyObject(OnlyP()))

// MARK: - D. generic and ~Escapable existential sources, AnyObject target

// Sema used to report these as always failing.  But after SE-0572,
// Escapable values can be cast out of ~Escapable existential boxes.

protocol E: ~Escapable {}
struct Esc: E { var t = 5 }
final class EscRef: E {}

func genericIsAnyObject<T: ~Copyable>(_ x: borrowing T) -> Bool {
  x is AnyObject
}
func nonescapableIsAnyObject(_ x: borrowing any E & ~Escapable) -> Bool {
  x is AnyObject
}

// CHECK: D T=Ref   is AnyObject: true
print("D T=Ref   is AnyObject:", genericIsAnyObject(Ref()))
// CHECK: D T=Copy  is AnyObject: true
print("D T=Copy  is AnyObject:", genericIsAnyObject(Copy()))
// CHECK: D T=OnlyP is AnyObject: false
print("D T=OnlyP is AnyObject:", genericIsAnyObject(OnlyP()))
// CHECK: D Esc     is AnyObject: true
print("D Esc     is AnyObject:", nonescapableIsAnyObject(Esc()))
// CHECK: D EscRef  is AnyObject: true
print("D EscRef  is AnyObject:", nonescapableIsAnyObject(EscRef()))
