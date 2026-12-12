// RUN: %target-run-simple-swift | %FileCheck %s
// RUN: %target-run-simple-swift(-O) | %FileCheck %s
// RUN: %target-run-simple-swift(-Xfrontend -enable-sil-opaque-values -Xfrontend -sil-verify-all) | %FileCheck %s
// RUN: %target-run-simple-swift(-O -Xfrontend -enable-sil-opaque-values -Xfrontend -sil-verify-all) | %FileCheck %s

// REQUIRES: executable_test

// Assigning an init accessor property after a delegating `self.init`. `self`
// is already initialized there, so the assignment calls the setter, not the
// init accessor. (Without a setter it's an error; see
// test/SILOptimizer/init_accessor_reinit_diagnostics.swift.)

struct Value {
  var _x: Int
  var x: Int {
    @storageRestrictions(initializes: _x)
    init { print("Value.x.init", newValue); _x = newValue }
    get { _x }
    set { print("Value.x.set", newValue); _x = newValue }
  }
  init(v: Int) { self.x = v }
  init() {
    self.init(v: 0)
    self.x = 1
  }
}

struct Generic<T> {
  var _x: T
  var x: T {
    @storageRestrictions(initializes: _x)
    init { print("Generic.x.init", newValue); _x = newValue }
    get { _x }
    set { print("Generic.x.set", newValue); _x = newValue }
  }
  init(v: T) { self.x = v }
  init(first: T, second: T) {
    self.init(v: first)
    self.x = second
  }
}

final class Object {
  var _x: Int
  var x: Int {
    @storageRestrictions(initializes: _x)
    init { print("Object.x.init", newValue); _x = newValue }
    get { _x }
    set { print("Object.x.set", newValue); _x = newValue }
  }
  init(v: Int) { self.x = v }
  convenience init() {
    self.init(v: 0)
    self.x = 1
  }
}

final class FinalGeneric<T> {
  var _x: T
  var x: T {
    @storageRestrictions(initializes: _x)
    init { print("FinalGeneric.x.init", newValue); _x = newValue }
    get { _x }
    set { print("FinalGeneric.x.set", newValue); _x = newValue }
  }
  init(v: T) { self.x = v }
  convenience init(first: T, second: T) {
    self.init(v: first)
    self.x = second
  }
}

class Base {
  var _x: Int
  var x: Int {
    @storageRestrictions(initializes: _x)
    init { print("Base.x.init", newValue); _x = newValue }
    get { _x }
    set { print("Base.x.set", newValue); _x = newValue }
  }
  init(v: Int) { self.x = v }
}

// An inherited property: `self` is upcast to the base class.
class Derived: Base {
  init() { super.init(v: 0) }
  convenience init(w: Int) {
    self.init()
    self.x = w
  }
}

// CHECK: Value.x.init 0
// CHECK-NEXT: Value.x.set 1
// CHECK-NEXT: Value: 1
print("Value:", Value().x)

// CHECK-NEXT: Generic.x.init first
// CHECK-NEXT: Generic.x.set second
// CHECK-NEXT: Generic: second
print("Generic:", Generic(first: "first", second: "second").x)

// CHECK-NEXT: Object.x.init 0
// CHECK-NEXT: Object.x.set 1
// CHECK-NEXT: Object: 1
print("Object:", Object().x)

// CHECK-NEXT: FinalGeneric.x.init first
// CHECK-NEXT: FinalGeneric.x.set second
// CHECK-NEXT: FinalGeneric: second
print("FinalGeneric:", FinalGeneric(first: "first", second: "second").x)

// CHECK-NEXT: Base.x.init 0
// CHECK-NEXT: Base.x.set 5
// CHECK-NEXT: Derived: 5
print("Derived:", Derived(w: 5).x)
