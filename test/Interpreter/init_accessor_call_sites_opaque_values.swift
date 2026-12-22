// Init accessor call sites lowered under SIL opaque values, isolated from
// SILGen of the accessor bodies.
//
// Accessors.swift declares the types and their init accessors. It is always
// compiled without opaque values. main.swift holds the initializers that
// assign through the init accessors (in extensions), so only the call sites
// (`assign_or_init`, then RawSILInstLowering) are compiled with opaque values.
//
// The first configuration is the baseline. The opaque values configurations
// cover zero, one, and several `initializes`, `accesses`, and a
// re-initialized property, which must be destroyed before the init accessor
// is called.

// RUN: %empty-directory(%t)
// RUN: split-file %s %t

// Baseline: everything without opaque values.
// RUN: %target-swift-frontend -c -module-name m -primary-file %t/Accessors.swift %t/main.swift -o %t/Accessors.o
// RUN: %target-swift-frontend -c -module-name m %t/Accessors.swift -primary-file %t/main.swift -o %t/main.o
// RUN: %target-build-swift %t/Accessors.o %t/main.o -o %t/baseline
// RUN: %target-codesign %t/baseline
// RUN: %target-run %t/baseline | %FileCheck %t/main.swift

// Baseline at -O.
// RUN: %target-swift-frontend -c -O -module-name m -primary-file %t/Accessors.swift %t/main.swift -o %t/Accessors-O.o
// RUN: %target-swift-frontend -c -O -module-name m %t/Accessors.swift -primary-file %t/main.swift -o %t/main-O.o
// RUN: %target-build-swift %t/Accessors-O.o %t/main-O.o -o %t/baseline-O
// RUN: %target-codesign %t/baseline-O
// RUN: %target-run %t/baseline-O | %FileCheck %t/main.swift

// Call sites with opaque values, -Onone.
// RUN: %target-swift-frontend -c -module-name m -enable-sil-opaque-values -sil-verify-all %t/Accessors.swift -primary-file %t/main.swift -o %t/main-ov.o
// RUN: %target-build-swift %t/Accessors.o %t/main-ov.o -o %t/ov
// RUN: %target-codesign %t/ov
// RUN: %target-run %t/ov | %FileCheck %t/main.swift

// Call sites with opaque values, -O.
// RUN: %target-swift-frontend -c -O -module-name m -enable-sil-opaque-values -sil-verify-all %t/Accessors.swift -primary-file %t/main.swift -o %t/main-ov-O.o
// RUN: %target-build-swift %t/Accessors-O.o %t/main-ov-O.o -o %t/ov-O
// RUN: %target-codesign %t/ov-O
// RUN: %target-run %t/ov-O | %FileCheck %t/main.swift

// REQUIRES: executable_test

//--- Accessors.swift

final class Tracked {
  let id: Int
  init(_ id: Int) { self.id = id }
  deinit { print("deinit Tracked(\(id))") }
}

// One `initializes`, no `accesses`.
struct One {
  var _x: Int
  var x: Int {
    @storageRestrictions(initializes: _x)
    init { print("One.x.init", newValue); _x = newValue }
    get { _x }
    set { print("One.x.set", newValue); _x = newValue }
  }
}

// One `initializes`, one `accesses`.
struct OneAccessing {
  var scale: Int
  var _x: Int
  var x: Int {
    @storageRestrictions(initializes: _x, accesses: scale)
    init { print("OneAccessing.x.init", newValue); _x = newValue * scale }
    get { _x / scale }
    set { print("OneAccessing.x.set", newValue); _x = newValue * scale }
  }
}

// Two `initializes`.
struct Two {
  var _a: Int
  var _b: String
  var both: (Int, String) {
    @storageRestrictions(initializes: _a, _b)
    init { print("Two.both.init", newValue); (_a, _b) = newValue }
    get { (_a, _b) }
    set { print("Two.both.set", newValue); (_a, _b) = newValue }
  }
}

// No `initializes`, no `accesses`.
struct Nothing {
  var x: Int
  var p: Int {
    init { print("Nothing.p.init", newValue) }
    get { x }
    set { print("Nothing.p.set", newValue) }
  }
}

// Generic, address-only `initializes`.
struct Generic<T> {
  var _value: T
  var value: T {
    @storageRestrictions(initializes: _value)
    init { print("Generic.value.init", newValue); _value = newValue }
    get { _value }
    set { print("Generic.value.set", newValue); _value = newValue }
  }
}

// Re-initialization: `_t` is assigned directly, then through the init
// accessor before `self` is complete. The old value must be destroyed before
// the init accessor runs.
struct Reinit {
  var _t: Tracked
  var other: Int
  var t: Tracked {
    @storageRestrictions(initializes: _t)
    init { print("Reinit.t.init", newValue.id); _t = newValue }
    get { _t }
    set { print("Reinit.t.set", newValue.id); _t = newValue }
  }
}

// A default value that is initialized through the init accessor.
struct Defaulted {
  var _d: Int
  var d: Int = 7 {
    @storageRestrictions(initializes: _d)
    init { print("Defaulted.d.init", newValue); _d = newValue }
    get { _d }
    set { print("Defaulted.d.set", newValue); _d = newValue }
  }
}

//--- main.swift

extension One {
  init(v: Int) {
    self.x = v
    self.x = v + 1
  }
}

extension OneAccessing {
  init(v: Int) {
    self.scale = 10
    self.x = v
    self.x = v + 1
  }
}

extension Two {
  init(a: Int, b: String) {
    self.both = (a, b)
    self.both = (a + 1, b + "!")
  }
}

extension Nothing {
  init(v: Int) {
    self.x = 0
    self.p = v
    self.p = v + 1
  }
}

extension Generic {
  init(v: T, w: T) {
    self.value = v
    self.value = w
  }
}

extension Reinit {
  init(v: Int) {
    self._t = Tracked(v)
    self.t = Tracked(v + 1)
    self.other = 0
  }
}

extension Defaulted {
  init(unused: ()) {}
}

let one = One(v: 1)
print("one", one.x)
// CHECK:      One.x.init 1
// CHECK-NEXT: One.x.set 2
// CHECK-NEXT: one 2

let oneAccessing = OneAccessing(v: 1)
print("oneAccessing", oneAccessing.x, oneAccessing._x)
// CHECK-NEXT: OneAccessing.x.init 1
// CHECK-NEXT: OneAccessing.x.set 2
// CHECK-NEXT: oneAccessing 2 20

let two = Two(a: 1, b: "b")
print("two", two.both)
// CHECK-NEXT: Two.both.init (1, "b")
// CHECK-NEXT: Two.both.set (2, "b!")
// CHECK-NEXT: two (2, "b!")

let nothing = Nothing(v: 1)
print("nothing", nothing.x)
// CHECK-NEXT: Nothing.p.init 1
// CHECK-NEXT: Nothing.p.set 2
// CHECK-NEXT: nothing 0

let generic = Generic(v: "v", w: "w")
print("generic", generic.value)
// CHECK-NEXT: Generic.value.init v
// CHECK-NEXT: Generic.value.set w
// CHECK-NEXT: generic w

do {
  let reinit = Reinit(v: 1)
  print("reinit", reinit.t.id)
}
// CHECK-NEXT: deinit Tracked(1)
// CHECK-NEXT: Reinit.t.init 2
// CHECK-NEXT: reinit 2
// CHECK-NEXT: deinit Tracked(2)

let defaulted = Defaulted(unused: ())
print("defaulted", defaulted.d)
// CHECK-NEXT: Defaulted.d.init 7
// CHECK-NEXT: defaulted 7
