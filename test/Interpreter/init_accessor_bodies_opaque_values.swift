// RUN: %target-run-simple-swift | %FileCheck %s
// RUN: %target-run-simple-swift(-O) | %FileCheck %s
// RUN: %target-run-simple-swift(-Xfrontend -enable-sil-opaque-values -Xfrontend -sil-verify-all) | %FileCheck %s
// RUN: %target-run-simple-swift(-O -Xfrontend -enable-sil-opaque-values -Xfrontend -sil-verify-all) | %FileCheck %s

// REQUIRES: executable_test

// Init accessor bodies under SIL opaque values, run end to end, with the
// shapes of body that SILGen must handle: one, several, or no `initializes`
// properties, `accesses`, loadable, address-only, generic and existential
// types, a single property of tuple type, early returns, closures that
// capture `newValue`, and classes.
//
// Every type declares its own initializer, so none of them gets an implicit
// memberwise initializer. Those call init accessors directly, and are
// covered by init_accessors_opaque_values.swift.

final class Tracked {
  static var live = 0
  let id: Int
  init(_ id: Int) { self.id = id; Tracked.live += 1 }
  deinit { Tracked.live -= 1 }
}

struct One {
  var _x: Int
  var x: Int {
    @storageRestrictions(initializes: _x)
    init { _x = newValue }
    get { _x }
  }
  init(_ x: Int) { self.x = x }
}

struct Scaled {
  var scale: Int
  var _x: Int
  var x: Int {
    @storageRestrictions(initializes: _x, accesses: scale)
    init { _x = newValue * scale }
    get { _x / scale }
  }
  init(_ x: Int) {
    self.scale = 3
    self.x = x
  }
}

struct Owned {
  var _t: Tracked
  var t: Tracked {
    @storageRestrictions(initializes: _t)
    init { _t = newValue }
    get { _t }
  }
  init(_ id: Int) { self.t = Tracked(id) }
}

struct Two {
  var _a: Int
  var _b: String
  var both: (Int, String) {
    @storageRestrictions(initializes: _a, _b)
    init { (_a, _b) = newValue }
    get { (_a, _b) }
  }
  init(_ a: Int, _ b: String) { self.both = (a, b) }
}

// One `initializes` property whose type is a tuple: returned as one value.
struct TupleOne {
  var _p: (Int, String)
  var p: (Int, String) {
    @storageRestrictions(initializes: _p)
    init { _p = newValue }
    get { _p }
  }
  init(_ p: (Int, String)) { self.p = p }
}

// No `initializes` properties: the accessor returns ().
struct AccessesOnly {
  var count: Int
  var bump: Int {
    @storageRestrictions(accesses: count)
    init { count += newValue }
    get { count }
    set { count = newValue }
  }
  init() {
    self.count = 10
    self.bump = 5
  }
}

struct Generic<T> {
  var _value: T
  var value: T {
    @storageRestrictions(initializes: _value)
    init { _value = newValue }
    get { _value }
  }
  init(_ value: T) { self.value = value }
}

struct Existential {
  var _d: any CustomStringConvertible
  var d: any CustomStringConvertible {
    @storageRestrictions(initializes: _d)
    init { _d = newValue }
    get { _d }
  }
  init(_ d: any CustomStringConvertible) { self.d = d }
}

struct Capturing<T> {
  var _value: T
  var value: T {
    @storageRestrictions(initializes: _value)
    init {
      let make = { newValue }
      _value = make()
    }
    get { _value }
  }
  init(_ value: T) { self.value = value }
}

struct EarlyReturn {
  var _s: String
  var s: String {
    @storageRestrictions(initializes: _s)
    init {
      if newValue.isEmpty {
        _s = "<empty>"
        return
      }
      _s = newValue
    }
    get { _s }
  }
  init(_ s: String) { self.s = s }
}

struct ReturnOnAllPaths {
  var _x: Int
  var x: Int {
    @storageRestrictions(initializes: _x)
    init {
      if newValue < 0 {
        _x = 0
        return
      } else {
        _x = newValue
        return
      }
    }
    get { _x }
  }
  init(_ x: Int) { self.x = x }
}

struct TrapsOnNegative {
  var _x: Int
  var x: Int {
    @storageRestrictions(initializes: _x)
    init {
      if newValue >= 0 {
        _x = newValue
        return
      }
      fatalError("negative")
    }
    get { _x }
  }
  init(_ x: Int) { self.x = x }
}

final class Box<T> {
  var count: Int
  var _items: [T]
  var items: [T] {
    @storageRestrictions(initializes: _items, accesses: count)
    init {
      count += newValue.count
      _items = newValue
    }
    get { _items }
  }
  init(_ items: [T]) {
    self.count = 100
    self.items = items
  }
}

func test() {
  // CHECK: One: 7
  print("One:", One(7).x)
  // CHECK-NEXT: Scaled: 4 12
  let scaled = Scaled(4)
  print("Scaled:", scaled.x, scaled._x)
  // CHECK-NEXT: Owned: 1 live: 1
  do {
    let owned = Owned(1)
    print("Owned:", owned.t.id, "live:", Tracked.live)
  }
  // CHECK-NEXT: after Owned, live: 0
  print("after Owned, live:", Tracked.live)
  // CHECK-NEXT: Two: (1, "two")
  print("Two:", Two(1, "two").both)
  // CHECK-NEXT: TupleOne: (2, "tuple")
  print("TupleOne:", TupleOne((2, "tuple")).p)
  // CHECK-NEXT: AccessesOnly: 15
  print("AccessesOnly:", AccessesOnly().count)
  // CHECK-NEXT: Generic: generic [1, 2] 3
  print("Generic:", Generic("generic").value, Generic([1, 2]).value,
        Generic(3).value)
  // CHECK-NEXT: Generic Tracked: 2 live: 1
  do {
    let g = Generic(Tracked(2))
    print("Generic Tracked:", g.value.id, "live:", Tracked.live)
  }
  // CHECK-NEXT: after Generic, live: 0
  print("after Generic, live:", Tracked.live)
  // CHECK-NEXT: Existential: 42
  print("Existential:", Existential(42).d)
  // CHECK-NEXT: Capturing: captured
  print("Capturing:", Capturing("captured").value)
  // CHECK-NEXT: EarlyReturn: <empty> full
  print("EarlyReturn:", EarlyReturn("").s, EarlyReturn("full").s)
  // CHECK-NEXT: ReturnOnAllPaths: 0 5
  print("ReturnOnAllPaths:", ReturnOnAllPaths(-1).x, ReturnOnAllPaths(5).x)
  // CHECK-NEXT: TrapsOnNegative: 6
  print("TrapsOnNegative:", TrapsOnNegative(6).x)
  // CHECK-NEXT: Box: [1, 2, 3] 103
  let box = Box([1, 2, 3])
  print("Box:", box.items, box.count)
}

test()
