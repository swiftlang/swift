// RUN: %target-run-simple-swift | %FileCheck %s
// RUN: %target-run-simple-swift(-O) | %FileCheck %s
// RUN: %target-run-simple-swift(-Xfrontend -enable-sil-opaque-values -Xfrontend -sil-verify-all) | %FileCheck %s
// RUN: %target-run-simple-swift(-O -Xfrontend -enable-sil-opaque-values -Xfrontend -sil-verify-all) | %FileCheck %s

// REQUIRES: executable_test

// Implicit memberwise initializers that call init accessors, run end to end
// with and without SIL opaque values. These initializers call each init
// accessor directly (`emitApplyOfInitAccessor`) rather than through
// `assign_or_init`; under opaque values the accessor returns the values of its
// `initializes` properties, and the initializer stores them into `self`.
//
// None of these types declares an initializer, so each gets a memberwise one.

final class Tracked: CustomStringConvertible {
  static var live = 0
  let id: Int
  init(_ id: Int) { self.id = id; Tracked.live += 1 }
  deinit { Tracked.live -= 1 }
  var description: String { "Tracked(\(id))" }
}

struct One {
  var _x: Int
  var x: Int {
    @storageRestrictions(initializes: _x)
    init { _x = newValue }
    get { _x }
  }
}

// `scale` is initialized first, then passed to the init accessor `@inout`.
struct WithAccesses {
  var scale: Int
  var _x: Int
  var x: Int {
    @storageRestrictions(initializes: _x, accesses: scale)
    init { _x = newValue * scale }
    get { _x / scale }
  }
}

struct Two {
  var _a: Int
  var _b: Tracked
  var both: (Int, Tracked) {
    @storageRestrictions(initializes: _a, _b)
    init { (_a, _b) = newValue }
    get { (_a, _b) }
  }
}

// One `initializes` property whose type is a tuple: stored as one value.
struct TupleOne {
  var _p: (Int, String)
  var p: (Int, String) {
    @storageRestrictions(initializes: _p)
    init { _p = newValue }
    get { _p }
  }
}

// No `initializes` properties: the init accessor returns ().
struct AccessesOnly {
  var count: Int
  var bump: Int {
    @storageRestrictions(accesses: count)
    init { count += newValue }
    get { count }
    set { count = newValue }
  }
}

struct Generic<T> {
  var _value: T
  var value: T {
    @storageRestrictions(initializes: _value)
    init { _value = newValue }
    get { _value }
  }
}

struct Existential {
  var _d: any CustomStringConvertible
  var d: any CustomStringConvertible {
    @storageRestrictions(initializes: _d)
    init { _d = newValue }
    get { _d }
  }
}

// An init accessor property that isn't a parameter: an initialized `private`
// property is excluded from the memberwise initializer (SE-0502), which passes
// the initial value to the init accessor itself.
struct Excluded {
  var y: Int
  private var _x: Int
  private var x: Int = 5 {
    @storageRestrictions(initializes: _x)
    init { _x = newValue }
    get { _x }
  }
  var excludedX: Int { x }
}

// Two init accessor properties, one of which reads storage the other one
// initializes: the memberwise initializer must call them in dependency order.
struct Ordered {
  var _base: Int
  var _derived: Int
  var base: Int {
    @storageRestrictions(initializes: _base)
    init { _base = newValue }
    get { _base }
  }
  var derived: Int {
    @storageRestrictions(initializes: _derived, accesses: _base)
    init { _derived = _base + newValue }
    get { _derived }
  }
}

func test() {
  // CHECK: One: 1
  print("One:", One(x: 1).x)
  // CHECK-NEXT: WithAccesses: 3 6
  let withAccesses = WithAccesses(scale: 2, x: 3)
  print("WithAccesses:", withAccesses.x, withAccesses._x)
  // CHECK-NEXT: Two: 4 Tracked(1) live: 1
  do {
    let two = Two(both: (4, Tracked(1)))
    print("Two:", two.both.0, two.both.1, "live:", Tracked.live)
  }
  // CHECK-NEXT: after Two, live: 0
  print("after Two, live:", Tracked.live)
  // CHECK-NEXT: TupleOne: (2, "tuple")
  print("TupleOne:", TupleOne(p: (2, "tuple")).p)
  // CHECK-NEXT: AccessesOnly: 15
  print("AccessesOnly:", AccessesOnly(count: 10, bump: 5).count)
  // CHECK-NEXT: Generic: generic [1, 2] Tracked(2) live: 1
  do {
    let tracked = Generic(value: Tracked(2))
    print("Generic:", Generic(value: "generic").value,
          Generic(value: [1, 2]).value, tracked.value, "live:", Tracked.live)
  }
  // CHECK-NEXT: after Generic, live: 0
  print("after Generic, live:", Tracked.live)
  // CHECK-NEXT: Existential: 42
  print("Existential:", Existential(d: 42).d)
  // CHECK-NEXT: Excluded: 6 5
  let excluded = Excluded(y: 6)
  print("Excluded:", excluded.y, excluded.excludedX)
  // CHECK-NEXT: Ordered: 10 13
  let ordered = Ordered(base: 10, derived: 3)
  print("Ordered:", ordered.base, ordered.derived)
}

test()
