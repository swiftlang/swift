// RUN: %target-run-simple-swift | %FileCheck %s
// RUN: %target-run-simple-swift(-O) | %FileCheck %s
// RUN: %target-run-simple-swift(-Xfrontend -enable-sil-opaque-values -Xfrontend -sil-verify-all) | %FileCheck %s
// RUN: %target-run-simple-swift(-O -Xfrontend -enable-sil-opaque-values -Xfrontend -sil-verify-all) | %FileCheck %s

// REQUIRES: executable_test

// Init accessors end to end under SIL opaque values: accessor bodies, call
// sites in user-written initializers, default values, and implicit memberwise
// initializers, all in one module.

protocol Named {
  var name: String { get }
}

final class Tracked: Named {
  let id: Int
  init(_ id: Int) { self.id = id }
  var name: String { "Tracked(\(id))" }
  deinit { print("deinit Tracked(\(id))") }
}

// One loadable `initializes`, plus a setter.
struct One {
  var _x: Int
  var x: Int {
    @storageRestrictions(initializes: _x)
    init { print("One.x.init", newValue); _x = newValue }
    get { _x }
    set { print("One.x.set", newValue); _x = newValue }
  }
  init(v: Int) {
    self.x = v
    self.x = v + 1
  }
}

// `initializes` plus `accesses`.
struct Scaled {
  var scale: Int
  var _x: Int
  var x: Int {
    @storageRestrictions(initializes: _x, accesses: scale)
    init { print("Scaled.x.init", newValue); _x = newValue * scale }
    get { _x / scale }
    set { print("Scaled.x.set", newValue); _x = newValue * scale }
  }
  init(v: Int) {
    self.scale = 10
    self.x = v
    self.x = v + 1
  }
}

// Two `initializes`, one of them nontrivial.
struct Two {
  var _a: Int
  var _b: Tracked
  var both: (Int, Tracked) {
    @storageRestrictions(initializes: _a, _b)
    init { print("Two.both.init", newValue.0, newValue.1.id); (_a, _b) = newValue }
    get { (_a, _b) }
    set { print("Two.both.set", newValue.0, newValue.1.id); (_a, _b) = newValue }
  }
  init(a: Int) {
    self.both = (a, Tracked(a))
    self.both = (a + 1, Tracked(a + 1))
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
  init(v: Int) {
    self.x = 0
    self.p = v
    self.p = v + 1
  }
}

// Read-only: `init` and `get`, no `set`.
struct ReadOnly {
  var _x: String
  var x: String {
    @storageRestrictions(initializes: _x)
    init { print("ReadOnly.x.init", newValue); _x = newValue }
    get { _x }
  }
  init(v: String) {
    self.x = v
  }
}

// Address-only: a generic parameter, captured by a closure in the body.
struct Generic<T> {
  var _value: T
  var value: T {
    @storageRestrictions(initializes: _value)
    init {
      let make = { newValue }
      print("Generic.value.init", newValue)
      _value = make()
    }
    get { _value }
    set { print("Generic.value.set", newValue); _value = newValue }
  }
  init(v: T, w: T) {
    self.value = v
    self.value = w
  }
}

// Address-only: an existential.
struct Existential {
  var _named: any Named
  var named: any Named {
    @storageRestrictions(initializes: _named)
    init { print("Existential.named.init", newValue.name); _named = newValue }
    get { _named }
  }
  init(named: any Named) {
    self.named = named
  }
}

// Re-initialization through the init accessor before `self` is complete:
// the old value is destroyed before the init accessor runs.
struct Reinit {
  var _t: Tracked
  var other: Int
  var t: Tracked {
    @storageRestrictions(initializes: _t)
    init { print("Reinit.t.init", newValue.id); _t = newValue }
    get { _t }
    set { print("Reinit.t.set", newValue.id); _t = newValue }
  }
  init(v: Int) {
    self._t = Tracked(v)
    self.t = Tracked(v + 1)
    self.other = 0
  }
}

// A class, with `accesses`; its metatype parameter is thick.
final class Container<T> {
  var count: Int
  var _items: [T]
  var items: [T] {
    @storageRestrictions(initializes: _items, accesses: count)
    init { print("Container.items.init", newValue.count); count += newValue.count; _items = newValue }
    get { _items }
    set { print("Container.items.set", newValue.count); _items = newValue }
  }
  init(items: [T]) {
    self.count = 0
    self.items = items
    self.items = items + items
  }
}

// A default value, initialized through the init accessor.
struct Defaulted {
  var _d: Int
  var d: Int = 7 {
    @storageRestrictions(initializes: _d)
    init { print("Defaulted.d.init", newValue); _d = newValue }
    get { _d }
  }
  init() {}
}

// Implicit memberwise initializer.
struct Memberwise<T> {
  var scale: Int
  var _x: Int
  var x: Int {
    @storageRestrictions(initializes: _x, accesses: scale)
    init { print("Memberwise.x.init", newValue); _x = newValue * scale }
    get { _x / scale }
  }
  var _value: T
  var value: T {
    @storageRestrictions(initializes: _value)
    init { print("Memberwise.value.init", newValue); _value = newValue }
    get { _value }
  }
}

// Noncopyable `initializes`.
struct Resource: ~Copyable {
  var id: Int
  deinit { print("deinit Resource(\(id))") }
}

struct Holder: ~Copyable {
  var _r: Resource
  var r: Resource {
    @storageRestrictions(initializes: _r)
    init { print("Holder.r.init", newValue.id); _r = newValue }
    _read { yield _r }
  }
  init(id: Int) {
    self.r = Resource(id: id)
  }
}

// A property wrapper, which already works under opaque values.
@propertyWrapper
struct Logged<Value> {
  var wrappedValue: Value {
    didSet { print("Logged.set", wrappedValue) }
  }
  init(wrappedValue: Value) {
    print("Logged.init", wrappedValue)
    self.wrappedValue = wrappedValue
  }
}

struct Wrapped {
  @Logged var w: Int
  init(v: Int) {
    self.w = v
    self.w = v + 1
  }
}

func test() {
  print("one", One(v: 1).x)
  // CHECK:      One.x.init 1
  // CHECK-NEXT: One.x.set 2
  // CHECK-NEXT: one 2

  print("scaled", Scaled(v: 1).x)
  // CHECK-NEXT: Scaled.x.init 1
  // CHECK-NEXT: Scaled.x.set 2
  // CHECK-NEXT: scaled 2

  do {
    let two = Two(a: 1)
    print("two", two.both.0, two.both.1.id)
  }
  // CHECK-NEXT: Two.both.init 1 1
  // CHECK-NEXT: Two.both.set 2 2
  // CHECK-NEXT: deinit Tracked(1)
  // CHECK-NEXT: two 2 2
  // CHECK-NEXT: deinit Tracked(2)

  print("nothing", Nothing(v: 1).x)
  // CHECK-NEXT: Nothing.p.init 1
  // CHECK-NEXT: Nothing.p.set 2
  // CHECK-NEXT: nothing 0

  print("readOnly", ReadOnly(v: "r").x)
  // CHECK-NEXT: ReadOnly.x.init r
  // CHECK-NEXT: readOnly r

  print("generic", Generic(v: "v", w: "w").value)
  // CHECK-NEXT: Generic.value.init v
  // CHECK-NEXT: Generic.value.set w
  // CHECK-NEXT: generic w

  do {
    let existential = Existential(named: Tracked(3))
    print("existential", existential.named.name)
  }
  // CHECK-NEXT: Existential.named.init Tracked(3)
  // CHECK-NEXT: existential Tracked(3)
  // CHECK-NEXT: deinit Tracked(3)

  do {
    let reinit = Reinit(v: 4)
    print("reinit", reinit.t.id)
  }
  // CHECK-NEXT: deinit Tracked(4)
  // CHECK-NEXT: Reinit.t.init 5
  // CHECK-NEXT: reinit 5
  // CHECK-NEXT: deinit Tracked(5)

  let container = Container(items: ["a", "b"])
  print("container", container.count, container.items)
  // CHECK-NEXT: Container.items.init 2
  // CHECK-NEXT: Container.items.set 4
  // CHECK-NEXT: container 2 ["a", "b", "a", "b"]

  print("defaulted", Defaulted().d)
  // CHECK-NEXT: Defaulted.d.init 7
  // CHECK-NEXT: defaulted 7

  let memberwise = Memberwise(scale: 10, x: 1, value: "m")
  print("memberwise", memberwise.x, memberwise._x, memberwise.value)
  // CHECK-NEXT: Memberwise.x.init 1
  // CHECK-NEXT: Memberwise.value.init m
  // CHECK-NEXT: memberwise 1 10 m

  do {
    let holder = Holder(id: 6)
    print("holder", holder.r.id)
  }
  // CHECK-NEXT: Holder.r.init 6
  // CHECK-NEXT: holder 6
  // CHECK-NEXT: deinit Resource(6)

  print("wrapped", Wrapped(v: 1).w)
  // CHECK-NEXT: Logged.init 1
  // CHECK-NEXT: Logged.set 2
  // CHECK-NEXT: wrapped 2
}

test()
