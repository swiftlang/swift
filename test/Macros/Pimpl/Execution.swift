// RUN: %target-run-simple-swift(-plugin-path %swift-plugin-dir)
// RUN: %target-run-simple-swift(-plugin-path %swift-plugin-dir -O)
// RUN: %target-run-simple-swift(-plugin-path %swift-plugin-dir -O -wmo)

// REQUIRES: executable_test
// REQUIRES: swift_swift_parser

import StdlibUnittest

/// Counts live instances, to tell when the storage is freed.
final class Tracked {
  static var live = 0
  let id: Int
  init(_ id: Int = 0) { self.id = id; Tracked.live += 1 }
  deinit { Tracked.live -= 1 }
}

/// A value type with copy support, like a C++ class with a copy constructor.
struct Point {
  var storage: UnsafeMutableRawPointer?

  /// A point whose storage has not been created yet.
  init() {}
}

@Pimpl("storage", valueType: true)
extension Point {
  var x: Double = 0
  var y: Double = 0
  var label: String?
  var tags: [String] = []

  // Other members can share the extension.
  init(x: Double, y: Double) {
    self.init()
    initPimpl(x: x, y: y)
  }

  var isOrigin: Bool { x == 0 && y == 0 }
}

/// Escaped identifiers.
final class Keywords {
  var storage: UnsafeMutableRawPointer?
}

@Pimpl("storage")
extension Keywords {
  var `default`: Int = 0
  var `class`: String = ""
}

/// Properties named after the generated code's locals and parameters.
final class Collider {
  var pImpl: UnsafeMutableRawPointer?
}

@Pimpl
extension Collider {
  var storage: String = ""
  var pointer: Int = 0
  var object: Int = 0
  var source: Int = 0
}

/// A generic owner, whose storage holds its generic parameter.
final class GenericBox<Value> {
  var pImpl: UnsafeMutableRawPointer?
}

@Pimpl
extension GenericBox {
  var value: Value
  var version: Int = 0
}

struct Counter: ~Copyable {
  var value = 0
  mutating func increment() { value += 1 }
}

struct Box: ~Copyable {
  var values: [Int] = Array(0..<100)
  borrowing func visit(_ body: () -> Void) -> Int {
    body()
    return values.reduce(0, &+)
  }
}

/// Runs `action` with its owner while the storage is being destroyed.
final class Teardown {
  unowned(unsafe) let owner: Owner
  let action: (Owner) -> Void
  init(_ owner: Owner, _ action: @escaping (Owner) -> Void) {
    unsafe self.owner = owner
    self.action = action
  }
  deinit { unsafe action(owner) }
}

/// A class owner with the kinds of properties the storage can hold.
final class Owner {
  var pImpl: UnsafeMutableRawPointer?
  init() {
    let parent = Tracked(0)
    initPimpl(parent: parent, unsafeParent: parent)
  }
  deinit { deinitPimpl() }
}

@Pimpl
extension Owner {
  static let countLine = #line + 1
  var count: Int = 0
  var other: Int = 0
  var flag: Bool = false
  var strong: Tracked?
  weak var delegate: Tracked?
  unowned var parent: Tracked
  unowned(unsafe) var unsafeParent: Tracked
  var callback: (Int) -> Int = { $0 }
  var counter: Counter = Counter()
  var box: Box = Box()
  var values: [Int] = Array((0..<100).reversed())
  var names: [String] = ["a", "b", "c"]
  var teardown: Teardown?

  /// What a C callback that has only the pointer does.
  static func count(at pointer: UnsafeMutableRawPointer) -> Int {
    _pimplObject(pointer, PimplStorage.self).count
  }
}

/// The storage is created by `initPimpl` and freed by `deinitPimpl()`.
final class Lifecycle {
  var pImpl: UnsafeMutableRawPointer?
}

@Pimpl
extension Lifecycle {
  static let extensionLine = #line - 1
  var tracked: Tracked = Tracked()
}

@inline(never)
func address(of flag: inout Bool) -> UInt {
  withUnsafeMutablePointer(to: &flag) { UInt(bitPattern: $0) }
}

@inline(never)
func both(_ a: inout Int, _ b: inout Int) {
  a += 1
  b += 10
}

@inline(never)
func modify(_ x: inout Int, while body: () -> Int) -> Int {
  x += 1
  return body()
}

var PimplTestSuite = TestSuite("Pimpl")

PimplTestSuite.test("initPimpl creates the storage") {
  var point = Point(x: 1, y: 2)
  defer { point.deinitPimpl() }

  expectNotNil(point.storage)
  expectEqual(1, point.x)
  expectEqual(2, point.y)
}

PimplTestSuite.test("initial values become parameter defaults") {
  var point = Point()
  point.initPimpl()
  defer { point.deinitPimpl() }

  expectEqual(0, point.x)
  expectEqual(0, point.y)
  expectEqual([], point.tags)
}

PimplTestSuite.test("optional properties default to nil") {
  var point = Point(x: 1, y: 2)
  defer { point.deinitPimpl() }

  expectNil(point.label)
}

PimplTestSuite.test("writes go through to the storage") {
  var point = Point(x: 1, y: 2)
  defer { point.deinitPimpl() }

  point.x = 10
  point.label = "corner"
  expectEqual(10, point.x)
  expectEqual("corner", point.label)
}

PimplTestSuite.test("in-place mutation of a property value") {
  var point = Point(x: 1, y: 2)
  defer { point.deinitPimpl() }

  point.tags.append("a")
  point.tags.append("b")
  expectEqual(["a", "b"], point.tags)
}

PimplTestSuite.test("other members are untouched") {
  var point = Point(x: 0, y: 0)
  defer { point.deinitPimpl() }

  expectTrue(point.isOrigin)
  point.x = 1
  expectFalse(point.isOrigin)
}

PimplTestSuite.test("deinitPimpl frees the storage and clears the pointer") {
  let owner = Lifecycle()
  owner.initPimpl()
  expectEqual(1, Tracked.live)
  owner.deinitPimpl()
  expectNil(owner.pImpl)
  expectEqual(0, Tracked.live)
}

PimplTestSuite.test("deinitPimpl twice is a no-op") {
  let owner = Lifecycle()
  owner.initPimpl()
  owner.deinitPimpl()
  owner.deinitPimpl()
  expectNil(owner.pImpl)
  expectEqual(0, Tracked.live)
}

// The message names the property's declaration.
PimplTestSuite.test("a property after deinitPimpl traps")
  .crashOutputMatches(
    "Execution.swift:\(Owner.countLine): Fatal error: '@Pimpl' property used while its storage pointer is nil, before initPimpl or after deinitPimpl"
  )
  .code {
    let owner = Owner()
    owner.deinitPimpl()
    expectCrashLater()
    _ = owner.count
  }

PimplTestSuite.test("a property before initPimpl traps")
  .crashOutputMatches(
    "'@Pimpl' property used while its storage pointer is nil, before initPimpl or after deinitPimpl"
  )
  .code {
    let point = Point()
    expectCrashLater()
    _ = point.x
  }

// The message names the `@Pimpl` extension.
PimplTestSuite.test("initPimpl twice traps")
  .crashOutputMatches(
    "Execution.swift:\(Lifecycle.extensionLine): Fatal error: initPimpl called on an owner that already has '@Pimpl' storage"
  )
  .code {
    let owner = Lifecycle()
    owner.initPimpl()
    expectCrashLater()
    owner.initPimpl()
  }

PimplTestSuite.test("initPimpl after deinitPimpl creates new storage") {
  let owner = Owner()
  owner.count = 5
  owner.deinitPimpl()
  let parent = Tracked(1)
  owner.initPimpl(count: 9, parent: parent, unsafeParent: parent)
  expectEqual(9, owner.count)
}

// Copying a value-type owner copies the pointer, so the copies share the
// storage.
PimplTestSuite.test("assignment shares the storage") {
  var point = Point(x: 1, y: 2)
  defer { point.deinitPimpl() }

  let alias = point
  point.x = 99
  expectEqual(99, alias.x)
  expectEqual(alias.storage, point.storage)
}

// The read has its own copy.
PimplTestSuite.test("deinitPimpl during a read of a copyable field") {
  let owner = Owner()
  var visited = 0
  var sum = 0
  owner.values.forEach { value in
    visited += 1
    if visited == 10 { owner.deinitPimpl() }
    sum &+= value
  }
  expectEqual(100, visited)
  expectEqual(4950, sum)

  owner.initPimpl(parent: Tracked(1), unsafeParent: Tracked(2))
  let characters = owner.names.withUnsafeBufferPointer { buffer in
    owner.deinitPimpl()
    return buffer.reduce(0) { $0 + $1.utf8.count }
  }
  expectEqual(3, characters)
}

PimplTestSuite.test("deinitPimpl during a modification of a field traps")
  .crashOutputMatches("Simultaneous accesses")
  .code {
    let owner = Owner()
    var compared = 0
    expectCrashLater()
    owner.values.sort { a, b in
      compared += 1
      if compared == 10 { owner.deinitPimpl() }
      return a < b
    }
  }

PimplTestSuite.test("deinitPimpl during a borrow of a noncopyable field traps")
  .crashOutputMatches("Simultaneous accesses")
  .code {
    let owner = Owner()
    expectCrashLater()
    _ = owner.box.visit { owner.deinitPimpl() }
  }

// The same overlap traps for a stored property.
PimplTestSuite.test("assigning a noncopyable field during its borrow traps")
  .crashOutputMatches("Simultaneous accesses")
  .code {
    let owner = Owner()
    expectCrashLater()
    _ = owner.box.visit { owner.box = Box() }
  }

// Overlapping accesses to the fields are checked as for a class's stored
// properties.

PimplTestSuite.test("two modifications of a field at once trap")
  .crashOutputMatches("Simultaneous accesses")
  .code {
    let owner = Owner()
    expectCrashLater()
    both(&owner.count, &owner.count)
  }

PimplTestSuite.test("a read of a field during its modification traps")
  .crashOutputMatches("Simultaneous accesses")
  .code {
    let owner = Owner()
    expectCrashLater()
    _ = modify(&owner.count) { owner.count }
  }

// Without the check, `removeAll` would free the buffer `sort` writes to.
PimplTestSuite.test("replacing a field during its modification traps")
  .crashOutputMatches("Simultaneous accesses")
  .code {
    let owner = Owner()
    var compared = 0
    expectCrashLater()
    owner.values.sort { a, b in
      compared += 1
      if compared == 10 { owner.values.removeAll() }
      return a < b
    }
  }

PimplTestSuite.test("two different fields can be modified at once") {
  let owner = Owner()
  both(&owner.count, &owner.other)
  expectEqual(1, owner.count)
  expectEqual(10, owner.other)
}

// `forEach` reads a copy of the array.
PimplTestSuite.test("a field can be modified while a read of it runs") {
  let owner = Owner()
  var iterations = 0
  owner.values.forEach { _ in
    if iterations == 0 { owner.values.append(100) }
    iterations += 1
  }
  expectEqual(100, iterations)
  expectEqual(101, owner.values.count)
}

PimplTestSuite.test("a noncopyable field can be borrowed twice at once") {
  let owner = Owner()
  var inner = 0
  let outer = owner.box.visit { inner = owner.box.visit {} }
  expectEqual(4950, outer)
  expectEqual(4950, inner)
}

PimplTestSuite.test("a copyable field can be read twice at once") {
  let owner = Owner()
  var total = 0
  owner.values.forEach { _ in total += owner.values.count }
  expectEqual(100 * 100, total)
}

// The pointer is cleared before the storage is freed.
PimplTestSuite.test("deinitPimpl from a field's deinit is a no-op") {
  let owner = Owner()
  owner.teardown = Teardown(owner) { $0.deinitPimpl() }
  owner.deinitPimpl()
  expectNil(owner.pImpl)
}

PimplTestSuite.test("a property read from a field's deinit traps")
  .crashOutputMatches(
    "'@Pimpl' property used while its storage pointer is nil, before initPimpl or after deinitPimpl"
  )
  .code {
    let owner = Owner()
    owner.teardown = Teardown(owner) { _ = $0.count }
    expectCrashLater()
    owner.deinitPimpl()
  }

PimplTestSuite.test("initPimpl from a field's deinit creates new storage") {
  let owner = Owner()
  owner.teardown = Teardown(owner) { owner in
    owner.initPimpl(count: 3, parent: Tracked(1), unsafeParent: Tracked(2))
  }
  owner.deinitPimpl()
  expectNotNil(owner.pImpl)
  expectEqual(3, owner.count)
}

// A C entry point, such as one a C++ destructor calls, has only the pointer.
PimplTestSuite.test("destroyPimpl from a pointer alone") {
  let owner = Lifecycle()
  owner.initPimpl()
  let storage = owner.pImpl
  owner.pImpl = nil
  Lifecycle.destroyPimpl(storage)
  expectEqual(0, Tracked.live)
}

PimplTestSuite.test("destroyPimpl of nil is a no-op") {
  Lifecycle.destroyPimpl(nil)
}

PimplTestSuite.test("the storage from a raw pointer") {
  let owner = Owner()
  owner.count = 41
  expectEqual(41, Owner.count(at: owner.pImpl!))
}

PimplTestSuite.test("escaped identifiers") {
  let keywords = Keywords()
  keywords.initPimpl(default: 1, class: "c")
  defer { keywords.deinitPimpl() }

  expectEqual(1, keywords.default)
  keywords.class = "d"
  expectEqual("d", keywords.class)
}

PimplTestSuite.test("property names that collide with generated locals") {
  let collider = Collider()
  collider.initPimpl(storage: "s", pointer: 1, object: 2, source: 3)
  defer { collider.deinitPimpl() }

  expectEqual("s", collider.storage)
  expectEqual(1, collider.pointer)
  expectEqual(2, collider.object)
  expectEqual(3, collider.source)

  collider.storage = "t"
  collider.pointer = 4
  expectEqual("t", collider.storage)
  expectEqual(4, collider.pointer)
}

PimplTestSuite.test("generic owner") {
  let box = GenericBox<[Int]>()
  expectNil(box.pImpl)
  box.initPimpl(value: [1, 2, 3])
  defer { box.deinitPimpl() }

  expectEqual([1, 2, 3], box.value)
  expectEqual(0, box.version)

  box.value.append(4)
  box.version += 1
  expectEqual([1, 2, 3, 4], box.value)
  expectEqual(1, box.version)
}

PimplTestSuite.test("field address is in the storage and stable") {
  let owner = Owner()
  let base = UInt(bitPattern: owner.pImpl)
  let first = address(of: &owner.flag)
  let second = address(of: &owner.flag)
  expectEqual(first, second)
  expectTrue(first > base && first < base + 512)
}

PimplTestSuite.test("weak and unowned properties don't retain") {
  do {
    // The `Tracked` in `parent` is already freed, so the assignment mustn't
    // read the old value.
    let owner = Owner()
    expectEqual(0, Tracked.live)
    let parent = Tracked(1)
    owner.parent = parent
    expectEqual(1, owner.parent.id)
    owner.unsafeParent = parent
    expectEqual(1, owner.unsafeParent.id)
    do {
      let delegate = Tracked(2)
      owner.delegate = delegate
      expectEqual(2, owner.delegate?.id)
    }
    expectNil(owner.delegate)

    owner.strong = Tracked(3)
    expectEqual(3, owner.strong?.id)
    expectEqual(2, Tracked.live)
  }
  expectEqual(0, Tracked.live)
}

PimplTestSuite.test("closure property") {
  let owner = Owner()
  expectEqual(1, owner.callback(1))
  var calls = 0
  owner.callback = { calls += 1; return $0 * 2 }
  expectEqual(4, owner.callback(2))
  expectEqual(1, calls)
}

PimplTestSuite.test("noncopyable property") {
  let owner = Owner()
  owner.counter.increment()
  owner.counter.increment()
  expectEqual(2, owner.counter.value)
  owner.counter = Counter(value: 10)
  expectEqual(10, owner.counter.value)
}

PimplTestSuite.test("in-place mutation doesn't copy the buffer") {
  let owner = Owner()
  owner.values = []
  owner.values.reserveCapacity(16)
  let buffer = owner.values.withUnsafeBufferPointer { UInt(bitPattern: $0.baseAddress) }
  for i in 0..<16 { owner.values.append(i) }
  expectEqual(buffer, owner.values.withUnsafeBufferPointer { UInt(bitPattern: $0.baseAddress) })
}

runAllTests()
