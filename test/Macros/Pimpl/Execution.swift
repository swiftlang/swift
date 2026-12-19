// REQUIRES: swift_swift_parser
// REQUIRES: swift_feature_PimplMacro
// REQUIRES: executable_test

// DEFINE: %{pimpl} = -plugin-path %swift-plugin-dir -enable-experimental-feature PimplMacro
// RUN: %target-run-simple-swift(%{pimpl})
// RUN: %target-run-simple-swift(%{pimpl} -O)
// RUN: %target-run-simple-swift(%{pimpl} -O -wmo)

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

@Pimpl("storage", copyable: true)
extension Point {
  var x: Double = 0
  var y: Double = 0
  var label: String?
  var tags: [String] = []

  // Other members can share the extension.
  init(x: Double, y: Double) {
    self.init()
    storage = Self.allocatePimpl(x: x, y: y)
  }

  var isOrigin: Bool { x == 0 && y == 0 }

  func duplicate() -> Point {
    var copy = Point()
    copy.storage = Self.copyPimpl(storage)
    return copy
  }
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

/// A class owner with the kinds of properties the storage can hold.
final class Owner {
  var pImpl: UnsafeMutableRawPointer?
  init() {
    let parent = Tracked(0)
    pImpl = Self.allocatePimpl(parent: parent, unsafeParent: parent)
  }
  deinit { Self.destroyPimpl(pImpl) }

  /// Frees the storage before the owner goes away, clearing the pointer first.
  func free() {
    let pointer = pImpl
    pImpl = nil
    Self.destroyPimpl(pointer)
  }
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

  /// What a C callback that has only the pointer does.
  static func count(at pointer: UnsafeMutableRawPointer) -> Int {
    _pimplObject(pointer, PimplStorage.self).count
  }
}

/// A class owner with copy support, like a C++ reference type that C++
/// copies.
final class Document {
  var pImpl: UnsafeMutableRawPointer?
  init(lines: [String]) { pImpl = Self.allocatePimpl(lines: lines) }
  init(copying other: Document) { pImpl = Self.copyPimpl(other.pImpl) }
  deinit { Self.destroyPimpl(pImpl) }
}

@Pimpl(copyable: true)
extension Document {
  var lines: [String] = []
}

/// Storage that holds a tracked object.
final class Lifecycle {
  var pImpl: UnsafeMutableRawPointer?
}

@Pimpl
extension Lifecycle {
  var tracked: Tracked = Tracked()
}

/// The pointer property needn't be optional.
final class NonOptional {
  let pImpl: UnsafeMutableRawPointer
  init(count: Int) { pImpl = Self.allocatePimpl(count: count) }
  deinit { Self.destroyPimpl(pImpl) }
}

@Pimpl
extension NonOptional {
  var count: Int = 0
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

PimplTestSuite.test("allocatePimpl creates the storage") {
  let point = Point(x: 1, y: 2)
  defer { Point.destroyPimpl(point.storage) }

  expectNotNil(point.storage)
  expectEqual(1, point.x)
  expectEqual(2, point.y)
}

PimplTestSuite.test("initial values become parameter defaults") {
  var point = Point()
  point.storage = Point.allocatePimpl()
  defer { Point.destroyPimpl(point.storage) }

  expectEqual(0, point.x)
  expectEqual(0, point.y)
  expectEqual([], point.tags)
}

PimplTestSuite.test("optional properties default to nil") {
  let point = Point(x: 1, y: 2)
  defer { Point.destroyPimpl(point.storage) }

  expectNil(point.label)
}

PimplTestSuite.test("writes go through to the storage") {
  var point = Point(x: 1, y: 2)
  defer { Point.destroyPimpl(point.storage) }

  point.x = 10
  point.label = "corner"
  expectEqual(10, point.x)
  expectEqual("corner", point.label)
}

PimplTestSuite.test("in-place mutation of a property value") {
  var point = Point(x: 1, y: 2)
  defer { Point.destroyPimpl(point.storage) }

  point.tags.append("a")
  point.tags.append("b")
  expectEqual(["a", "b"], point.tags)
}

PimplTestSuite.test("other members are untouched") {
  var point = Point(x: 0, y: 0)
  defer { Point.destroyPimpl(point.storage) }

  expectTrue(point.isOrigin)
  point.x = 1
  expectFalse(point.isOrigin)
}

PimplTestSuite.test("destroyPimpl frees the storage") {
  let storage = Lifecycle.allocatePimpl()
  expectEqual(1, Tracked.live)
  Lifecycle.destroyPimpl(storage)
  expectEqual(0, Tracked.live)
}

PimplTestSuite.test("destroyPimpl of nil is a no-op") {
  Lifecycle.destroyPimpl(nil)
}

// The message names the property's declaration.
PimplTestSuite.test("a property after the storage is freed traps")
  .crashOutputMatches(
    "Execution.swift:\(Owner.countLine): Fatal error: '@Pimpl' property used while its storage pointer is nil"
  )
  .code {
    let owner = Owner()
    owner.free()
    expectCrashLater()
    _ = owner.count
  }

PimplTestSuite.test("a property before the storage exists traps")
  .crashOutputMatches("'@Pimpl' property used while its storage pointer is nil")
  .code {
    let point = Point()
    expectCrashLater()
    _ = point.x
  }

PimplTestSuite.test("copyPimpl gives independent storage") {
  var point = Point(x: 1, y: 2)
  point.tags = ["shared"]
  defer { Point.destroyPimpl(point.storage) }

  var copy = point.duplicate()
  defer { Point.destroyPimpl(copy.storage) }

  expectNotEqual(copy.storage, point.storage)
  expectEqual(1, copy.x)
  expectEqual(["shared"], copy.tags)

  copy.x = 99
  copy.tags.append("mine")
  expectEqual(1, point.x)
  expectEqual(["shared"], point.tags)
  expectEqual(["shared", "mine"], copy.tags)
}

PimplTestSuite.test("copyPimpl on a class owner") {
  let document = Document(lines: ["x"])
  let copy = Document(copying: document)
  copy.lines.append("y")
  expectEqual(["x"], document.lines)
  expectEqual(["x", "y"], copy.lines)
}

// As for a moved-from C++ object, the copy is what its source is.
PimplTestSuite.test("copyPimpl of nil is nil") {
  expectNil(Point.copyPimpl(nil))
}

// Copying a value-type owner copies the pointer, so the copies share the
// storage.
PimplTestSuite.test("assignment shares the storage") {
  var point = Point(x: 1, y: 2)
  defer { Point.destroyPimpl(point.storage) }

  let alias = point
  point.x = 99
  expectEqual(99, alias.x)
  expectEqual(alias.storage, point.storage)
}

PimplTestSuite.test("a non-optional pointer") {
  let owner = NonOptional(count: 1)
  owner.count += 1
  expectEqual(2, owner.count)
}

// The read has its own copy.
PimplTestSuite.test("destroyPimpl during a read of a copyable field") {
  let owner = Owner()
  var visited = 0
  var sum = 0
  owner.values.forEach { value in
    visited += 1
    if visited == 10 { owner.free() }
    sum &+= value
  }
  expectEqual(100, visited)
  expectEqual(4950, sum)

  let parent = Tracked(1)
  owner.pImpl = Owner.allocatePimpl(parent: parent, unsafeParent: parent)
  let characters = owner.names.withUnsafeBufferPointer { buffer in
    owner.free()
    return buffer.reduce(0) { $0 + $1.utf8.count }
  }
  expectEqual(3, characters)
}

// An access holds the storage, so it is freed when the access ends.
PimplTestSuite.test("destroyPimpl during a modification of a field") {
  let owner = Owner()
  owner.strong = Tracked(1)
  var compared = 0
  var liveWhenFreed = 0
  owner.values.sort { a, b in
    compared += 1
    if compared == 10 {
      owner.free()
      liveWhenFreed = Tracked.live
    }
    return a < b
  }
  expectEqual(1, liveWhenFreed)
  expectEqual(0, Tracked.live)
}

PimplTestSuite.test("destroyPimpl during a borrow of a noncopyable field") {
  let owner = Owner()
  owner.strong = Tracked(1)
  var liveWhenFreed = 0
  let sum = owner.box.visit {
    owner.free()
    liveWhenFreed = Tracked.live
  }
  expectEqual(4950, sum)
  expectEqual(1, liveWhenFreed)
  expectEqual(0, Tracked.live)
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

PimplTestSuite.test("the storage from a raw pointer") {
  let owner = Owner()
  owner.count = 41
  expectEqual(41, Owner.count(at: owner.pImpl!))
}

PimplTestSuite.test("escaped identifiers") {
  let keywords = Keywords()
  keywords.storage = Keywords.allocatePimpl(default: 1, class: "c")
  defer { Keywords.destroyPimpl(keywords.storage) }

  expectEqual(1, keywords.default)
  keywords.class = "d"
  expectEqual("d", keywords.class)
}

PimplTestSuite.test("property names that collide with generated locals") {
  let collider = Collider()
  collider.pImpl = Collider.allocatePimpl(storage: "s", pointer: 1, object: 2, source: 3)
  defer { Collider.destroyPimpl(collider.pImpl) }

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
  box.pImpl = GenericBox.allocatePimpl(value: [1, 2, 3])
  defer { GenericBox<[Int]>.destroyPimpl(box.pImpl) }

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
