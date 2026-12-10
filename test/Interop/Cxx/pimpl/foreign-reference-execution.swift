// RUN: %empty-directory(%t)
// RUN: split-file %s %t
// RUN: %target-interop-build-clangxx \
// RUN:   -c %S/Inputs/pimpl-owners.cpp \
// RUN:   -I %S/Inputs \
// RUN:   -o %t/pimpl-owners.o
// RUN: %target-interop-build-swift \
// RUN:   -enable-experimental-feature CxxImplementation \
// RUN:   -enable-experimental-feature PimplMacro \
// RUN:   -plugin-path %swift-plugin-dir \
// RUN:   -target %target-swift-5.8-abi-triple \
// RUN:   -module-name PimplForeignReference \
// RUN:   -I %S/Inputs \
// RUN:   -Xlinker %t/pimpl-owners.o \
// RUN:   %t/owners.swift %t/main.swift \
// RUN:   -o %t/a.out
// RUN: %target-codesign %t/a.out
// RUN: %target-run %t/a.out
// RUN: %target-interop-build-swift \
// RUN:   -enable-experimental-feature CxxImplementation \
// RUN:   -enable-experimental-feature PimplMacro \
// RUN:   -plugin-path %swift-plugin-dir \
// RUN:   -target %target-swift-5.8-abi-triple \
// RUN:   -module-name PimplForeignReference \
// RUN:   -I %S/Inputs \
// RUN:   -Xlinker %t/pimpl-owners.o \
// RUN:   %t/owners.swift %t/main.swift \
// RUN:   -O \
// RUN:   -o %t/a-opt.out
// RUN: %target-codesign %t/a-opt.out
// RUN: %target-run %t/a-opt.out
// REQUIRES: executable_test
// REQUIRES: stdlib_5_8_runtime
// REQUIRES: swift_swift_parser
// REQUIRES: swift_feature_CxxImplementation
// REQUIRES: swift_feature_PimplMacro

// `@Pimpl` on C++ foreign reference types whose constructor and destructor
// create and free the storage, behind a private pointer (SWIFT_PRIVATE_FILEID).
// The shared owner uses `@c @implementation` functions instead of members,
// which would retain it at refcount zero in its destructor
// (foreign-reference-shared-member-execution.swift).

//--- owners.swift
import PimplOwners

final class SwiftObject {
  static var live = 0
  let value: Int
  init(_ value: Int) { self.value = value; SwiftObject.live += 1 }
  deinit { SwiftObject.live -= 1 }
}

struct Counter: ~Copyable {
  var value = 0
  mutating func increment() { value += 1 }
}

@Pimpl("swiftStorage")
extension SharedOwner {
  var count: Int = 0
  var flag: Bool = false
  var name: String = ""
  var values: [Int] = []
  var item: Item?
  var requiredItem: Item = Item.create(0)
  var object: SwiftObject?
  var counter: Counter = Counter()
  var callback: () -> Int = { 0 }

  /// Whether `address` is inside this owner's storage.
  func storageContains(_ address: UInt) -> Bool {
    let base = UInt(bitPattern: swiftStorage)
    return address > base && address < base + 256
  }
}

@c @implementation
public func swift_shared_owner_allocate() -> UnsafeMutableRawPointer? {
  SharedOwner.allocatePimpl()
}

@c @implementation
public func swift_shared_owner_destroy(_ storage: UnsafeMutableRawPointer?) {
  SharedOwner.destroyPimpl(storage)
}

@Pimpl("swiftStorage")
extension ImmortalOwner {
  var count: Int = 0
  var item: Item?
  var object: SwiftObject?
}

extension ImmortalOwner {
  @cxx @implementation
  public func initStorage() { swiftStorage = Self.allocatePimpl() }

  @cxx @implementation
  public func destroyStorage() { Self.destroyPimpl(swiftStorage) }
}

//--- main.swift
import PimplOwners
import StdlibUnittest

@inline(never)
func address(of flag: inout Bool) -> UInt {
  withUnsafeMutablePointer(to: &flag) { UInt(bitPattern: $0) }
}

@inline(never)
func both(_ a: inout Int, _ b: inout Int) {
  a += 1
  b += 10
}

var PimplForeignReferenceTestSuite = TestSuite("PimplForeignReference")

PimplForeignReferenceTestSuite.test("the C++ constructor creates the storage") {
  let owner = SharedOwner.create()
  expectEqual(0, owner.count)
  expectFalse(owner.flag)
  expectEqual("", owner.name)
  expectEqual([], owner.values)
  expectNil(owner.item)
  expectEqual(0, owner.requiredItem.value)
  expectNil(owner.object)
  expectEqual(0, owner.counter.value)
  expectEqual(0, owner.callback())
}

PimplForeignReferenceTestSuite.test("writes go through to the storage") {
  let owner = SharedOwner.create()
  owner.count += 2
  owner.flag = true
  owner.name = "owner"
  owner.values.append(1)
  owner.values.append(2)
  owner.item = Item.create(5)
  owner.requiredItem = Item.create(6)
  owner.object = SwiftObject(7)
  owner.counter.increment()
  owner.callback = { 8 }

  expectEqual(2, owner.count)
  expectTrue(owner.flag)
  expectEqual("owner", owner.name)
  expectEqual([1, 2], owner.values)
  expectEqual(5, owner.item?.value)
  expectEqual(6, owner.requiredItem.value)
  expectEqual(7, owner.object?.value)
  expectEqual(1, owner.counter.value)
  expectEqual(8, owner.callback())
}

PimplForeignReferenceTestSuite.test("a field's address is in the storage") {
  let owner = SharedOwner.create()
  let first = address(of: &owner.flag)
  expectEqual(first, address(of: &owner.flag))
  expectTrue(owner.storageContains(first))
}

// Overlapping accesses to the fields trap, as for a Swift owner.
PimplForeignReferenceTestSuite.test("two modifications of a field at once trap")
  .crashOutputMatches("Simultaneous accesses")
  .code {
    let owner = SharedOwner.create()
    expectCrashLater()
    both(&owner.count, &owner.count)
  }

PimplForeignReferenceTestSuite.test("replacing a field during its modification traps")
  .crashOutputMatches("Simultaneous accesses")
  .code {
    let owner = SharedOwner.create()
    owner.values = Array((0..<100).reversed())
    var compared = 0
    expectCrashLater()
    owner.values.sort { a, b in
      compared += 1
      if compared == 10 { owner.values.removeAll() }
      return a < b
    }
  }

PimplForeignReferenceTestSuite.test("two different fields can be modified at once") {
  let owner = SharedOwner.create()
  var other = 0
  both(&owner.count, &other)
  owner.values = [0]
  both(&owner.count, &owner.values[0])
  expectEqual(2, owner.count)
  expectEqual(10, owner.values[0])
}

PimplForeignReferenceTestSuite.test("the C++ destructor destroys the storage") {
  let items = liveItems
  do {
    let owner = SharedOwner.create()
    owner.item = Item.create(1)
    owner.object = SwiftObject(2)
    expectEqual(1, liveSharedOwners)
    expectEqual(items + 2, liveItems)
    expectEqual(1, SwiftObject.live)
  }
  expectEqual(0, liveSharedOwners)
  expectEqual(items, liveItems)
  expectEqual(0, SwiftObject.live)
}

PimplForeignReferenceTestSuite.test("immortal owner") {
  let items = liveItems
  let owner = ImmortalOwner.create()
  expectTrue(owner.hasStorage())
  owner.count = 3
  owner.item = Item.create(4)
  owner.object = SwiftObject(5)
  expectEqual(3, owner.count)
  expectEqual(4, owner.item?.value)
  expectEqual(5, owner.object?.value)
  expectEqual(items + 1, liveItems)

  ImmortalOwner.destroy(owner)
  expectEqual(items, liveItems)
  expectEqual(0, SwiftObject.live)
}

runAllTests()
