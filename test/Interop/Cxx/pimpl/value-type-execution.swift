// RUN: %empty-directory(%t)
// RUN: split-file %s %t
// RUN: %target-interop-build-clangxx \
// RUN:   -c %S/Inputs/pimpl-person.cpp \
// RUN:   -I %S/Inputs \
// RUN:   -o %t/pimpl-person.o
// RUN: %target-swift-frontend -typecheck -verify \
// RUN:   -cxx-interoperability-mode=default \
// RUN:   -enable-experimental-feature CxxImplementation \
// RUN:   -enable-experimental-feature PimplMacro \
// RUN:   -plugin-path %swift-plugin-dir \
// RUN:   -strict-memory-safety \
// RUN:   -module-name PimplValueType \
// RUN:   -I %S/Inputs \
// RUN:   %t/person.swift %t/main.swift
// RUN: %target-interop-build-swift \
// RUN:   -enable-experimental-feature CxxImplementation \
// RUN:   -enable-experimental-feature PimplMacro \
// RUN:   -plugin-path %swift-plugin-dir \
// RUN:   -module-name PimplValueType \
// RUN:   -I %S/Inputs \
// RUN:   -Xlinker %t/pimpl-person.o \
// RUN:   %t/person.swift %t/main.swift \
// RUN:   -o %t/a.out
// RUN: %target-codesign %t/a.out
// RUN: %target-run %t/a.out
// RUN: %target-interop-build-swift \
// RUN:   -enable-experimental-feature CxxImplementation \
// RUN:   -enable-experimental-feature PimplMacro \
// RUN:   -plugin-path %swift-plugin-dir \
// RUN:   -module-name PimplValueType \
// RUN:   -I %S/Inputs \
// RUN:   -Xlinker %t/pimpl-person.o \
// RUN:   %t/person.swift %t/main.swift \
// RUN:   -O \
// RUN:   -o %t/a-opt.out
// RUN: %target-codesign %t/a-opt.out
// RUN: %target-run %t/a-opt.out
// REQUIRES: executable_test
// REQUIRES: swift_swift_parser
// REQUIRES: swift_feature_CxxImplementation
// REQUIRES: swift_feature_PimplMacro

// `@Pimpl` on a copyable C++ value type (Inputs/pimpl-person.h), copied,
// moved and assigned from Swift and from C++.

//--- person.swift
import PimplPerson

enum Color {
  case red, green, blue
}

/// The storage objects the C++ lifecycle created, held weakly.
struct WeakStorage { weak var object: AnyObject? }
nonisolated(unsafe) var storages: [WeakStorage] = []
func liveStorage() -> Int { storages.filter { $0.object != nil }.count }
func track(_ pointer: UnsafeMutableRawPointer?) {
  guard let pointer = unsafe pointer else { return }
  storages.append(WeakStorage(object: unsafe unsafeBitCast(pointer, to: AnyObject.self)))
}

@Pimpl("swiftStorage", copyable: true)
extension Person {
  var age: Int32 = 0
  var favoriteColor: Color?
  var nicknames: [String] = []
}

extension Person {
  @cxx @implementation @unsafe
  public mutating func initStorage(_ age: CInt) {
    unsafe swiftStorage = Self.allocatePimpl(age: age)
    unsafe track(swiftStorage)
  }

  @cxx @implementation @unsafe
  public mutating func copyStorage(_ other: borrowing Person) {
    unsafe swiftStorage = Self.copyPimpl(other.swiftStorage)
    unsafe track(swiftStorage)
  }

  @cxx @implementation @unsafe
  public mutating func destroyStorage() { unsafe Self.destroyPimpl(swiftStorage) }
}

//--- main.swift
import PimplPerson
import StdlibUnittest

var PimplValueTypeTestSuite = TestSuite("PimplValueType")

PimplValueTypeTestSuite.test("the C++ constructor creates the storage") {
  do {
    let person = Person(36)
    expectTrue(person.hasStorage())
    expectEqual(36, person.age)
    expectNil(person.favoriteColor)
    expectEqual([], person.nicknames)
    expectEqual(1, liveStorage())
  }
  expectEqual(0, liveStorage())
}

PimplValueTypeTestSuite.test("the class stays one pointer wide") {
  expectEqual(unsafe MemoryLayout<UnsafeRawPointer>.size, personSize())
}

PimplValueTypeTestSuite.test("copies are independent") {
  do {
    var person = Person(36)
    person.favoriteColor = .green
    person.nicknames = ["Ada"]
    var copy = person
    copy.age = 37
    copy.nicknames.append("the Enchantress of Number")

    expectEqual(36, person.age)
    expectEqual(["Ada"], person.nicknames)
    expectEqual(.green, person.favoriteColor)
    expectEqual(37, copy.age)
    expectEqual(["Ada", "the Enchantress of Number"], copy.nicknames)
    expectEqual(.green, copy.favoriteColor)
    expectEqual(2, liveStorage())
  }
  expectEqual(0, liveStorage())
}

PimplValueTypeTestSuite.test("C++ copies, assignments and moves") {
  do {
    let person = Person(36)
    copyInCxx(person, 5)
    expectEqual(1, liveStorage())
  }
  expectEqual(0, liveStorage())
}

PimplValueTypeTestSuite.test("copies of a moved-from object have no storage") {
  expectFalse(copyMovedFrom())
  expectFalse(assignFromMovedFrom())
  expectEqual(0, liveStorage())
}

PimplValueTypeTestSuite.test("assignment replaces the storage") {
  do {
    var person = Person(36)
    let other = Person(40)
    person = other
    person.age = 41
    expectEqual(41, person.age)
    expectEqual(40, other.age)
    expectEqual(2, liveStorage())
  }
  expectEqual(0, liveStorage())
}

PimplValueTypeTestSuite.test("consume frees the storage") {
  let person = Person(36)
  expectEqual(1, liveStorage())
  _ = consume person
  expectEqual(0, liveStorage())
}

PimplValueTypeTestSuite.test("swap exchanges the pointers") {
  do {
    var first = Person(1)
    var second = Person(2)
    first.swap(&second)
    expectEqual(2, first.age)
    expectEqual(1, second.age)
    expectEqual(2, liveStorage())
  }
  expectEqual(0, liveStorage())
}

runAllTests()
