// REQUIRES: swift_swift_parser
// REQUIRES: swift_feature_PimplMacro
// REQUIRES: executable_test

// DEFINE: %{pimpl} = -plugin-path %swift-plugin-dir -enable-experimental-feature PimplMacro
// RUN: %target-run-simple-swift(%{pimpl})
// RUN: %target-run-simple-swift(%{pimpl} -O)

// Assigning a property while a read of it is in use works as for a stored
// property: the read copies the value.

import StdlibUnittest

final class Friend {
  var action: () -> Void = {}
  func poke() { action() }
}

struct Point {
  var x = 0
  func visit(_ body: () -> Void) { body() }
}

final class Owner {
  var pImpl: UnsafeMutableRawPointer?
  init() { pImpl = Self.allocatePimpl() }
  deinit { Self.destroyPimpl(pImpl) }
}

@Pimpl
extension Owner {
  var friend: Friend?
  var onDone: (() -> Void)?
  var callback: () -> Void = {}
  var items: [Int] = [1, 2, 3]
  var maybeItems: [Int]? = [1, 2, 3]
  var point: Point = Point()
  var maybePoint: Point? = Point()
  var name: String? = "name"
}

@inline(never)
func use(_ items: [Int], _ body: () -> Void) { body() }

var ReentrancyTestSuite = TestSuite("PimplReentrancy")

/// A delegate that unregisters itself, reached three ways.
func ownerWithSelfRemovingFriend() -> Owner {
  let owner = Owner()
  let friend = Friend()
  friend.action = { owner.friend = nil }
  owner.friend = friend
  return owner
}

ReentrancyTestSuite.test("optional chaining to a method that clears the property") {
  let owner = ownerWithSelfRemovingFriend()
  owner.friend?.poke()
  expectNil(owner.friend)
}

ReentrancyTestSuite.test("a forced unwrap to a method that clears the property") {
  let owner = ownerWithSelfRemovingFriend()
  owner.friend!.poke()
  expectNil(owner.friend)
}

ReentrancyTestSuite.test("a local copy's method clears the property") {
  let owner = ownerWithSelfRemovingFriend()
  if let friend = owner.friend { friend.poke() }
  expectNil(owner.friend)
}

ReentrancyTestSuite.test("optional chaining to a method that reads the property") {
  let owner = Owner()
  let friend = Friend()
  friend.action = { _ = owner.friend }
  owner.friend = friend
  owner.friend?.poke()
  expectNotNil(owner.friend)
}

ReentrancyTestSuite.test("a one-shot callback clears itself") {
  let owner = Owner()
  owner.onDone = { owner.onDone = nil }
  owner.onDone?()
  expectNil(owner.onDone)
}

ReentrancyTestSuite.test("a callback replaces itself") {
  let owner = Owner()
  var calls = 0
  owner.callback = {
    calls += 1
    owner.callback = {}
  }
  owner.callback()
  owner.callback()
  expectEqual(1, calls)
}

ReentrancyTestSuite.test("an array's method appends to the property") {
  let owner = Owner()
  owner.items.forEach { _ in owner.items.append(0) }
  expectEqual([1, 2, 3, 0, 0, 0], owner.items)
}

ReentrancyTestSuite.test("an optional array's method clears the property") {
  let owner = Owner()
  owner.maybeItems?.forEach { _ in owner.maybeItems = nil }
  expectNil(owner.maybeItems)
}

ReentrancyTestSuite.test("a struct's method assigns the property") {
  let owner = Owner()
  owner.point.visit { owner.point.x = 1 }
  expectEqual(1, owner.point.x)
}

ReentrancyTestSuite.test("an optional struct's method clears the property") {
  let owner = Owner()
  owner.maybePoint?.visit { owner.maybePoint = nil }
  expectNil(owner.maybePoint)
}

ReentrancyTestSuite.test("an optional string's method clears the property") {
  let owner = Owner()
  owner.name?.withCString { _ in owner.name = nil }
  expectNil(owner.name)
}

ReentrancyTestSuite.test("the property as an argument, appended to by the callee") {
  let owner = Owner()
  use(owner.items) { owner.items.append(0) }
  expectEqual([1, 2, 3, 0], owner.items)
}

ReentrancyTestSuite.test("the property appended to itself") {
  let owner = Owner()
  owner.items.append(contentsOf: owner.items)
  expectEqual([1, 2, 3, 1, 2, 3], owner.items)
}

runAllTests()
