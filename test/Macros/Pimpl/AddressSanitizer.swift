// REQUIRES: swift_swift_parser
// REQUIRES: swift_feature_PimplMacro
// REQUIRES: executable_test
// REQUIRES: asan_runtime

// DEFINE: %{pimpl} = -plugin-path %swift-plugin-dir -enable-experimental-feature PimplMacro
// DEFINE: %{build} = %target-build-swift %s %{pimpl} -sanitize=address -g
// RUN: %empty-directory(%t)
// RUN: %{build} -Onone -o %t/a.out
// RUN: %target-codesign %t/a.out
// RUN: %target-run %t/a.out teardown 2>&1 | %FileCheck %s --check-prefix=TEARDOWN
// RUN: env %env-SWIFT_BACKTRACE=enable=no %env-ASAN_OPTIONS=abort_on_error=1 \
// RUN:   %target-not-crash %target-run %t/a.out bitwise-copy 2>&1 \
// RUN:   | %FileCheck %s --check-prefix=COPY
// RUN: %{build} -O -o %t/a-opt.out
// RUN: %target-codesign %t/a-opt.out
// RUN: %target-run %t/a-opt.out teardown 2>&1 | %FileCheck %s --check-prefix=TEARDOWN
// RUN: %{build} -O -enforce-exclusivity=unchecked -o %t/a-unchecked.out
// RUN: %target-codesign %t/a-unchecked.out
// RUN: %target-run %t/a-unchecked.out teardown 2>&1 | %FileCheck %s --check-prefix=TEARDOWN

// Freeing the storage during an access to a field doesn't use freed memory,
// even without run-time exclusivity checks: the access holds the storage
// until it ends. The crashing run turns the backtracer off, which otherwise
// hangs under Address Sanitizer on Linux.

nonisolated(unsafe) var live = 0

/// Counts live storage.
final class Tracker {
  init() { live += 1 }
  deinit { live -= 1 }
}

struct Box: ~Copyable {
  var values: [Int] = Array(0..<100)
  borrowing func visit(_ body: () -> Void) -> Int {
    body()
    return values.reduce(0, &+)
  }
}

final class Owner {
  var pImpl: UnsafeMutableRawPointer?

  /// Frees the storage, clearing the pointer first.
  func free() {
    let pointer = pImpl
    pImpl = nil
    Self.destroyPimpl(pointer)
  }
}

@Pimpl
extension Owner {
  var values: [Int] = Array(0..<1000)
  var names: [String] = ["a", "b", "c"]
  var box: Box = Box()
  var count: Int = 0
  var tracker: Tracker? = Tracker()
}

struct Value {
  var storage: UnsafeMutableRawPointer?
}

@Pimpl("storage", copyable: true)
extension Value {
  var count: Int = 0
  var tracker: Tracker? = Tracker()
}

func teardown() {
  let owner = Owner()

  // During a read of a copyable field: the read has its own copy.
  owner.pImpl = Owner.allocatePimpl()
  var visited = 0
  var sum = 0
  owner.values.forEach { value in
    visited += 1
    if visited == 10 { owner.free() }
    sum &+= value
  }
  print("forEach: \(visited) \(sum), live \(live)")
  // TEARDOWN: forEach: 1000 499500, live 0

  owner.pImpl = Owner.allocatePimpl()
  let characters = owner.names.withUnsafeBufferPointer { buffer in
    owner.free()
    return buffer.reduce(0) { $0 + $1.utf8.count }
  }
  print("withUnsafeBufferPointer: \(characters), live \(live)")
  // TEARDOWN: withUnsafeBufferPointer: 3, live 0

  // During a modification: the storage is freed when `sort` returns.
  owner.pImpl = Owner.allocatePimpl()
  var compared = 0
  var liveWhenFreed = 0
  owner.values.sort { a, b in
    compared += 1
    if compared == 10 {
      owner.free()
      liveWhenFreed = live
    }
    return a > b
  }
  print("sort: live \(liveWhenFreed), then \(live)")
  // TEARDOWN: sort: live 1, then 0

  // During a borrow of a noncopyable field.
  owner.pImpl = Owner.allocatePimpl()
  let visitSum = owner.box.visit {
    owner.free()
    liveWhenFreed = live
  }
  print("visit: \(visitSum), live \(liveWhenFreed), then \(live)")
  // TEARDOWN: visit: 4950, live 1, then 0
}

/// A value-type owner copied without `copyPimpl(_:)` shares its storage, so
/// the second `destroyPimpl(_:)` releases it again.
func bitwiseCopy() {
  var value = Value()
  value.storage = Value.allocatePimpl(count: 1)
  var copy = value
  copy.count = 2
  precondition(value.count == 2)
  Value.destroyPimpl(value.storage)
  Value.destroyPimpl(copy.storage)
  // A runtime built with assertions catches the release; otherwise Address
  // Sanitizer does.
  // COPY: {{releasing reference whose refcount is already zero|ERROR: AddressSanitizer:}}
}

switch CommandLine.arguments.last {
case "teardown": teardown()
case "bitwise-copy": bitwiseCopy()
default: fatalError("unknown case")
}
