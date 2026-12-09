// RUN: %empty-directory(%t)
// RUN: %target-build-swift %s -plugin-path %swift-plugin-dir -sanitize=address -g -o %t/a.out
// RUN: %target-codesign %t/a.out
// RUN: %target-run %t/a.out teardown 2>&1 | %FileCheck %s --check-prefix=TEARDOWN
// RUN: env %env-SWIFT_BACKTRACE=enable=no %env-ASAN_OPTIONS=abort_on_error=1 %target-not-crash %target-run %t/a.out bitwise-copy 2>&1 | %FileCheck %s --check-prefix=COPY
// RUN: %target-build-swift %s -plugin-path %swift-plugin-dir -sanitize=address -g -O -o %t/a-opt.out
// RUN: %target-codesign %t/a-opt.out
// RUN: %target-run %t/a-opt.out teardown 2>&1 | %FileCheck %s --check-prefix=TEARDOWN

// REQUIRES: executable_test
// REQUIRES: asan_runtime
// REQUIRES: swift_swift_parser

// Freeing the storage during a read of a field, or from a field's deinit,
// doesn't use freed memory. The crashing run turns the backtracer off, which
// otherwise hangs under Address Sanitizer on Linux.

nonisolated(unsafe) var live = 0

/// Counts live storage; its deinit runs code against the owner.
final class Tracker {
  unowned(unsafe) let owner: Owner?
  let action: ((Owner) -> Void)?
  init(_ owner: Owner? = nil, _ action: ((Owner) -> Void)? = nil) {
    unsafe self.owner = owner
    self.action = action
    live += 1
  }
  deinit {
    live -= 1
    if let action { unsafe action(owner!) }
  }
}

final class Owner {
  var pImpl: UnsafeMutableRawPointer?
}

@Pimpl
extension Owner {
  var values: [Int] = Array(0..<1000)
  var names: [String] = ["a", "b", "c"]
  var count: Int = 0
  var tracker: Tracker? = Tracker()
}

struct Value {
  var storage: UnsafeMutableRawPointer?
}

@Pimpl("storage", valueType: true)
extension Value {
  var count: Int = 0
  var tracker: Tracker? = Tracker()
}

func teardown() {
  let owner = Owner()

  // During a read of a copyable field: the read has its own copy.
  owner.initPimpl()
  var visited = 0
  var sum = 0
  owner.values.forEach { value in
    visited += 1
    if visited == 10 { owner.deinitPimpl() }
    sum &+= value
  }
  print("forEach: \(visited) \(sum), live \(live)")
  // TEARDOWN: forEach: 1000 499500, live 0

  owner.initPimpl()
  let characters = owner.names.withUnsafeBufferPointer { buffer in
    owner.deinitPimpl()
    return buffer.reduce(0) { $0 + $1.utf8.count }
  }
  print("withUnsafeBufferPointer: \(characters), live \(live)")
  // TEARDOWN: withUnsafeBufferPointer: 3, live 0

  // A field's deinit calls deinitPimpl(): a no-op, because the pointer is
  // already cleared.
  owner.initPimpl()
  owner.tracker = Tracker(owner) { $0.deinitPimpl() }
  owner.deinitPimpl()
  print("deinitPimpl from deinit: \(owner.pImpl == nil), live \(live)")
  // TEARDOWN: deinitPimpl from deinit: true, live 0

  // A field's deinit calls initPimpl(): new storage, freed later.
  owner.initPimpl()
  owner.tracker = Tracker(owner) { $0.initPimpl(count: 3) }
  owner.deinitPimpl()
  print("initPimpl from deinit: \(owner.count), live \(live)")
  // TEARDOWN: initPimpl from deinit: 3, live 1
  owner.deinitPimpl()
  print("after deinitPimpl: live \(live)")
  // TEARDOWN: after deinitPimpl: live 0
}

/// A copy of a value-type owner shares its storage, so the second
/// `deinitPimpl()` releases it again.
func bitwiseCopy() {
  var value = Value()
  value.initPimpl(count: 1)
  var copy = value
  copy.count = 2
  precondition(value.count == 2)
  value.deinitPimpl()
  copy.deinitPimpl()
  // A runtime built with assertions catches the release; otherwise Address
  // Sanitizer does.
  // COPY: {{releasing reference whose refcount is already zero|ERROR: AddressSanitizer:}}
}

switch CommandLine.arguments.last {
case "teardown": teardown()
case "bitwise-copy": bitwiseCopy()
default: fatalError("unknown case")
}
