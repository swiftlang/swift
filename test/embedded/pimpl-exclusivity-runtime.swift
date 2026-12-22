// REQUIRES: swift_swift_parser
// REQUIRES: swift_feature_PimplMacro
// REQUIRES: executable_test
// REQUIRES: swift_feature_Embedded
// REQUIRES: swift_feature_EmbeddedDynamicExclusivity
// REQUIRES: embedded_stdlib_default_codegen
// UNSUPPORTED: OS=wasip1
// UNSUPPORTED: OS=emscripten

// DEFINE: %{pimpl} = -plugin-path %swift-plugin-dir -enable-experimental-feature PimplMacro
// DEFINE: %{compile} = %target-swift-frontend %s %{pimpl} -c -parse-as-library \
// DEFINE:   -module-name main -enable-experimental-feature Embedded \
// DEFINE:   -enable-experimental-feature EmbeddedDynamicExclusivity -enforce-exclusivity=checked
// RUN: %empty-directory(%t)

// The overlaps a stored property allows run, at -Onone and -Osize.
// RUN: %{compile} -Onone -o %t/allowed-Onone.o
// RUN: %target-embedded-link %t/allowed-Onone.o -o %t/allowed-Onone.out -dead_strip
// RUN: %target-run %t/allowed-Onone.out | %FileCheck %s
// RUN: %{compile} -Osize -o %t/allowed-Osize.o
// RUN: %target-embedded-link %t/allowed-Osize.o -o %t/allowed-Osize.out -dead_strip
// RUN: %target-run %t/allowed-Osize.out | %FileCheck %s

// The ones it doesn't allow trap, one binary each (Embedded prints no message).
// RUN: %{compile} -Osize -D MODIFY_TWICE -o %t/modify-twice.o
// RUN: %target-embedded-link %t/modify-twice.o -o %t/modify-twice.out -dead_strip
// RUN: %target-run not --crash %t/modify-twice.out
// RUN: %{compile} -Osize -D READ_DURING_MODIFY -o %t/read-during-modify.o
// RUN: %target-embedded-link %t/read-during-modify.o -o %t/read-during-modify.out -dead_strip
// RUN: %target-run not --crash %t/read-during-modify.out
// RUN: %{compile} -Osize -D REPLACE_DURING_SORT -o %t/replace-during-sort.o
// RUN: %target-embedded-link %t/replace-during-sort.o -o %t/replace-during-sort.out -dead_strip
// RUN: %target-run not --crash %t/replace-during-sort.out
// RUN: %{compile} -Osize -D ASSIGN_DURING_BORROW -o %t/assign-during-borrow.o
// RUN: %target-embedded-link %t/assign-during-borrow.o -o %t/assign-during-borrow.out -dead_strip
// RUN: %target-run not --crash %t/assign-during-borrow.out

// With run-time exclusivity checks in Embedded Swift, accesses to `@Pimpl`
// properties are checked as a class's stored properties are. Freeing the
// storage during an access frees it when the access ends.
//
//   MODIFY_TWICE          two modifications of a field at once
//   READ_DURING_MODIFY    a read of a field during its modification
//   REPLACE_DURING_SORT   replacing an array field while `sort` modifies it in place
//   ASSIGN_DURING_BORROW  assigning a noncopyable field during a borrow of it

var live = 0

/// Counts the live storage.
final class Tracker {
  init() { live += 1 }
  deinit { live -= 1 }
}

struct Box: ~Copyable {
  var values: [Int] = [1, 2, 3]

  borrowing func visit(_ body: () -> Void) -> Int {
    body()
    var sum = 0
    for value in values { sum += value }
    return sum
  }
}

final class Owner {
  var pImpl: UnsafeMutableRawPointer?
  init() { pImpl = Self.allocatePimpl() }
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
  var count: Int = 0
  var other: Int = 0
  var values: [Int] = [5, 4, 3, 2, 1, 0]
  var box: Box = Box()
  var tracker: Tracker = Tracker()
}

@inline(never) func both(_ a: inout Int, _ b: inout Int) {
  a += 1
  b += 10
}

@inline(never) func modify(_ x: inout Int, while body: () -> Int) -> Int {
  x += 1
  return body()
}

@main
struct Main {
  static func main() {
    let owner = Owner()
#if MODIFY_TWICE
    both(&owner.count, &owner.count)
#elseif READ_DURING_MODIFY
    _ = modify(&owner.count) { owner.count }
#elseif REPLACE_DURING_SORT
    var compared = 0
    owner.values.sort { a, b in
      compared += 1
      if compared == 3 { owner.values.removeAll() }
      return a < b
    }
#elseif ASSIGN_DURING_BORROW
    _ = owner.box.visit { owner.box = Box() }
#else
    // Two different fields.
    both(&owner.count, &owner.other)
    print("different fields: \(owner.count) \(owner.other)")
    // CHECK: different fields: 1 10

    // A modification while a read of a copy runs.
    var iterations = 0
    owner.values.forEach { _ in
      if iterations == 0 { owner.values.append(9) }
      iterations += 1
    }
    print("modified during forEach: \(iterations) \(owner.values.count)")
    // CHECK-NEXT: modified during forEach: 6 7

    // Nested borrows of a noncopyable field, and nested reads of a copyable one.
    var inner = 0
    let outer = owner.box.visit { inner = owner.box.visit {} }
    var total = 0
    owner.values.forEach { _ in total += owner.values.count }
    print("nested: \(outer) \(inner) \(total)")
    // CHECK-NEXT: nested: 6 6 49

    // destroyPimpl(_:) during a read of a copyable field.
    var sum = 0
    owner.values.forEach { value in
      if sum == 0 { owner.free() }
      sum += value
    }
    print("destroyPimpl during forEach: \(sum) \(owner.pImpl == nil)")
    // CHECK-NEXT: destroyPimpl during forEach: 24 true

    // destroyPimpl(_:) while `sort` modifies a field, and during a borrow of a
    // noncopyable field: the access holds the storage until it ends.
    let sorted = Owner()
    var compared = 0
    var liveWhenFreed = 0
    sorted.values.sort { a, b in
      compared += 1
      if compared == 3 {
        sorted.free()
        liveWhenFreed = live
      }
      return a < b
    }
    print("destroyPimpl during sort: \(liveWhenFreed) \(live)")
    // CHECK-NEXT: destroyPimpl during sort: 1 0

    let borrowed = Owner()
    let visited = borrowed.box.visit {
      borrowed.free()
      liveWhenFreed = live
    }
    print("destroyPimpl during a borrow: \(visited) \(liveWhenFreed) \(live)")
    // CHECK-NEXT: destroyPimpl during a borrow: 6 1 0
#endif
  }
}
