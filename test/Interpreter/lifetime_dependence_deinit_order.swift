// RUN: %target-run-simple-swift(-enable-experimental-feature Lifetimes) | %FileCheck %s
// RUN: %target-run-simple-swift(-O -enable-experimental-feature Lifetimes) | %FileCheck %s
// RUN: %target-run-simple-swift(-Osize -enable-experimental-feature Lifetimes) | %FileCheck %s

// REQUIRES: executable_test
// REQUIRES: swift_feature_Lifetimes

// Local noncopyable values are destroyed in reverse declaration order. With
// lifetime dependencies, swapping their releases can free storage before a
// dependent value's deinit reads it.

final class Storage {
  let pointer: UnsafeMutablePointer<Int>

  init(_ value: Int) {
    pointer = .allocate(capacity: 1)
    pointer.initialize(to: value)
  }

  deinit {
    print("free storage", pointer.pointee)
    pointer.pointee = -1
    pointer.deallocate()
  }
}

final class Reader {
  let pointer: UnsafeMutablePointer<Int>

  init(_ pointer: UnsafeMutablePointer<Int>) { self.pointer = pointer }

  deinit { print("last read", pointer.pointee) }
}

@inline(never)
func makeStorage(_ value: Int) -> Storage { Storage(value) }

@inline(never)
func makeReader(_ pointer: UnsafeMutablePointer<Int>) -> Reader { Reader(pointer) }

struct Owner: ~Copyable {
  let storage: Storage

  init(_ value: Int) { storage = makeStorage(value) }
}

struct View: ~Copyable, ~Escapable {
  let reader: Reader

  @_lifetime(borrow owner)
  init(_ owner: borrowing Owner) { reader = makeReader(owner.storage.pointer) }
}

@inline(never)
func use(_ view: borrowing View) { print("read", view.reader.pointer.pointee) }

@inline(never)
func testLocal() {
  let owner = Owner(1)
  let view = View(owner)
  use(view)
}

// CHECK-LABEL: local
// CHECK-NEXT: read 1
// CHECK-NEXT: last read 1
// CHECK-NEXT: free storage 1
print("local")
testLocal()

@inline(never)
func testConsumed(_ owner: consuming Owner) {
  let view = View(owner)
  use(view)
}

// CHECK-LABEL: consumed
// CHECK-NEXT: read 2
// CHECK-NEXT: last read 2
// CHECK-NEXT: free storage 2
print("consumed")
testConsumed(Owner(2))

@inline(never)
func testEarlyReturn(_ stop: Bool) {
  let owner = Owner(3)
  let view = View(owner)
  if stop {
    print("stop")
    return
  }
  use(view)
}

// CHECK-LABEL: early return
// CHECK-NEXT: stop
// CHECK-NEXT: last read 3
// CHECK-NEXT: free storage 3
// CHECK-NEXT: read 3
// CHECK-NEXT: last read 3
// CHECK-NEXT: free storage 3
print("early return")
testEarlyReturn(true)
testEarlyReturn(false)
