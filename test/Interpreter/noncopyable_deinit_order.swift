// RUN: %target-run-simple-swift | %FileCheck %s
// RUN: %target-run-simple-swift(-O) | %FileCheck %s
// RUN: %target-run-simple-swift(-Osize) | %FileCheck %s

// REQUIRES: executable_test

// Local noncopyable values are destroyed in reverse declaration order, even
// when captured by escaping closures.

struct Named: ~Copyable {
  let name: Int
  deinit { print("deinit", name) }
}

@inline(never)
func escape(_ body: @escaping () -> Void) -> () -> Void { body }

@inline(never)
func testCaptured(_ name: Int) {
  let first = Named(name: name)
  let second = Named(name: name + 1)
  let useFirst = escape { print("captured", first.name) }
  let useSecond = escape { print("captured", second.name) }
  useFirst()
  useSecond()
}

// CHECK-LABEL: captured by escaping closures
// CHECK-NEXT: captured 1
// CHECK-NEXT: captured 2
// CHECK-NEXT: deinit 2
// CHECK-NEXT: deinit 1
print("captured by escaping closures")
testCaptured(1)
