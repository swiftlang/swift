// RUN: %target-run-simple-swift | %FileCheck %s
// RUN: %target-run-simple-swift(-O -Xfrontend -sil-verify-all) | %FileCheck %s
// RUN: %target-run-simple-swift(-enable-experimental-feature CollectionLiteralsWithOwnership) | %FileCheck %s
// RUN: %target-run-simple-swift(-enable-experimental-feature CollectionLiteralsWithOwnership -O -Xfrontend -sil-verify-all) | %FileCheck %s

// REQUIRES: executable_test
// REQUIRES: swift_feature_CollectionLiteralsWithOwnership
// UNSUPPORTED: use_os_stdlib
// UNSUPPORTED: back_deployment_runtime

// ExpressibleByArrayLiteral supports noncopyable conforming types.

struct Bag: ~Copyable, ExpressibleByArrayLiteral {
  var items: [Int]
  init(arrayLiteral elements: Int...) { items = elements }
  deinit { print("Bag(\(items)) deinit") }
}

func make<T: ExpressibleByArrayLiteral & ~Copyable>(_: T.Type) -> T
    where T.ArrayLiteralElement == Int {
  [7, 8, 9]
}

func test() {
  // CHECK: bag: [1, 2, 3]
  let bag: Bag = [1, 2, 3]
  print("bag:", bag.items)

  // CHECK-NEXT: generic: [7, 8, 9]
  let generic = make(Bag.self)
  print("generic:", generic.items)

  // CHECK-NEXT: empty: []
  let empty: Bag = []
  print("empty:", empty.items)

  // Each bag is destroyed exactly once.
  // CHECK-DAG: Bag([]) deinit
  // CHECK-DAG: Bag([7, 8, 9]) deinit
  // CHECK-DAG: Bag([1, 2, 3]) deinit
  // CHECK-NOT: deinit
}

test()
