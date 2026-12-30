// RUN: %target-run-simple-swift | %FileCheck %s
// RUN: %target-run-simple-swift(-O -Xfrontend -sil-verify-all) | %FileCheck %s
// RUN: %target-run-simple-swift(-enable-experimental-feature CollectionLiteralsWithOwnership) | %FileCheck %s
// RUN: %target-run-simple-swift(-enable-experimental-feature CollectionLiteralsWithOwnership -O -Xfrontend -sil-verify-all) | %FileCheck %s

// REQUIRES: executable_test
// REQUIRES: swift_feature_CollectionLiteralsWithOwnership
// UNSUPPORTED: use_os_stdlib
// UNSUPPORTED: back_deployment_runtime

// ExpressibleByDictionaryLiteral supports noncopyable conforming types.

struct Table: ~Copyable, ExpressibleByDictionaryLiteral {
  var entries: [(String, Int)]
  init(dictionaryLiteral elements: (String, Int)...) { entries = elements }
  deinit { print("Table(\(entries.map { "\($0.0)=\($0.1)" })) deinit") }
}

func make<T: ExpressibleByDictionaryLiteral & ~Copyable>(_: T.Type) -> T
    where T.Key == String, T.Value == Int {
  ["x": 7, "y": 8]
}

func test() {
  // CHECK: table: 2 a 1
  let table: Table = ["a": 1, "b": 2]
  print("table:", table.entries.count, table.entries[0].0, table.entries[0].1)

  // CHECK-NEXT: generic: 2
  let generic = make(Table.self)
  print("generic:", generic.entries.count)

  // CHECK-NEXT: empty: 0
  let empty: Table = [:]
  print("empty:", empty.entries.count)

  // Each table is destroyed exactly once.
  // CHECK-DAG: Table([]) deinit
  // CHECK-DAG: Table(["x=7", "y=8"]) deinit
  // CHECK-DAG: Table(["a=1", "b=2"]) deinit
  // CHECK-NOT: deinit
}

test()
