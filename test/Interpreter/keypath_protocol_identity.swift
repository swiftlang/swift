// RUN: %empty-directory(%t)
// RUN: %target-build-swift-dylib(%t/%target-library-name(keypath_protocol_identity_other)) %S/Inputs/keypath_protocol_identity_other.swift -emit-module -emit-module-path %t/keypath_protocol_identity_other.swiftmodule -module-name keypath_protocol_identity_other
// RUN: %target-codesign %t/%target-library-name(keypath_protocol_identity_other)

// RUN: %target-build-swift %s -lkeypath_protocol_identity_other -I %t -L %t -o %t/main %target-rpath(%t)
// RUN: %target-codesign %t/main
// RUN: %target-run %t/main %t/%target-library-name(keypath_protocol_identity_other) | %FileCheck %s

// RUN: %target-build-swift -O %s -lkeypath_protocol_identity_other -I %t -L %t -o %t/main-opt %target-rpath(%t)
// RUN: %target-codesign %t/main-opt
// RUN: %target-run %t/main-opt %t/%target-library-name(keypath_protocol_identity_other) | %FileCheck %s

// REQUIRES: executable_test

// https://github.com/swiftlang/swift/issues/94059

import keypath_protocol_identity_other

protocol Base {
  var a: Int { get }
  var b: Int { get }
}
protocol Derived: Base {
  var c: Int { get }
  var d: Int { get }
}
struct S: Derived {
  var a: Int { 1 }
  var b = 2
  var c: Int { 3 }
  var d = 4
}

func test<T: Derived>(_ x: T) {
  let paths: [PartialKeyPath<T>] = [\.a, \.b, \.c, \.d]
  // CHECK: inherited: 4
  print("inherited:", Set(paths).count)
  // CHECK-NEXT: values: [1, 2, 3, 4]
  print("values:", paths.map { x[keyPath: $0] as! Int })
}
test(S())

struct O: OtherDerived {
  var padding: Int { 0 }
  var base = 1
  var derived = 2
}

func testOther<T: OtherDerived>(_: T) {
  // CHECK-NEXT: other module: true true
  print("other module:", \T.base != \T.derived,
        \T.base == otherBasePath(T.self) && \T.base == otherDerivedBasePath(T.self))
}
testOther(O())

protocol P {
  var p: Int { get }
  subscript(p i: Int) -> Int { get }
}
protocol Q {
  var q: Int { get }
  subscript(q i: Int) -> Int { get }
}
struct PQ: P, Q {
  var p: Int { 1 }
  var q: Int { 2 }
  subscript(p i: Int) -> Int { i }
  subscript(q i: Int) -> Int { i }
}

func testUnrelated<T: P & Q>(_: T.Type) {
  // CHECK-NEXT: unrelated: true true
  print("unrelated:", \T.p != \T.q, \T.[p: 0] != \T.[q: 0])
}
testUnrelated(PQ.self)
