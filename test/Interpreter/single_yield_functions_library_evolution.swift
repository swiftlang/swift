// RUN: %empty-directory(%t)
// RUN: %target-build-swift-dylib(%t/%target-library-name(SingleYieldLibrary)) -enable-library-evolution -enable-experimental-feature SingleYieldFunctions %S/Inputs/single_yield_functions_library.swift -emit-module -emit-module-path %t/SingleYieldLibrary.swiftmodule -module-name SingleYieldLibrary
// RUN: %target-codesign %t/%target-library-name(SingleYieldLibrary)
// RUN: %target-build-swift -enable-experimental-feature SingleYieldFunctions %s -lSingleYieldLibrary -I %t -L %t -o %t/main %target-rpath(%t)
// RUN: %target-codesign %t/main
// RUN: %target-run %t/main %t/%target-library-name(SingleYieldLibrary) | %FileCheck %s

// RUN: %empty-directory(%t/opt)
// RUN: %target-build-swift-dylib(%t/opt/%target-library-name(SingleYieldLibrary)) -O -enable-library-evolution -enable-experimental-feature SingleYieldFunctions %S/Inputs/single_yield_functions_library.swift -emit-module -emit-module-path %t/opt/SingleYieldLibrary.swiftmodule -module-name SingleYieldLibrary
// RUN: %target-codesign %t/opt/%target-library-name(SingleYieldLibrary)
// RUN: %target-build-swift -O -enable-experimental-feature SingleYieldFunctions %s -lSingleYieldLibrary -I %t/opt -L %t/opt -o %t/opt/main %target-rpath(%t/opt)
// RUN: %target-codesign %t/opt/main
// RUN: %target-run %t/opt/main %t/opt/%target-library-name(SingleYieldLibrary) | %FileCheck %s

// REQUIRES: executable_test
// REQUIRES: swift_feature_SingleYieldFunctions

// Calls to single-yield functions in a library built with library evolution:
// resilient and frozen types, noncopyable types, owned yields of a resilient
// type, generics, and inlinable functions.

import SingleYieldLibrary

func other(_ label: String) -> Int {
  print(label)
  return 1
}

func addInout(_ x: inout Int, _ y: Int) {
  print("addInout")
  x += y
}

func showResource(_ r: borrowing ResilientResource, _ x: Int) {
  print("showResource \(r.name) \(x)")
}

@inline(never)
func testResilient() {
  print("-- resilient")
  let s = ResilientStore("resilient")
  let owned = s.owned()
  print(owned.name)
  print(s.borrowed().name)
  print("-- resilient done")
}
// CHECK-LABEL: -- resilient
// CHECK-NEXT: resilient owned: begin
// CHECK-NEXT: resilient owned: end
// CHECK-NEXT: resilient
// CHECK-NEXT: resilient borrowed: begin
// CHECK-NEXT: resilient borrowed: end
// CHECK-NEXT: resilient
// CHECK-NEXT: -- resilient done
// CHECK-NEXT: deinit resilient

@inline(never)
func testFrozen() {
  print("-- frozen")
  let s = FrozenStore("frozen")
  print(s.borrowed().name)
  print(s.inlinableBorrowed().name)
  print("-- frozen done")
}
// CHECK-LABEL: -- frozen
// CHECK-NEXT: frozen borrowed: begin
// CHECK-NEXT: frozen borrowed: end
// CHECK-NEXT: frozen
// CHECK-NEXT: inlinable borrowed: begin
// CHECK-NEXT: inlinable borrowed: end
// CHECK-NEXT: frozen
// CHECK-NEXT: -- frozen done
// CHECK-NEXT: deinit frozen

@inline(never)
func testNoncopyable() {
  print("-- noncopyable")
  let t = ResilientTable()
  showResource(t.borrowedRow(), other("other"))
  showResource(t.borrowedRow(), 2)
  print("-- noncopyable done")
}
// CHECK-LABEL: -- noncopyable
// CHECK-NEXT: other
// CHECK-NEXT: row: begin
// CHECK-NEXT: showResource row 1
// CHECK-NEXT: row: end
// CHECK-NEXT: row: begin
// CHECK-NEXT: showResource row 2
// CHECK-NEXT: row: end
// CHECK-NEXT: -- noncopyable done
// CHECK-NEXT: deinit row

@inline(never)
func testOwnedResilient() {
  print("-- owned resilient")
  let made = makeStore("made")
  print(made.n)
  // The owned yield is address-only here, and the call is the base of `.n`.
  print(makeStore("member").n)
  print("-- owned resilient done")
}
// CHECK-LABEL: -- owned resilient
// CHECK-NEXT: makeStore: begin
// CHECK-NEXT: makeStore: end
// CHECK-NEXT: 0
// CHECK-NEXT: makeStore: begin
// CHECK-NEXT: makeStore: end
// CHECK-NEXT: deinit member
// CHECK-NEXT: 0
// CHECK-NEXT: -- owned resilient done
// CHECK-NEXT: deinit made

@inline(never)
func testFreeFunctions() {
  print("-- free functions")
  print(borrowedGeneric(5))
  print(inlinableOwnedGeneric("string"))
  print("-- free functions done")
}
// CHECK-LABEL: -- free functions
// CHECK-NEXT: generic: begin
// CHECK-NEXT: generic: end
// CHECK-NEXT: 5
// CHECK-NEXT: inlinable generic: begin
// CHECK-NEXT: inlinable generic: end
// CHECK-NEXT: string
// CHECK-NEXT: -- free functions done

testResilient()
testFrozen()
testNoncopyable()
testOwnedResilient()
testFreeFunctions()
print("done")
// CHECK-NEXT: done
