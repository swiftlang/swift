// RUN: %empty-directory(%t)
// RUN: %target-swift-emit-module-interface(%t/Library.swiftinterface) %s -module-name Library -enable-experimental-feature Lifetimes
// RUN: %target-swift-typecheck-module-from-interface(%t/Library.swiftinterface) -module-name Library
// RUN: %FileCheck %s < %t/Library.swiftinterface

// REQUIRES: swift_feature_Lifetimes

// Compilers that do not support '@_dereferencing' see the accessor without it.

public struct SharedRef: ~Escapable {
  let pointer: UnsafePointer<Int>

  @_lifetime(borrow owner)
  public init(unsafeAddress pointer: UnsafePointer<Int>, borrowing owner: borrowing Int) {
    unsafe self.pointer = pointer
  }

  // CHECK: #if compiler(>=5.3) && $Dereferencing
  // CHECK-NEXT: public var value: Swift::Int {
  // CHECK-NEXT: @_dereferencing borrow
  // CHECK-NEXT: }
  // CHECK-NEXT: #else
  // CHECK-NEXT: public var value: Swift::Int {
  // CHECK-NEXT: borrow
  // CHECK-NEXT: }
  // CHECK-NEXT: #endif
  public var value: Int {
    @_dereferencing
    borrow { unsafe pointer.pointee }
  }

  // CHECK: #if compiler(>=5.3) && $Dereferencing
  // CHECK-NEXT: public subscript(offset: Swift::Int) -> Swift::Int {
  // CHECK-NEXT: @_dereferencing borrow
  // CHECK-NEXT: }
  // CHECK-NEXT: #else
  // CHECK-NEXT: public subscript(offset: Swift::Int) -> Swift::Int {
  // CHECK-NEXT: borrow
  // CHECK-NEXT: }
  // CHECK-NEXT: #endif
  public subscript(offset: Int) -> Int {
    @_dereferencing
    borrow { unsafe pointer[offset] }
  }
}
