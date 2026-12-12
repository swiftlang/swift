// Cells in `@objc @implementation`s of Objective-C++ declarations: a cell
// implements a `__single` pointer, but not a C++ reference.

// RUN: %target-typecheck-verify-swift \
// RUN:   -cxx-interoperability-mode=default \
// RUN:   -target %target-swift-5.8-abi-triple \
// RUN:   -verify-additional-file %S%{fs-sep}Inputs%{fs-sep}cells-objcxx.h \
// RUN:   -import-objc-header %S%{fs-sep}Inputs%{fs-sep}cells-objcxx.h

import Foundation

@objc @implementation extension ObjCxxCells {
  func addTwice(_ x: borrowing MutableCell<CInt>,
                y: borrowing MutableCell<CInt>) {
    x.value = x.value &+ y.value
  }

  func addTwiceRef(_ x: borrowing MutableCell<CInt>,
                   y: borrowing MutableCell<CInt>) {}
  // expected-error@-2 {{instance method 'addTwiceRef(_:y:)' of type '(borrowing MutableCell<CInt>, borrowing MutableCell<CInt>) -> ()' (aka '(borrowing MutableCell<Int32>, borrowing MutableCell<Int32>) -> ()') does not match type '(inout CInt, inout CInt) -> Void' (aka '(inout Int32, inout Int32) -> ()') declared by the header}}

  func copyRef(_ src: borrowing Cell<CInt>, to dst: borrowing MutableCell<CInt>) {}
  // expected-error@-1 {{instance method 'copyRef(_:to:)' of type '(borrowing Cell<CInt>, borrowing MutableCell<CInt>) -> ()' (aka '(borrowing Cell<Int32>, borrowing MutableCell<Int32>) -> ()') does not match type '(CInt, inout CInt) -> Void' (aka '(Int32, inout Int32) -> ()') declared by the header}}

  // A cell next to an object of foreign reference type may point into it.
  func add(from x: borrowing MutableCell<CInt>, node: Node) {}
  // expected-error@-1 {{instance method 'add(from:node:)' must be marked '@unsafe' to implement Objective-C method 'addFrom:node:'}}
  // expected-note@-2 {{Objective-C callers may pass a pointer into an object of foreign reference type as parameter 'x'}}

  @unsafe func unsafeAdd(from x: borrowing MutableCell<CInt>, node: Node) {}
}

@objc @implementation
func topRef(_ x: borrowing MutableCell<CInt>) {}
// expected-error@-1 {{global function 'topRef' of type '(borrowing MutableCell<CInt>) -> ()' (aka '(borrowing MutableCell<Int32>) -> ()') does not match type '(inout CInt) -> Void' (aka '(inout Int32) -> ()') declared by the header}}
