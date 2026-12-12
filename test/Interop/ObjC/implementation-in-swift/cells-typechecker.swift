// `__single` pointer parameters of Objective-C methods spelled `MutableCell`
// and `Cell`.

// RUN: %target-typecheck-verify-swift \
// RUN:   -import-objc-header %S%{fs-sep}Inputs%{fs-sep}cells.h

import Foundation

// A `__single` pointer that cannot be null is implemented by a cell:
// `T *` by a `borrowing MutableCell<T>`, `const T *` by a `borrowing Cell<T>`.
// A cell next to `self` needs no `@unsafe`: C and Objective-C code can't point
// into the stored properties of a class.
@objc @implementation extension Counter {
  var value: CInt = 0

  override init() {
    super.init()
  }

  init(seed: borrowing MutableCell<CInt>) {
    seed.value = seed.value &+ 1
    value = seed.value
    super.init()
  }

  func addTwice(_ x: borrowing MutableCell<CInt>,
                y: borrowing MutableCell<CInt>) {
    x.value = x.value &+ y.value
    x.value = x.value &+ y.value
  }

  func copy(from src: borrowing Cell<CInt>,
            to dst: borrowing MutableCell<CInt>) {
    dst.value = src.value
  }

  func addValueTwice(_ x: borrowing MutableCell<CInt>) {
    x.value = x.value &+ value
    x.value = x.value &+ value
  }

  func movePoint(_ p: borrowing MutableCell<Vec2>, by delta: CInt) {
    p.value.x = p.value.x &+ delta
  }

  func addTwiceChecked(_ x: borrowing MutableCell<CInt>,
                       y: borrowing MutableCell<CInt>) throws {
    x.value = x.value &+ y.value
  }

  class func classAddTwice(_ x: borrowing MutableCell<CInt>,
                           y: borrowing MutableCell<CInt>) {
    x.value = x.value &+ y.value
  }
}

@objc @implementation
func topAddTwice(_ x: borrowing MutableCell<CInt>,
                 _ y: borrowing MutableCell<CInt>) {
  x.value = x.value &+ y.value
}

@objc @implementation extension CellShapes {
  func errorFirst(_ error: NSErrorPointer,
                  then x: borrowing MutableCell<CInt>) -> Bool {
    x.value = 1
    return true
  }

  // A cell is the caller's object, borrowed for the call.
  func consuming(_ x: consuming MutableCell<CInt>) {}
  // expected-error@-1 {{instance method 'consuming' cannot implement Objective-C method 'consuming:' because parameter 'x' must be 'borrowing' to match a '__single' pointer}} {{23-32=borrowing}}

  // A pointer that isn't `__single`, or that may be null, isn't a cell.
  func plain(_ x: borrowing MutableCell<CInt>) {}
  // expected-error@-1 {{instance method 'plain' of type '(borrowing MutableCell<CInt>) -> ()' (aka '(borrowing MutableCell<Int32>) -> ()') does not match type '(UnsafeMutablePointer<CInt>) -> Void' (aka '(UnsafeMutablePointer<Int32>) -> ()') declared by the header}}
  func nullable(_ x: borrowing MutableCell<CInt>) {}
  // expected-error@-1 {{instance method 'nullable' of type '(borrowing MutableCell<CInt>) -> ()' (aka '(borrowing MutableCell<Int32>) -> ()') does not match type '(UnsafeMutablePointer<CInt>?) -> Void' (aka '(Optional<UnsafeMutablePointer<Int32>>) -> ()') declared by the header}}

  // `Cell` is for `const T *`, `MutableCell` for `T *`.
  func constMismatch(_ x: borrowing MutableCell<CInt>,
                     mutable y: borrowing Cell<CInt>) {}
  // expected-error@-2 {{instance method 'constMismatch(_:mutable:)' of type '(borrowing MutableCell<CInt>, borrowing Cell<CInt>) -> ()' (aka '(borrowing MutableCell<Int32>, borrowing Cell<Int32>) -> ()') does not match type '(UnsafePointer<CInt>, UnsafeMutablePointer<CInt>) -> Void' (aka '(UnsafePointer<Int32>, UnsafeMutablePointer<Int32>) -> ()') declared by the header}}

  // The body of an `async` implementation runs after the method returns.
  func addAsync(_ x: borrowing MutableCell<CInt>) async -> CInt { 0 }
  // expected-error@-1 {{'async' instance method 'addAsync' cannot implement Objective-C method 'addAsync:completionHandler:' because parameter 'x' is a cell; the '__single' pointer is valid only until the method returns}}
}
