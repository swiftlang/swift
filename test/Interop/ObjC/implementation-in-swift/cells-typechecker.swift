// `__single` pointer parameters of Objective-C methods spelled as a `Ref` of a
// `MutableCell` or of a `Cell`.

// RUN: %target-typecheck-verify-swift \
// RUN:   -target %target-swift-6.2-abi-triple \
// RUN:   -import-objc-header %S%{fs-sep}Inputs%{fs-sep}cells.h

import Foundation

// A `__single` `T *` is implemented by a `Ref<MutableCell<T>>` and a
// `const T *` by a `Ref<Cell<T>>`, optional if the pointer may be null.
@objc @implementation extension Counter {
  var value: CInt = 0

  override init() {
    super.init()
  }

  init(seed: Ref<MutableCell<CInt>>) {
    seed.value.value = seed.value.value &+ 1
    value = seed.value.value
    super.init()
  }

  func addTwice(_ x: Ref<MutableCell<CInt>>, y: Ref<MutableCell<CInt>>) {
    x.value.value = x.value.value &+ y.value.value
    x.value.value = x.value.value &+ y.value.value
  }

  func copy(from src: Ref<Cell<CInt>>, to dst: Ref<MutableCell<CInt>>) {
    dst.value.value = src.value.value
  }

  func addValueTwice(_ x: Ref<MutableCell<CInt>>) {
    x.value.value = x.value.value &+ value
    x.value.value = x.value.value &+ value
  }

  func movePoint(_ p: Ref<MutableCell<Vec2>>, by delta: CInt) {
    p.value.value.x = p.value.value.x &+ delta
  }

  func readNullable(_ p: Ref<Cell<CInt>>?) -> CInt {
    guard let p else { return -1 }
    return p.value.value
  }

  func bumpNullable(_ p: Ref<MutableCell<CInt>>?) {
    if let p { p.value.value += 1 }
  }

  func addTwiceChecked(_ x: Ref<MutableCell<CInt>>,
                       y: Ref<MutableCell<CInt>>) throws {
    x.value.value = x.value.value &+ y.value.value
  }

  class func classAddTwice(_ x: Ref<MutableCell<CInt>>,
                           y: Ref<MutableCell<CInt>>) {
    x.value.value = x.value.value &+ y.value.value
  }
}

@objc @implementation
func topAddTwice(_ x: Ref<MutableCell<CInt>>, _ y: Ref<MutableCell<CInt>>) {
  x.value.value = x.value.value &+ y.value.value
}

@objc @implementation extension CellShapes {
  func errorFirst(_ error: NSErrorPointer,
                  then x: Ref<MutableCell<CInt>>) -> Bool {
    x.value.value = 1
    return true
  }

  // A `Ref` that doesn't spell the parameter is rejected.

  // A pointer that isn't `__single` isn't a cell.
  func plain(_ x: Ref<MutableCell<CInt>>) {}
  // expected-error@-1 {{instance method 'plain' of type '(Ref<MutableCell<CInt>>) -> ()' (aka '(Ref<MutableCell<Int32>>) -> ()') does not match type '(UnsafeMutablePointer<CInt>) -> Void' (aka '(UnsafeMutablePointer<Int32>) -> ()') declared by the header}}

  // The optional says whether the `__single` pointer may be null.
  func nullable(_ x: Ref<MutableCell<CInt>>) {}
  // expected-error@-1 {{instance method 'nullable' of type '(Ref<MutableCell<CInt>>) -> ()' (aka '(Ref<MutableCell<Int32>>) -> ()') does not match type '(UnsafeMutablePointer<CInt>?) -> Void' (aka '(Optional<UnsafeMutablePointer<Int32>>) -> ()') declared by the header}}
  func nonNull(_ x: Ref<MutableCell<CInt>>?) {}
  // expected-error@-1 {{instance method 'nonNull' of type '(Ref<MutableCell<CInt>>?) -> ()' (aka '(Optional<Ref<MutableCell<Int32>>>) -> ()') does not match type '(UnsafeMutablePointer<CInt>) -> Void' (aka '(UnsafeMutablePointer<Int32>) -> ()') declared by the header}}

  // `Cell` is for `const T *`, `MutableCell` for `T *`.
  func constMismatch(_ x: Ref<MutableCell<CInt>>,
                     mutable y: Ref<Cell<CInt>>) {}
  // expected-error@-2 {{instance method 'constMismatch(_:mutable:)' of type '(Ref<MutableCell<CInt>>, Ref<Cell<CInt>>) -> ()' (aka '(Ref<MutableCell<Int32>>, Ref<Cell<Int32>>) -> ()') does not match type '(UnsafePointer<CInt>, UnsafeMutablePointer<CInt>) -> Void' (aka '(UnsafePointer<Int32>, UnsafeMutablePointer<Int32>) -> ()') declared by the header}}

  // The body of an `async` implementation runs after the method returns.
  func addAsync(_ x: Ref<MutableCell<CInt>>) async -> CInt { 0 }
  // expected-error@-1 {{'async' instance method 'addAsync' cannot implement Objective-C method 'addAsync:completionHandler:' because parameter 'x' is a 'Ref' of a cell; the '__single' pointer is valid only until the method returns}}
  @objc(handlerFirst:x:)
  func handlerFirst(x: Ref<MutableCell<CInt>>) async -> CInt { 0 }
  // expected-error@-1 {{'async' instance method 'handlerFirst(x:)' cannot implement Objective-C method 'handlerFirst:x:' because parameter 'x' is a 'Ref' of a cell; the '__single' pointer is valid only until the method returns}}
}
