// In an `@objc @implementation` of an Objective-C++ declaration, a `Ref` of a
// cell implements a `__single` pointer, but not a C++ reference.

// RUN: %target-typecheck-verify-swift \
// RUN:   -cxx-interoperability-mode=default \
// RUN:   -target %target-swift-6.2-abi-triple \
// RUN:   -import-objc-header %S%{fs-sep}Inputs%{fs-sep}cells-objcxx.h

import Foundation

@objc @implementation extension ObjCxxCells {
  func addTwice(_ x: Ref<MutableCell<CInt>>, y: Ref<MutableCell<CInt>>) {
    x.value.value = x.value.value &+ y.value.value
  }

  func addTwiceRef(_ x: Ref<MutableCell<CInt>>, y: Ref<MutableCell<CInt>>) {}
  // expected-error@-1 {{instance method 'addTwiceRef(_:y:)' of type '(Ref<MutableCell<CInt>>, Ref<MutableCell<CInt>>) -> ()' (aka '(Ref<MutableCell<Int32>>, Ref<MutableCell<Int32>>) -> ()') does not match type '(inout CInt, inout CInt) -> Void' (aka '(inout Int32, inout Int32) -> ()') declared by the header}}

  func copyRef(_ src: Ref<Cell<CInt>>, to dst: Ref<MutableCell<CInt>>) {}
  // expected-error@-1 {{instance method 'copyRef(_:to:)' of type '(Ref<Cell<CInt>>, Ref<MutableCell<CInt>>) -> ()' (aka '(Ref<Cell<Int32>>, Ref<MutableCell<Int32>>) -> ()') does not match type '(CInt, inout CInt) -> Void' (aka '(Int32, inout Int32) -> ()') declared by the header}}

  // A cell next to an object of foreign reference type requires no `@unsafe`.
  func add(from x: Ref<MutableCell<CInt>>, node: Node) {}
}

@objc @implementation
func topRef(_ x: Ref<MutableCell<CInt>>) {}
// expected-error@-1 {{global function 'topRef' of type '(Ref<MutableCell<CInt>>) -> ()' (aka '(Ref<MutableCell<Int32>>) -> ()') does not match type '(inout CInt) -> Void' (aka '(inout Int32) -> ()') declared by the header}}
