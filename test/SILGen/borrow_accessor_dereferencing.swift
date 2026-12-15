// RUN: %target-swift-emit-silgen -module-name main -enable-experimental-feature BuiltinModule -enable-experimental-feature Lifetimes -D ERRORS -verify %s -o /dev/null
// RUN: %target-swift-emit-silgen -module-name main -enable-experimental-feature BuiltinModule -enable-experimental-feature Lifetimes %s | %FileCheck %s

// REQUIRES: swift_feature_BuiltinModule
// REQUIRES: swift_feature_Lifetimes

// A borrow accessor marked '@_dereferencing' must return the referent of a 'Builtin.Borrow' or an unsafe
// pointer, never memory inside 'self'.

import Builtin

struct BuiltinRef<Value: ~Copyable>: ~Escapable {
  let builtin: Builtin.Borrow<Value>

  @_lifetime(borrow value)
  init(_ value: borrowing Value) {
    builtin = Builtin.makeBorrow(value)
  }

  // CHECK-LABEL: sil hidden [dereferencing] [ossa] @$s4main10BuiltinRefVAARi_zrlE5valuexvb :
  // CHECK: dereference_borrow_addr
  // CHECK-LABEL: } // end sil function '$s4main10BuiltinRefVAARi_zrlE5valuexvb'
  var value: Value {
    @_dereferencing
    borrow { Builtin.dereferenceBorrow(builtin) }
  }
}

struct Pair {
  var first: Int
  var second: Int

  var sum: Int { first + second }
}

#if ERRORS
// A subscript that an extension adds to an unsafe pointer is not a dereference.
extension UnsafePointer {
  subscript(fakeValue i: Int) -> Pointee { get { unsafe pointee } }
  subscript(fakeString i: Int) -> String { get { "" } }
}

struct FakeDereferenceRef<T>: ~Escapable {
  let pointer: UnsafePointer<T>
  let intPointer: UnsafePointer<Int>

  @_lifetime(borrow owner)
  init(unsafeAddress pointer: UnsafePointer<T>, intPointer: UnsafePointer<Int>, borrowing owner: borrowing T) {
    unsafe self.pointer = pointer
    unsafe self.intPointer = intPointer
  }

  var value: T {
    @_dereferencing
    borrow { unsafe pointer[fakeValue: 0] } // expected-error {{invalid return value from a borrow accessor with '@_dereferencing'}}
    // expected-note @-1 {{the result must be dereferenced from a 'Builtin.Borrow' or an unsafe pointer}}
  }

  var string: String {
    @_dereferencing
    borrow { unsafe intPointer[fakeString: 0] } // expected-error {{invalid return value from a borrow accessor with '@_dereferencing'}}
    // expected-note @-1 {{the result must be dereferenced from a 'Builtin.Borrow' or an unsafe pointer}}
  }
}
#endif

struct PointerRef: ~Escapable {
  let pointer: UnsafePointer<Pair>
  let stored: Int

  @_lifetime(borrow owner)
  init(unsafeAddress pointer: UnsafePointer<Pair>, borrowing owner: borrowing Pair) {
    unsafe self.pointer = pointer
    self.stored = 0
  }

  // CHECK-LABEL: sil hidden [dereferencing] [ossa] @$s4main10PointerRefV7pointeeAA4PairVvb :
  var pointee: Pair {
    @_dereferencing
    borrow { unsafe pointer.pointee }
  }

  // A projection of the referent.
  //
  // CHECK-LABEL: sil hidden [dereferencing] [ossa] @$s4main10PointerRefV5firstSivb :
  var first: Int {
    @_dereferencing
    borrow { unsafe pointer.pointee.first }
  }

  // CHECK-LABEL: sil hidden [dereferencing] [ossa] @$s4main10PointerRefV7elementAA4PairVvb :
  var element: Pair {
    @_dereferencing
    borrow { unsafe pointer[1] }
  }

#if ERRORS
  // A getter is not a projection of the referent.
  var pointeeSum: Int {
    @_dereferencing
    borrow { unsafe pointer.pointee.sum } // expected-error {{invalid return value from a borrow accessor with '@_dereferencing'}}
    // expected-note @-1 {{the result must be dereferenced from a 'Builtin.Borrow' or an unsafe pointer}}
  }

  var storedValue: Int {
    @_dereferencing
    borrow { stored } // expected-error {{invalid return value from a borrow accessor with '@_dereferencing'}}
    // expected-note @-1 {{the result must be dereferenced from a 'Builtin.Borrow' or an unsafe pointer}}
  }

  // The pointer itself is stored in 'self'.
  var pointerValue: UnsafePointer<Pair> {
    @_dereferencing
    borrow { pointer } // expected-error {{invalid return value from a borrow accessor with '@_dereferencing'}}
    // expected-note @-1 {{the result must be dereferenced from a 'Builtin.Borrow' or an unsafe pointer}}
  }
#endif
}
