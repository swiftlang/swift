// RUN: %target-typecheck-verify-swift -enable-experimental-feature Lifetimes

// REQUIRES: swift_feature_Lifetimes

// Placement of the '@_dereferencing' attribute.

struct SharedRef: ~Escapable {
  let pointer: UnsafePointer<Int>

  @_lifetime(borrow owner)
  init(unsafeAddress pointer: UnsafePointer<Int>, borrowing owner: borrowing Int) {
    unsafe self.pointer = pointer
  }

  var value: Int {
    @_dereferencing
    borrow { unsafe pointer.pointee }
  }

  var getterValue: Int {
    @_dereferencing // expected-error {{'@_dereferencing' is only valid on a 'borrow' accessor}}
    get { unsafe pointer.pointee }
  }
}

// The access to an exclusive reference enforces exclusivity on its referent, so a borrow of the referent cannot
// inherit the reference's dependence.
struct MutableSharedRef: ~Escapable, ~Copyable {
  let pointer: UnsafeMutablePointer<Int>

  @_lifetime(&owner)
  init(unsafeAddress pointer: UnsafeMutablePointer<Int>, mutating owner: inout Int) {
    unsafe self.pointer = pointer
  }

  var value: Int {
    @_dereferencing // expected-error {{'@_dereferencing' requires a Copyable 'Self'}}
    borrow { unsafe pointer.pointee }

    @_dereferencing // expected-error {{'@_dereferencing' is only valid on a 'borrow' accessor}}
    mutate { unsafe &pointer.pointee }
  }
}

// An Escapable 'Self' has no dependence to inherit.
struct EscapableRef {
  let pointer: UnsafePointer<Int>

  var value: Int {
    @_dereferencing // expected-error {{'@_dereferencing' requires a non-Escapable 'Self'}}
    borrow { unsafe pointer.pointee }
  }
}

// A non-Escapable referent has a dependence of its own, so a borrow of it cannot simply inherit the dependence of
// 'self'.
struct NonEscapableReferentRef: ~Escapable {
  let stored: Span<Int>

  @_lifetime(copy stored)
  init(stored: Span<Int>) {
    self.stored = stored
  }

  var span: Span<Int> {
    @_lifetime(copy self)
    @_dereferencing // expected-error {{'@_dereferencing' requires an Escapable result}}
    borrow { stored }
  }
}

// The result cannot both depend on 'self' and inherit the dependence of 'self'.
struct SelfDependentRef: ~Escapable {
  let pointer: UnsafePointer<Int>

  @_lifetime(borrow owner)
  init(unsafeAddress pointer: UnsafePointer<Int>, borrowing owner: borrowing Int) {
    unsafe self.pointer = pointer
  }

  var value: Int {
    @_dereferencing // expected-error {{'@_dereferencing' cannot be combined with '@_unsafeSelfDependentResult'}}
    @_unsafeSelfDependentResult
    borrow { unsafe pointer.pointee }
  }
}

@_dereferencing // expected-error {{'@_dereferencing' may only be used on 'accessor' declarations}}
func notAnAccessor() {}
