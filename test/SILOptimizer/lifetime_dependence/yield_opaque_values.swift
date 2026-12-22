// RUN: %target-swift-frontend -emit-sil %s -o /dev/null -verify \
// RUN:   -enable-sil-opaque-values \
// RUN:   -sil-verify-all \
// RUN:   -enable-experimental-feature Lifetimes

// RUN: %target-swift-frontend -emit-sil %s -o /dev/null -verify \
// RUN:   -enable-sil-opaque-values \
// RUN:   -enable-library-evolution \
// RUN:   -sil-verify-all \
// RUN:   -enable-experimental-feature Lifetimes

// REQUIRES: swift_feature_Lifetimes

// A non-Escapable value yielded by a read coroutine depends on the coroutine.
// With opaque values, the dependence is marked on the borrowed address-only
// yield without copying it.

public protocol P: ~Copyable, ~Escapable {
  associatedtype Wrapped: ~Copyable, ~Escapable

  var pointee: Wrapped {
    @_lifetime(borrow self)
    get
  }
}

extension P where Self: ~Copyable & ~Escapable, Wrapped: Copyable & ~Escapable {
  public var value: Wrapped {
    @_lifetime(borrow self)
    // FIXME: This is accepted without opaque values. With them, 'self' is
    // passed to the read coroutine as a 'load_borrow' of 'value_to_address
    // self', which ends before the return, so the dependence of the yielded
    // value on the coroutine is not extended to cover the return.
    get { pointee }
    // expected-error@-1 {{lifetime-dependent value escapes its scope}}
    // expected-note@-2 {{error in compiler-generated 'get'}}
    // expected-note@-3 {{it depends on the lifetime of this parent value}}
    // expected-note@-4 {{this use causes the lifetime-dependent value to escape}}
  }
}

extension P where Self: ~Copyable & ~Escapable, Wrapped: ~Copyable & ~Escapable {
  public borrowing func borrowPointee() -> Bool {
    take(pointee)
  }
}

func take<T: ~Copyable & ~Escapable>(_: borrowing T) -> Bool { true }
