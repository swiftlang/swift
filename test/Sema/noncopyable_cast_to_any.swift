// RUN: %target-typecheck-verify-swift -target %target-future-triple

// Only a value whose type is both `Copyable` and `Escapable` can go into an
// `Any` or an `AnyObject`. A source whose static type isn't both might still
// have a dynamic type that is: an existential can hold such a payload, and a
// generic parameter can be bound to such a type. Casting one is a question for
// the runtime, not a cast that always fails.
//
// noncopyable_is_relaxed_targets.swift and its _objc companion run similar casts
// to verify the runtime's behavior.  This checks the compilers diagnostics.

protocol P: ~Copyable {}
protocol E: ~Escapable {}

struct NC: P, ~Copyable {}
enum NE: E, ~Escapable {}

/// `Copyable` exactly when its argument is.
struct Wrapper<T: ~Copyable>: ~Copyable { var t: T }
extension Wrapper: Copyable where T: Copyable {}

/// Never `Copyable`, whatever its argument.
struct NCBox<T>: ~Copyable { var t: T }

// MARK: - The dynamic type decides: no warning

func existentialSources(_ nc: borrowing any P & ~Copyable,
                        _ ne: borrowing any E & ~Escapable,
                        _ o: borrowing (any P & ~Copyable)?) {
  _ = nc is Any
  _ = nc is AnyObject
  _ = ne is Any
  _ = ne is AnyObject
  _ = o is Any
  _ = o is AnyObject
}

func genericSources<T: ~Copyable, U: ~Escapable>(
  _ t: borrowing T, _ u: borrowing U, _ ot: borrowing T?,
  _ w: borrowing Wrapper<T>, _ tuple: borrowing (U, Int)
) {
  _ = t is Any
  _ = t is AnyObject
  _ = u is Any
  _ = u is AnyObject
  _ = ot is Any
  _ = w is Any
  _ = w is AnyObject
  _ = tuple is Any
}

func conditionalCast(_ nc: consuming any P & ~Copyable) -> Any? {
  return nc as? Any
}

func conditionalCastGeneric<T: ~Copyable>(_ t: consuming T) -> AnyObject? {
  return t as? AnyObject
}

func patternCast(_ nc: borrowing any P & ~Copyable) -> Bool {
  switch nc {
  case is Any: return true
  default: return false
  }
}

// MARK: - The static type decides: always fails

func concreteSources(_ nc: borrowing NC, _ ne: borrowing NE,
                     _ onc: borrowing NC?, _ w: borrowing Wrapper<NC>,
                     _ tuple: borrowing (NE, Int)) {
  _ = nc is Any // expected-warning {{cast from 'NC' to unrelated type 'Any' always fails}}
  _ = nc is AnyObject // expected-warning {{cast from 'NC' to unrelated type 'AnyObject' always fails}}
  _ = ne is Any // expected-warning {{cast from 'NE' to unrelated type 'Any' always fails}}
  _ = ne is AnyObject // expected-warning {{cast from 'NE' to unrelated type 'AnyObject' always fails}}
  _ = onc is Any // expected-warning {{cast from 'NC?' to unrelated type 'Any' always fails}}
  _ = w is Any // expected-warning {{cast from 'Wrapper<NC>' to unrelated type 'Any' always fails}}
  _ = tuple is Any // expected-warning {{cast from '(NE, Int)' to unrelated type 'Any' always fails}}
}

// A generic type that's never `Copyable` stays that way, whatever its argument.
func neverCopyableGeneric<T>(_ b: borrowing NCBox<T>) {
  _ = b is Any // expected-warning {{cast from 'NCBox<T>' to unrelated type 'Any' always fails}}
  _ = b is AnyObject // expected-warning {{cast from 'NCBox<T>' to unrelated type 'AnyObject' always fails}}
}

// An existential that's a generic argument is part of a fixed type: its payload
// doesn't change whether the type is `Copyable`.
func existentialArgument(_ w: borrowing Wrapper<any P & ~Copyable>) {
  _ = w is Any // expected-warning {{cast from 'Wrapper<any P & ~Copyable>' to unrelated type 'Any' always fails}}
}

// MARK: - The same reasoning applies to any existential

// `Any` and `AnyObject` are just existentials that require `Copyable` and
// `Escapable`, as a protocol existential does.
protocol Q {}

func protocolExistentialTargets<T: ~Copyable>(
  _ nc: borrowing any P & ~Copyable, _ ne: borrowing any E & ~Escapable,
  _ t: borrowing T, _ concreteNC: borrowing NC, _ concreteNE: borrowing NE
) {
  _ = nc is any Q
  _ = ne is any Q
  _ = t is any Q
  _ = concreteNC is any Q // expected-warning {{cast from 'NC' to unrelated type 'any Q' always fails}}
  _ = concreteNE is any Q // expected-warning {{cast from 'NE' to unrelated type 'any Q' always fails}}
}

// ... and in the other direction: a container that requires `Copyable` or
// `Escapable` can't hold a value that can't be.
func protocolExistentialSources(_ q: any Q, _ a: Any) {
  _ = q is NC // expected-warning {{cast from 'any Q' to unrelated type 'NC' always fails}}
  _ = q is NE // expected-warning {{cast from 'any Q' to unrelated type 'NE' always fails}}
  _ = a is NE // expected-warning {{cast from 'Any' to unrelated type 'NE' always fails}}
}
