// RUN: %target-swift-frontend -typecheck -swift-version 6 -parse-stdlib -enable-experimental-feature Lifetimes -verify %s

// REQUIRES: concurrency
// REQUIRES: swift_feature_Lifetimes

// Builtin.Borrow is Sendable only if its referent is. Structs storing a
// Builtin.Borrow must be ~Escapable, and their implicit initializer and
// accessors need the Lifetimes feature.

import Swift

final class NonSendable { // expected-note {{class 'NonSendable' does not conform to the 'Sendable' protocol}}
  var value = 0
}

struct BorrowsSendable: Sendable, ~Escapable {
  var x: Builtin.Borrow<Int>
}

struct BorrowsNonSendable: Sendable, ~Escapable {
  var x: Builtin.Borrow<NonSendable> // expected-error {{stored property 'x' of 'Sendable'-conforming struct 'BorrowsNonSendable' contains non-Sendable type 'NonSendable'}}
}

struct BorrowsNativeObject: Sendable, ~Escapable {
  var x: Builtin.Borrow<Builtin.NativeObject> // expected-error {{stored property 'x' of 'Sendable'-conforming struct 'BorrowsNativeObject' contains non-Sendable type 'Builtin.NativeObject'}}
}

struct BorrowsGeneric<T>: Sendable, ~Escapable { // expected-note {{consider making generic parameter 'T' conform to the 'Sendable' protocol}}
  var x: Builtin.Borrow<T> // expected-error {{stored property 'x' of 'Sendable'-conforming generic struct 'BorrowsGeneric' contains non-Sendable type 'T'}}
}

struct BorrowsSendableGeneric<T: Sendable>: Sendable, ~Escapable {
  var x: Builtin.Borrow<T>
}
