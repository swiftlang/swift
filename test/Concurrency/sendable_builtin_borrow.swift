// RUN: %target-swift-frontend -typecheck -swift-version 6 -parse-stdlib -enable-experimental-feature Lifetimes -verify %s

// REQUIRES: concurrency
// REQUIRES: swift_feature_Lifetimes

// Builtin.Borrow is Sendable only if its referent is. Structs storing a
// Builtin.Borrow must be ~Escapable, and their implicit initializer and
// accessors need the Lifetimes feature.

import Swift

final class NonSendable {
  var value = 0
}

struct BorrowsSendable: Sendable, ~Escapable {
  var x: Builtin.Borrow<Int>
}

struct BorrowsNonSendable: Sendable, ~Escapable {
  var x: Builtin.Borrow<NonSendable> // expected-error {{stored property 'x' of 'Sendable'-conforming struct 'BorrowsNonSendable' has non-Sendable type 'Builtin.Borrow<NonSendable>'}}
}

struct BorrowsNativeObject: Sendable, ~Escapable {
  var x: Builtin.Borrow<Builtin.NativeObject> // expected-error {{stored property 'x' of 'Sendable'-conforming struct 'BorrowsNativeObject' has non-Sendable type 'Builtin.Borrow<Builtin.NativeObject>'}}
}
