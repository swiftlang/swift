// RUN: %target-typecheck-verify-swift -disable-objc-attr-requires-foundation-module -swift-version 6
// RUN: %target-typecheck-verify-swift -disable-objc-attr-requires-foundation-module -swift-version 5 -strict-concurrency=complete

// REQUIRES: concurrency
// REQUIRES: objc_interop

// https://github.com/swiftlang/swift/issues/87848
// Calls to '@preconcurrency' optional requirements should be downgraded to
// warnings, just like calls to non-optional requirements.

@objc protocol P {
  @MainActor @preconcurrency @objc func requiredPreconcurrency()
  // expected-note@-1 {{calls to instance method 'requiredPreconcurrency()' from outside of its actor context are implicitly asynchronous}}

  @MainActor @preconcurrency @objc optional func optionalPreconcurrency()
  // expected-note@-1 4 {{calls to instance method 'optionalPreconcurrency()' from outside of its actor context are implicitly asynchronous}}

  @MainActor @objc optional func optionalMainActor()
  // expected-note@-1 {{calls to instance method 'optionalMainActor()' from outside of its actor context are implicitly asynchronous}}
}

func testExistential(_ p: P) {
  // expected-note@-1 4 {{add '@MainActor' to make global function 'testExistential' part of global actor 'MainActor'}}

  p.requiredPreconcurrency()
  // expected-warning@-1 {{call to main actor-isolated instance method 'requiredPreconcurrency()' in a synchronous nonisolated context}}

  p.optionalPreconcurrency?()
  // expected-warning@-1 {{call to main actor-isolated instance method 'optionalPreconcurrency()' in a synchronous nonisolated context}}

  p.optionalPreconcurrency!()
  // expected-warning@-1 {{call to main actor-isolated instance method 'optionalPreconcurrency()' in a synchronous nonisolated context}}

  // Without '@preconcurrency', this is still an error.
  p.optionalMainActor?()
  // expected-error@-1 {{call to main actor-isolated instance method 'optionalMainActor()' in a synchronous nonisolated context}}
}

func testGeneric<T: P>(_ p: T) {
  // expected-note@-1 2 {{add '@MainActor' to make global function 'testGeneric' part of global actor 'MainActor'}}

  p.optionalPreconcurrency?()
  // expected-warning@-1 {{call to main actor-isolated instance method 'optionalPreconcurrency()' in a synchronous nonisolated context}}

  p.optionalPreconcurrency!()
  // expected-warning@-1 {{call to main actor-isolated instance method 'optionalPreconcurrency()' in a synchronous nonisolated context}}
}
