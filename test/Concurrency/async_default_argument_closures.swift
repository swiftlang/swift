// RUN: %target-typecheck-verify-swift -swift-version 5
// RUN: %target-typecheck-verify-swift -swift-version 6

actor A {
  static let shared = A()
  func f() {}
}

// Missing await in a default argument closure.
func defaultArg(
  _ c: @escaping @Sendable () async -> Void = {
    // expected-error@+1 {{actor-isolated instance method 'f()' cannot be called from outside of the actor}}
    A.shared.f()
  }
) {}

// Correct use of await in a default argument closure.
func defaultArgAwait(
  _ c: @escaping @Sendable () async -> Void = {
    await A.shared.f()
  }
) {}

// Missing await in a regular closure.
func body() {
  let c: @Sendable () async -> Void = {
    // expected-error@+1 {{actor-isolated instance method 'f()' cannot be called from outside of the actor}}
    A.shared.f()
  }
  _ = c
}

// Unnecessary await on a synchronous function in a default argument closure.
func synchronousFunction() {}

func unnecessaryAwait(
  _ c: @escaping @Sendable () async -> Void = {
    // expected-warning@+1 {{no 'async' operations occur within 'await' expression}}
    await synchronousFunction()
  }
) {}
