// RUN: %target-swift-frontend -swift-version 5 -emit-sil -o /dev/null -verify %s

nonisolated(nonsending) func callee() async {}

@_unsafeInheritExecutor
func unknownIsolation() async { // expected-warning {{'@_unsafeInheritExecutor' is deprecated}}
  await callee() // expected-error {{cannot call a nonisolated(nonsending) function from an '@_unsafeInheritExecutor' function without known isolation}}
}

@_unsafeInheritExecutor
func indirectCall() async { // expected-warning {{'@_unsafeInheritExecutor' is deprecated}}
  let f: nonisolated(nonsending) () async -> Void = callee
  await f() // expected-error {{cannot call a nonisolated(nonsending) function from an '@_unsafeInheritExecutor' function without known isolation}}
}

@MainActor @_unsafeInheritExecutor
func globalActorCaller() async { // expected-warning {{'@_unsafeInheritExecutor' is deprecated}}
  await callee()
}

actor A {
  @_unsafeInheritExecutor
  func actorCaller() async { // expected-warning {{'@_unsafeInheritExecutor' is deprecated}}
    await callee()
  }
}

@_unsafeInheritExecutor
nonisolated(nonsending) func nonsendingCaller() async { // expected-warning {{'@_unsafeInheritExecutor' is deprecated}}
  await callee()
}

func replacement(isolation: isolated (any Actor)? = #isolation) async {
  await callee()
}
