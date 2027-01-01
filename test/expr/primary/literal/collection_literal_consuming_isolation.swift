// RUN: %target-typecheck-verify-swift -swift-version 6 -enable-experimental-feature CollectionLiteralsWithOwnership -enable-experimental-feature OnceFunctions
// RUN: %target-swift-frontend -dump-ast -swift-version 6 -enable-experimental-feature CollectionLiteralsWithOwnership -enable-experimental-feature OnceFunctions -DNO_ERRORS %s | %FileCheck %s

// REQUIRES: swift_feature_CollectionLiteralsWithOwnership
// REQUIRES: swift_feature_OnceFunctions
// REQUIRES: concurrency

// The consuming collection literal initializers evaluate the elements in a
// synchronous closure. Actor isolation checking treats the elements as part of
// the enclosing context, so an element that calls another actor is 'async',
// and the literal uses another initializer instead, whether the 'await' is on
// the element or around the literal. Synchronous elements inherit the
// isolation of the enclosing context.

actor Counter {
  var count = 0
  func bump() -> Int { count += 1; return count }
  // expected-note@-1 {{calls to instance method 'bump()' from outside of its actor context are implicitly asynchronous}}

  // CHECK-LABEL: func_decl{{.*}}"isolated()"
  // CHECK: dictionary_expr{{.*}}initializer="Swift.(file).Dictionary extension.init(dictionaryLiteralCapacity:initializingByAppendingWith:)
  // CHECK: array_expr{{.*}}initializer="Swift.(file).Set extension.init(arrayLiteralCapacity:initializingByAppendingWith:)
  func isolated() -> ([String: Int], Set<Int>) {
    (["count": count, "next": bump()], [count, bump()])
  }
}

@MainActor func mainValue() -> Int { 1 }

// CHECK-LABEL: func_decl{{.*}}"onMain()"
// CHECK: dictionary_expr{{.*}}initializer="Swift.(file).Dictionary extension.init(dictionaryLiteralCapacity:initializingByAppendingWith:)
@MainActor func onMain() -> [String: Int] {
  ["main": mainValue()]
}

// CHECK-LABEL: func_decl{{.*}}"crossActorDictionary(_:)"
// CHECK: dictionary_expr{{.*}}initializer="Swift.(file).Dictionary extension.init(dictionaryLiteral:)
func crossActorDictionary(_ c: Counter) async -> [String: Int] {
  ["a": await c.bump(), "b": await mainValue()]
}

// CHECK-LABEL: func_decl{{.*}}"crossActorSet(_:)"
// CHECK: array_expr{{.*}}initializer="Swift.(file).Set extension.init(arrayLiteral:)
func crossActorSet(_ c: Counter) async -> Set<Int> {
  [await c.bump(), await mainValue()]
}

// The 'await' can cover the whole literal...
// CHECK-LABEL: func_decl{{.*}}"outerAwait(_:)"
// CHECK: dictionary_expr{{.*}}initializer="Swift.(file).Dictionary extension.init(dictionaryLiteral:)
func outerAwait(_ c: Counter) async -> [String: Int] {
  await ["a": c.bump(), "b": mainValue()]
}

// ... or the call that the literal is an argument of...
func take(_ s: Set<Int>) {}
// CHECK-LABEL: func_decl{{.*}}"outerAwaitArgument(_:)"
// CHECK: array_expr{{.*}}initializer="Swift.(file).Set extension.init(arrayLiteral:)
func outerAwaitArgument(_ c: Counter) async {
  await take([c.bump(), 2])
}

// ... or an expression within an element.
// CHECK-LABEL: func_decl{{.*}}"awaitAroundElement(_:)"
// CHECK: dictionary_expr{{.*}}initializer="Swift.(file).Dictionary extension.init(dictionaryLiteral:)
func awaitAroundElement(_ c: Counter) async -> [String: Int] {
  ["a": await (c.bump() + 1)]
}

// An 'await' within a closure in an element doesn't make the literal 'async'.
// CHECK-LABEL: func_decl{{.*}}"awaitInClosure(_:)"
// CHECK: dictionary_expr{{.*}}initializer="Swift.(file).Dictionary extension.init(dictionaryLiteralCapacity:initializingByAppendingWith:)
func awaitInClosure(_ c: Counter) -> [String: () async -> Int] {
  ["a": { await c.bump() }]
}

// Where it's available, types that conform to
// ExpressibleByAsyncConsumingArrayLiteral use its 'async' initializer, which
// evaluates the elements in the enclosing context's isolation. The literal is
// then a suspension point, but not marking it with 'await' is only a warning,
// even in Swift 6 mode.
// CHECK-LABEL: func_decl{{.*}}"crossActorUniqueArray(_:)"
// CHECK: array_expr{{.*}}initializer="_Concurrency.(file).UniqueArray extension.init(arrayLiteralCapacity:asyncInitializingByAppendingWith:)
@available(SwiftStdlib 6.6, *)
func crossActorUniqueArray(_ c: Counter) async -> UniqueArray<Int> {
  [1, await c.bump()]
  // expected-warning@-1 {{array literal of type 'UniqueArray<Int>' is 'async' because its elements are, but it is not marked with 'await'}}{{3-3=await }}
}

// CHECK-LABEL: func_decl{{.*}}"outerAwaitUniqueArray(_:)"
// CHECK: array_expr{{.*}}initializer="_Concurrency.(file).UniqueArray extension.init(arrayLiteralCapacity:asyncInitializingByAppendingWith:)
@available(SwiftStdlib 6.6, *)
func outerAwaitUniqueArray(_ c: Counter) async -> UniqueArray<Int> {
  await [1, c.bump()]
}

#if !NO_ERRORS

// A synchronous context can't call another actor, as without the consuming
// initializer.
func synchronous(_ c: Counter) -> [String: Int] {
  ["a": c.bump()]
  // expected-error@-1 {{call to actor-isolated instance method 'bump()' in a synchronous nonisolated context}}
}
#endif
