// RUN: %target-typecheck-verify-swift -enable-experimental-feature CollectionLiteralsWithOwnership -enable-experimental-feature OnceFunctions
// RUN: %target-swift-frontend -dump-ast -enable-experimental-feature CollectionLiteralsWithOwnership -enable-experimental-feature OnceFunctions -DNO_ERRORS %s | %FileCheck %s

// REQUIRES: swift_feature_CollectionLiteralsWithOwnership
// REQUIRES: swift_feature_OnceFunctions

// The thrown error type of the consuming dictionary literal initializer is
// the error type thrown by the keys and values of the dictionary literal.
// Dictionary literals with 'async' keys or values fall back to another
// dictionary literal initializer.

struct MyErr: Error {}
func typed() throws(MyErr) -> Int { 1 }
func untyped() throws -> Int { 1 }
func asyncInt() async -> Int { 1 }

struct NC: ~Copyable {}
func asyncNC() async -> NC { NC() }

@available(SwiftStdlib 6.6, *)
struct Consuming: ExpressibleByConsumingDictionaryLiteral {
  init<E: Error>(
    dictionaryLiteralCapacity capacity: Int,
    initializingByAppendingWith initializer: @once (
      _ append: (consuming String, consuming Int) -> Void
    ) throws(E) -> Void
  ) throws(E) {
    try initializer { _, _ in }
  }
}

// Noncopyable keys and values.
@available(SwiftStdlib 6.6, *)
struct ConsumingNC: ExpressibleByConsumingDictionaryLiteral {
  init<E: Error>(
    dictionaryLiteralCapacity capacity: Int,
    initializingByAppendingWith initializer: @once (
      _ append: (consuming NC, consuming NC) -> Void
    ) throws(E) -> Void
  ) throws(E) {
    try initializer { _, _ in }
  }
}

// CHECK-LABEL: func_decl{{.*}}"nonThrowing()"
// CHECK: dictionary_expr{{.*}}initializer="{{.*}}Consuming.init(dictionaryLiteralCapacity:initializingByAppendingWith:){{.*}}E -> Never
@available(SwiftStdlib 6.6, *)
func nonThrowing() -> Consuming { ["a": 1, "b": 2] }

// CHECK-LABEL: func_decl{{.*}}"typedThrowing()"
// CHECK: dictionary_expr{{.*}}initializer="{{.*}}Consuming.init(dictionaryLiteralCapacity:initializingByAppendingWith:){{.*}}E -> MyErr
@available(SwiftStdlib 6.6, *)
func typedThrowing() throws(MyErr) -> Consuming { ["a": try typed(), "b": 2] }

// CHECK-LABEL: func_decl{{.*}}"untypedThrowing()"
// CHECK: dictionary_expr{{.*}}initializer="{{.*}}Consuming.init(dictionaryLiteralCapacity:initializingByAppendingWith:){{.*}}E -> any Error
@available(SwiftStdlib 6.6, *)
func untypedThrowing() throws -> Consuming {
  ["a": try typed(), "b": try untyped()]
}

// CHECK-LABEL: func_decl{{.*}}"emptyLiteral()"
// CHECK: dictionary_expr{{.*}}initializer="{{.*}}Consuming.init(dictionaryLiteralCapacity:initializingByAppendingWith:){{.*}}E -> Never
@available(SwiftStdlib 6.6, *)
func emptyLiteral() -> Consuming { [:] }

// CHECK-LABEL: func_decl{{.*}}"noncopyable()"
// CHECK: dictionary_expr{{.*}}initializer="{{.*}}ConsumingNC.init(dictionaryLiteralCapacity:initializingByAppendingWith:)
@available(SwiftStdlib 6.6, *)
func noncopyable() -> ConsumingNC {
  let key = NC()
  return [key: NC(), NC(): NC()]
}

// CHECK-LABEL: func_decl{{.*}}"genericThrowing(_:)"
// CHECK: dictionary_expr{{.*}}initializer="{{.*}}ExpressibleByConsumingDictionaryLiteral.init(dictionaryLiteralCapacity:initializingByAppendingWith:){{.*}}Self -> T E -> MyErr
@available(SwiftStdlib 6.6, *)
func genericThrowing<T: ExpressibleByConsumingDictionaryLiteral>(
  _: T.Type
) throws(MyErr) -> T where T.Key == String, T.Value == Int {
  ["a": try typed(), "b": 2]
}

// Dictionary's own consuming initializer.
// CHECK-LABEL: func_decl{{.*}}"dictionaryThrowing()"
// CHECK: dictionary_expr{{.*}}initializer="Swift.(file).Dictionary extension.init(dictionaryLiteralCapacity:initializingByAppendingWith:){{.*}}τ_0_0 -> String τ_0_1 -> Int τ_1_0 -> MyErr
@available(SwiftStdlib 6.6, *)
func dictionaryThrowing() throws(MyErr) -> [String: Int] {
  ["a": try typed(), "b": 2]
}

// A dictionary literal without a contextual type is a Dictionary, too.
// CHECK-LABEL: func_decl{{.*}}"untypedLiteral()"
// CHECK: dictionary_expr{{.*}}initializer="Swift.(file).Dictionary extension.init(dictionaryLiteralCapacity:initializingByAppendingWith:)
@available(SwiftStdlib 6.6, *)
func untypedLiteral() {
  let d = ["a": 1, "b": 2]
  let _: [String: Int] = d
}

// KeyValuePairs only conforms to ExpressibleByDictionaryLiteral.
// CHECK-LABEL: func_decl{{.*}}"keyValuePairs()"
// CHECK: dictionary_expr{{.*}}initializer="Swift.(file).KeyValuePairs.init(dictionaryLiteral:)
@available(SwiftStdlib 6.6, *)
func keyValuePairs() -> KeyValuePairs<String, Int> { ["a": 1, "b": 2] }

// 'async' keys and values use the 'async' initializer of
// ExpressibleByAsyncConsumingDictionaryLiteral, which makes the literal a
// suspension point...
// CHECK-LABEL: func_decl{{.*}}"dictionaryAsync()"
// CHECK: dictionary_expr{{.*}}initializer="_Concurrency.(file).Dictionary extension.init(dictionaryLiteralCapacity:asyncInitializingByAppendingWith:)
@available(SwiftStdlib 6.6, *)
func dictionaryAsync() async -> [String: Int] {
  await ["a": await asyncInt(), "b": 2]
}

// ... or, where that isn't available, fall back to
// ExpressibleByDictionaryLiteral...
// CHECK-LABEL: func_decl{{.*}}"dictionaryAsyncEarlierTarget()"
// CHECK: dictionary_expr{{.*}}initializer="Swift.(file).Dictionary extension.init(dictionaryLiteral:)
func dictionaryAsyncEarlierTarget() async -> [String: Int] {
  ["a": await asyncInt(), "b": 2]
}

#if !NO_ERRORS
// ... or are diagnosed when there is no other dictionary literal initializer.
@available(SwiftStdlib 6.6, *)
func consumingAsync() async -> Consuming {
  ["a": 1, "b": await asyncInt()]
  // expected-error@-1 {{dictionary literal of type 'Consuming' cannot contain 'async' keys or values, because 'Consuming' only conforms to 'ExpressibleByConsumingDictionaryLiteral'}}
  // expected-note@-2 {{'async' element is here}}
}

@available(SwiftStdlib 6.6, *)
func noncopyableAsync() async -> ConsumingNC {
  [NC(): await asyncNC()]
  // expected-error@-1 {{dictionary literal of type 'ConsumingNC' cannot contain 'async' keys or values, because 'ConsumingNC' only conforms to 'ExpressibleByConsumingDictionaryLiteral'}}
  // expected-note@-2 {{'async' element is here}}
}

// A type that conforms only to the base protocol can't be formed from a
// dictionary literal.
@available(SwiftStdlib 6.6, *)
struct OnlyAny: ExpressibleByAnyDictionaryLiteral {
  typealias Key = String
  typealias Value = Int
}

@available(SwiftStdlib 6.6, *)
func onlyAny() -> OnlyAny {
  ["a": 1]
  // expected-error@-1 {{type 'OnlyAny' does not conform to any of the 'ExpressibleBy*DictionaryLiteral' protocols}}
}
#endif
