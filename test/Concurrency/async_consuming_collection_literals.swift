// RUN: %target-typecheck-verify-swift -enable-experimental-feature CollectionLiteralsWithOwnership -enable-experimental-feature OnceFunctions -DERRORS
// RUN: %target-typecheck-verify-swift -enable-experimental-feature CollectionLiteralsWithOwnership -enable-experimental-feature OnceFunctions -swift-version 6 -DERRORS
// RUN: %target-swift-frontend -dump-ast -enable-experimental-feature CollectionLiteralsWithOwnership -enable-experimental-feature OnceFunctions %s | %FileCheck %s

// REQUIRES: concurrency
// REQUIRES: swift_feature_CollectionLiteralsWithOwnership
// REQUIRES: swift_feature_OnceFunctions

// Collection literals with 'async' elements use the 'async' consuming
// initializers when the collection type has one. The literal is then a
// suspension point, but for source compatibility, failing to mark it with
// 'await' is only a warning, in every language mode.

func value<T>(_ x: T) async -> T { x }

struct Flags: OptionSet {
  let rawValue: Int
  static let a = Flags(rawValue: 1)
}

@available(SwiftStdlib 6.6, *)
struct SyncOnly: ExpressibleByConsumingArrayLiteral {
  init<E: Error>(
    arrayLiteralCapacity capacity: Int,
    initializingByAppendingWith initializer: @once (
      _ append: (consuming Int) -> Void
    ) throws(E) -> Void
  ) throws(E) {
    try initializer { _ in }
  }
}

@available(SwiftStdlib 6.6, *)
// ExpressibleByAsyncConsumingArrayLiteral refines
// ExpressibleByConsumingArrayLiteral, so a conforming type has both
// initializers.
struct Both: ExpressibleByAsyncConsumingArrayLiteral {
  init<E: Error>(
    arrayLiteralCapacity capacity: Int,
    initializingByAppendingWith initializer: @once (
      _ append: (consuming Int) -> Void
    ) throws(E) -> Void
  ) throws(E) {
    try initializer { _ in }
  }

  nonisolated(nonsending)
  init<E: Error>(
    arrayLiteralCapacity capacity: Int,
    asyncInitializingByAppendingWith initializer: nonisolated(nonsending) @once (
      _ append: (consuming Int) -> Void
    ) async throws(E) -> Void
  ) async throws(E) {
    try await initializer { _ in }
  }
}

// CHECK-LABEL: func_decl{{.*}}"covered()"
// CHECK: array_expr{{.*}}initializer="_Concurrency.(file).Set extension.init(arrayLiteralCapacity:asyncInitializingByAppendingWith:)
@available(SwiftStdlib 6.6, *)
func covered() async -> Set<Int> {
  await [await value(1), 2]
}

// CHECK-LABEL: func_decl{{.*}}"uncovered()"
// CHECK: array_expr{{.*}}initializer="_Concurrency.(file).Set extension.init(arrayLiteralCapacity:asyncInitializingByAppendingWith:)
@available(SwiftStdlib 6.6, *)
func uncovered() async -> Set<Int> {
  [await value(1), 2] // expected-warning {{array literal of type 'Set<Int>' is 'async' because its elements are, but it is not marked with 'await'}}{{3-3=await }}
}

@available(SwiftStdlib 6.6, *)
func uncoveredDictionary() async -> [Int: String] {
  [1: await value("one")] // expected-warning {{dictionary literal of type '[Int : String]' is 'async' because its keys or values are, but it is not marked with 'await'}}{{3-3=await }}
}

@available(SwiftStdlib 6.6, *)
func uncoveredNested() async -> [Set<Int>] {
  // The outer array literal uses its original initializer.
  [[await value(1)]] // expected-warning {{array literal of type 'Set<Int>' is 'async' because its elements are, but it is not marked with 'await'}}{{3-3=await }}
}

// CHECK-LABEL: func_decl{{.*}}"user()"
// CHECK: array_expr{{.*}}initializer="{{.*}}Both.init(arrayLiteralCapacity:asyncInitializingByAppendingWith:)
@available(SwiftStdlib 6.6, *)
func user() async -> Both {
  await [await value(1)]
}

// Option sets have no 'async' consuming initializer, so they fall back to
// init(arrayLiteral:), and the literal isn't a suspension point.
// CHECK-LABEL: func_decl{{.*}}"optionSet()"
// CHECK: array_expr{{.*}}initializer="Swift.(file).SetAlgebra extension.init(arrayLiteral:)
@available(SwiftStdlib 6.6, *)
func optionSet() async -> Flags {
  [await value(.a)]
}

// An option set conforms to ExpressibleByAsyncConsumingArrayLiteral with an
// empty extension, using the SetAlgebra default of its 'async' initializer.
struct AsyncFlags: OptionSet {
  let rawValue: Int
  static let a = AsyncFlags(rawValue: 1)
  static let b = AsyncFlags(rawValue: 2)
}

@available(SwiftStdlib 6.6, *)
extension AsyncFlags: ExpressibleByAsyncConsumingArrayLiteral {}

// CHECK-LABEL: func_decl{{.*}}"asyncOptionSet()"
// CHECK: array_expr{{.*}}initializer="_Concurrency.(file).SetAlgebra extension.init(arrayLiteralCapacity:asyncInitializingByAppendingWith:)
@available(SwiftStdlib 6.6, *)
func asyncOptionSet() async -> AsyncFlags {
  await [await value(.a), .b]
}

#if ERRORS
@available(SwiftStdlib 6.6, *)
func syncOnly() async -> SyncOnly {
  [await value(1)] // expected-error {{array literal of type 'SyncOnly' cannot contain 'async' elements, because 'SyncOnly' only conforms to 'ExpressibleByConsumingArrayLiteral'}}
  // expected-note@-1 {{'async' element is here}}
}
#endif

// Literals without 'async' elements keep the synchronous initializer.
// CHECK-LABEL: func_decl{{.*}}"synchronous()"
// CHECK: array_expr{{.*}}initializer="Swift.(file).Set extension.init(arrayLiteralCapacity:initializingByAppendingWith:)
@available(SwiftStdlib 6.6, *)
func synchronous() async -> Set<Int> {
  [1, 2]
}
