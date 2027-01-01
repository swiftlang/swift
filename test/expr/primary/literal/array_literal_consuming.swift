// RUN: %target-typecheck-verify-swift -enable-experimental-feature CollectionLiteralsWithOwnership -enable-experimental-feature OnceFunctions
// RUN: %target-swift-frontend -dump-ast -enable-experimental-feature CollectionLiteralsWithOwnership -enable-experimental-feature OnceFunctions -DNO_ERRORS %s | %FileCheck %s

// REQUIRES: swift_feature_CollectionLiteralsWithOwnership
// REQUIRES: swift_feature_OnceFunctions

// The thrown error type of the consuming array literal initializer is the
// error type thrown by the elements of the array literal. Array literals with
// 'async' elements fall back to another array literal initializer.

struct MyErr: Error {}
func typed() throws(MyErr) -> Int { 1 }
func untyped() throws -> Int { 1 }
func asyncInt() async -> Int { 1 }

struct NC: ~Copyable {}
func asyncNC() async -> NC { NC() }

@available(SwiftStdlib 6.6, *)
struct Consuming: ExpressibleByConsumingArrayLiteral {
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
struct Both: ExpressibleByConsumingArrayLiteral,
             ExpressibleByBorrowingArrayLiteral {
  init<E: Error>(
    arrayLiteralCapacity capacity: Int,
    initializingByAppendingWith initializer: @once (
      _ append: (consuming Int) -> Void
    ) throws(E) -> Void
  ) throws(E) {
    try initializer { _ in }
  }

  init(arrayLiteralElements elements: Span<Int>) {}
}

@available(SwiftStdlib 6.6, *)
final class ConsumingClass: ExpressibleByConsumingArrayLiteral {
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
class NonFinalClass: ExpressibleByConsumingArrayLiteral {
  required init<E: Error>(
    arrayLiteralCapacity capacity: Int,
    initializingByAppendingWith initializer: @once (
      _ append: (consuming Int) -> Void
    ) throws(E) -> Void
  ) throws(E) {
    try initializer { _ in }
  }
}

// CHECK-LABEL: func_decl{{.*}}"nonThrowing()"
// CHECK: array_expr{{.*}}initializer="{{.*}}Consuming.init(arrayLiteralCapacity:initializingByAppendingWith:){{.*}}E -> Never
@available(SwiftStdlib 6.6, *)
func nonThrowing() -> Consuming { [1, 2] }

// CHECK-LABEL: func_decl{{.*}}"typedThrowing()"
// CHECK: array_expr{{.*}}initializer="{{.*}}Consuming.init(arrayLiteralCapacity:initializingByAppendingWith:){{.*}}E -> MyErr
@available(SwiftStdlib 6.6, *)
func typedThrowing() throws(MyErr) -> Consuming { [try typed(), 2] }

// CHECK-LABEL: func_decl{{.*}}"untypedThrowing()"
// CHECK: array_expr{{.*}}initializer="{{.*}}Consuming.init(arrayLiteralCapacity:initializingByAppendingWith:){{.*}}E -> any Error
@available(SwiftStdlib 6.6, *)
func untypedThrowing() throws -> Consuming { [try typed(), try untyped()] }

// CHECK-LABEL: func_decl{{.*}}"handledThrowing()"
// CHECK: array_expr{{.*}}initializer="{{.*}}Consuming.init(arrayLiteralCapacity:initializingByAppendingWith:){{.*}}E -> Never
@available(SwiftStdlib 6.6, *)
func handledThrowing() -> Consuming { [(try? typed()) ?? 0, try! untyped()] }

// CHECK-LABEL: func_decl{{.*}}"genericThrowing(_:)"
// CHECK: array_expr{{.*}}initializer="{{.*}}ExpressibleByConsumingArrayLiteral.init(arrayLiteralCapacity:initializingByAppendingWith:){{.*}}Self -> T E -> MyErr
@available(SwiftStdlib 6.6, *)
func genericThrowing<T: ExpressibleByConsumingArrayLiteral>(
  _: T.Type
) throws(MyErr) -> T where T.ArrayLiteralElement == Int {
  [try typed(), 2]
}

// CHECK-LABEL: func_decl{{.*}}"finalClass()"
// CHECK: array_expr{{.*}}initializer="{{.*}}ConsumingClass.init(arrayLiteralCapacity:initializingByAppendingWith:){{.*}}E -> MyErr
@available(SwiftStdlib 6.6, *)
func finalClass() throws(MyErr) -> ConsumingClass { [try typed()] }

// CHECK-LABEL: func_decl{{.*}}"nonFinalClass()"
// CHECK: array_expr{{.*}}initializer="{{.*}}NonFinalClass.init(arrayLiteralCapacity:initializingByAppendingWith:){{.*}}E -> MyErr
@available(SwiftStdlib 6.6, *)
func nonFinalClass() throws(MyErr) -> NonFinalClass { [try typed()] }

// Set's own consuming initializer.
// CHECK-LABEL: func_decl{{.*}}"setThrowing()"
// CHECK: array_expr{{.*}}initializer="Swift.(file).Set extension.init(arrayLiteralCapacity:initializingByAppendingWith:){{.*}}τ_0_0 -> Int τ_1_0 -> MyErr
@available(SwiftStdlib 6.6, *)
func setThrowing() throws(MyErr) -> Set<Int> { [try typed(), 2] }

// 'async' elements fall back to the borrowing initializer...
// CHECK-LABEL: func_decl{{.*}}"bothAsync()"
// CHECK: array_expr{{.*}}initializer="{{.*}}Both.init(arrayLiteralElements:)
@available(SwiftStdlib 6.6, *)
func bothAsync() async -> Both { [await asyncInt(), 2] }

// CHECK-LABEL: func_decl{{.*}}"bothSync()"
// CHECK: array_expr{{.*}}initializer="{{.*}}Both.init(arrayLiteralCapacity:initializingByAppendingWith:)
@available(SwiftStdlib 6.6, *)
func bothSync() -> Both { [1, 2] }

// Types that conform to ExpressibleByAsyncConsumingArrayLiteral use its
// 'async' initializer instead, which makes the literal a suspension point.
// CHECK-LABEL: func_decl{{.*}}"setAsync()"
// CHECK: array_expr{{.*}}initializer="_Concurrency.(file).Set extension.init(arrayLiteralCapacity:asyncInitializingByAppendingWith:)
@available(SwiftStdlib 6.6, *)
func setAsync() async -> Set<Int> { await [await asyncInt(), 2] }

// CHECK-LABEL: func_decl{{.*}}"uniqueArrayAsync()"
// CHECK: array_expr{{.*}}initializer="_Concurrency.(file).UniqueArray extension.init(arrayLiteralCapacity:asyncInitializingByAppendingWith:)
@available(SwiftStdlib 6.6, *)
func uniqueArrayAsync() async -> UniqueArray<NC> {
  await [NC(), await asyncNC()]
}

#if !NO_ERRORS
// ... or are diagnosed when there is no other array literal initializer.
@available(SwiftStdlib 6.6, *)
func consumingAsync() async -> Consuming {
  [1, await asyncInt()]
  // expected-error@-1 {{array literal of type 'Consuming' cannot contain 'async' elements, because 'Consuming' only conforms to 'ExpressibleByConsumingArrayLiteral'}}
  // expected-note@-2 {{'async' element is here}}
}
#endif
