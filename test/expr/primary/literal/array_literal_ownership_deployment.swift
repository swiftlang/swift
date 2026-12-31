// RUN: %target-typecheck-verify-swift -enable-experimental-feature CollectionLiteralsWithOwnership -enable-experimental-feature OnceFunctions
// RUN: %target-swift-frontend -dump-ast -enable-experimental-feature CollectionLiteralsWithOwnership -enable-experimental-feature OnceFunctions %s | %FileCheck %s

// REQUIRES: swift_feature_CollectionLiteralsWithOwnership
// REQUIRES: swift_feature_OnceFunctions
// REQUIRES: OS=macosx

// Array literals use the ExpressibleByConsumingArrayLiteral and
// ExpressibleByBorrowingArrayLiteral initializers in code that deploys prior to
// the introduction of those protocols, as long as the initializer itself is
// available there. The default deployment target predates both Swift 6.2 and
// Swift 6.6.

struct Bag {
  var count = 0

  // Available everywhere, even though the conformance isn't.
  init<E: Error>(
    arrayLiteralCapacity capacity: Int,
    initializingByAppendingWith initializer: @once (
      _ append: (consuming Int) -> Void
    ) throws(E) -> Void
  ) throws(E) {
    try initializer { _ in count += 1 }
  }
}

@available(SwiftStdlib 6.6, *)
extension Bag: ExpressibleByConsumingArrayLiteral { }

struct OnlyArrayLiteral: ExpressibleByArrayLiteral {
  init(arrayLiteral elements: Int...) { }
}

// CHECK-LABEL: func_decl{{.*}}"setLiteral()"
// CHECK: array_expr{{.*}}initializer="Swift.(file).Set extension.init(arrayLiteralCapacity:initializingByAppendingWith:)
func setLiteral() -> Set<Int> { [1, 2, 3] }

// UniqueArray is available everywhere, as is its consuming initializer.
// CHECK-LABEL: func_decl{{.*}}"uniqueArrayLiteral()"
// CHECK: array_expr{{.*}}initializer="Swift.(file).UniqueArray extension.init(arrayLiteralCapacity:initializingByAppendingWith:)
func uniqueArrayLiteral() -> UniqueArray<Int> { [1, 2, 3] }

struct NC: ~Copyable {}

// CHECK-LABEL: func_decl{{.*}}"noncopyableUniqueArrayLiteral()"
// CHECK: array_expr{{.*}}initializer="Swift.(file).UniqueArray extension.init(arrayLiteralCapacity:initializingByAppendingWith:)
func noncopyableUniqueArrayLiteral() -> UniqueArray<NC> {
  let x = NC()
  return [x, NC()]
}

// InlineArray's consuming initializer is as available as InlineArray, though
// its literals don't use it.
@available(SwiftStdlib 6.2, *)
func inlineArrayConsumingInit() -> InlineArray<2, Int> {
  InlineArray(arrayLiteralCapacity: 2) { append in append(1); append(2) }
}

// CHECK-LABEL: func_decl{{.*}}"simdLiteral()"
// CHECK: array_expr{{.*}}initializer="Swift.(file).SIMD extension.init(arrayLiteralCapacity:initializingByAppendingWith:)
func simdLiteral() -> SIMD4<Float> { [1, 2, 3, 4] }

// CHECK-LABEL: func_decl{{.*}}"bagLiteral()"
// CHECK: array_expr{{.*}}initializer="{{.*}}Bag.init(arrayLiteralCapacity:initializingByAppendingWith:)
func bagLiteral() -> Bag { [1, 2, 3] }

// CHECK-LABEL: func_decl{{.*}}"onlyArrayLiteral()"
// CHECK: array_expr{{.*}}initializer="{{.*}}OnlyArrayLiteral.init(arrayLiteral:)
func onlyArrayLiteral() -> OnlyArrayLiteral { [1, 2, 3] }

// The borrowing initializer and the storage for its span are available
// wherever Span is.
// CHECK-LABEL: func_decl{{.*}}"spanLiteral()"
// CHECK: array_expr{{.*}}initializer="Swift.(file).Span extension.init(arrayLiteralElements:)
func spanLiteral() {
  let span: Span<Int> = [1, 2, 3]
  _ = span
}

// 'async' elements still fall back from the consuming initializer.
// CHECK-LABEL: func_decl{{.*}}"asyncSetLiteral()"
// CHECK: array_expr{{.*}}initializer="Swift.(file).Set extension.init(arrayLiteral:)
func asyncInt() async -> Int { 1 }
func asyncSetLiteral() async -> Set<Int> { [await asyncInt(), 2] }


// Dictionary literals likewise use Dictionary's consuming initializer, which
// is available everywhere.
// CHECK-LABEL: func_decl{{.*}}"dictionaryLiteral()"
// CHECK: dictionary_expr{{.*}}initializer="Swift.(file).Dictionary extension.init(dictionaryLiteralCapacity:initializingByAppendingWith:)
func dictionaryLiteral() -> [String: Int] { ["a": 1, "b": 2] }

struct OnlyDictionaryLiteral: ExpressibleByDictionaryLiteral {
  init(dictionaryLiteral elements: (String, Int)...) { }
}

// CHECK-LABEL: func_decl{{.*}}"onlyDictionaryLiteral()"
// CHECK: dictionary_expr{{.*}}initializer="{{.*}}OnlyDictionaryLiteral.init(dictionaryLiteral:)
func onlyDictionaryLiteral() -> OnlyDictionaryLiteral { ["a": 1] }

// CHECK-LABEL: func_decl{{.*}}"asyncDictionaryLiteral()"
// CHECK: dictionary_expr{{.*}}initializer="Swift.(file).Dictionary extension.init(dictionaryLiteral:)
func asyncDictionaryLiteral() async -> [String: Int] {
  ["a": await asyncInt(), "b": 2]
}
