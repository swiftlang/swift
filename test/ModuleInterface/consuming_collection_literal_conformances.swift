// RUN: %empty-directory(%t)
// RUN: %target-swift-emit-module-interface(%t/Library.swiftinterface) %s -module-name Library -enable-experimental-feature OnceFunctions -enable-experimental-feature CollectionLiteralsWithOwnership
// RUN: %target-swift-typecheck-module-from-interface(%t/Library.swiftinterface) -module-name Library
// RUN: %FileCheck %s --implicit-check-not '$Reparenting' < %t/Library.swiftinterface

// REQUIRES: swift_feature_OnceFunctions
// REQUIRES: swift_feature_CollectionLiteralsWithOwnership

// Types that conform to the consuming collection literal protocols, in a
// library that doesn't enable reparenting, are printed without a
// '$Reparenting' guard, so that the declarations that use them can find them.

// CHECK: public struct Bag : Swift::ExpressibleByConsumingArrayLiteral
@available(SwiftStdlib 6.6, *)
public struct Bag: ExpressibleByConsumingArrayLiteral {
  public var count = 0

  public init<E: Error>(
    arrayLiteralCapacity capacity: Int,
    initializingByAppendingWith initializer: @once (
      _ append: (consuming Int) -> Void
    ) throws(E) -> Void
  ) throws(E) {
    try initializer { _ in count += 1 }
  }
}

// CHECK: public struct Table : Swift::ExpressibleByConsumingDictionaryLiteral
@available(SwiftStdlib 6.6, *)
public struct Table: ExpressibleByConsumingDictionaryLiteral {
  public var count = 0

  public init<E: Error>(
    dictionaryLiteralCapacity capacity: Int,
    initializingByAppendingWith initializer: @once (
      _ append: (consuming String, consuming Int) -> Void
    ) throws(E) -> Void
  ) throws(E) {
    try initializer { _, _ in count += 1 }
  }
}

// CHECK: public func makeBag() -> Library::Bag
@available(SwiftStdlib 6.6, *)
public func makeBag() -> Bag { [1, 2, 3] }

// CHECK: public func makeTable() -> Library::Table
@available(SwiftStdlib 6.6, *)
public func makeTable() -> Table { ["a": 1] }

// CHECK: @inlinable public func inlinableBag() -> Library::Bag
@available(SwiftStdlib 6.6, *)
@inlinable public func inlinableBag() -> Bag { [1, 2] }

// CHECK: public func useConsuming<T>(_: T.Type) where T : Swift::ExpressibleByConsumingDictionaryLiteral
@available(SwiftStdlib 6.6, *)
public func useConsuming<T: ExpressibleByConsumingDictionaryLiteral>(_: T.Type) { }
