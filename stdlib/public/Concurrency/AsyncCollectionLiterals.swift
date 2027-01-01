//===----------------------------------------------------------------------===//
//
// This source file is part of the Swift.org open source project
//
// Copyright (c) 2026 Apple Inc. and the Swift project authors
// Licensed under Apache License v2.0 with Runtime Library Exception
//
// See https://swift.org/LICENSE.txt for license information
// See https://swift.org/CONTRIBUTORS.txt for the list of Swift project authors
//
//===----------------------------------------------------------------------===//

import Swift

/// A type that can be initialized by consuming the elements of an array
/// literal whose elements are evaluated asynchronously.
///
/// Array literals of a conforming type use the synchronous initializer of
/// `ExpressibleByConsumingArrayLiteral`, unless one of the elements is
/// `async`. See `ExpressibleByConsumingArrayLiteral` for more information.
@available(SwiftStdlib 6.6, *)
public protocol ExpressibleByAsyncConsumingArrayLiteral:
    ExpressibleByConsumingArrayLiteral, ~Copyable {
  /// Creates an instance formed by consuming the elements of an array literal
  /// one at a time.
  ///
  /// - Parameters:
  ///   - capacity: The number of elements in the array literal. The `append`
  ///     operation passed to the `initializer` will be called this many
  ///     times, unless interrupted by a thrown error (of type `E`) while
  ///     evaluating one of the elements.
  ///   - initializer: A function that evaluates the elements of the array
  ///     literal and passes them, in order, to the provided `append`
  ///     function.
  nonisolated(nonsending)
  init<E: Error>(
    arrayLiteralCapacity capacity: Int,
    asyncInitializingByAppendingWith initializer: nonisolated(nonsending) @once (
      _ append: (consuming Self.ArrayLiteralElement) -> Void
    ) async throws(E) -> Void
  ) async throws(E)
}

/// A type that can be initialized by consuming the key-value pairs of a
/// dictionary literal whose keys and values are evaluated asynchronously.
///
/// Dictionary literals of a conforming type use the synchronous initializer
/// of `ExpressibleByConsumingDictionaryLiteral`, unless one of the keys or
/// values is `async`. See `ExpressibleByConsumingDictionaryLiteral` for more
/// information.
@available(SwiftStdlib 6.6, *)
public protocol ExpressibleByAsyncConsumingDictionaryLiteral:
    ExpressibleByConsumingDictionaryLiteral, ~Copyable {
  /// Creates an instance formed by consuming the key-value pairs of a
  /// dictionary literal one at a time.
  ///
  /// - Parameters:
  ///   - capacity: The number of key-value pairs in the dictionary literal.
  ///     The `append` operation passed to the `initializer` will be called
  ///     this many times, unless interrupted by a thrown error (of type `E`)
  ///     while evaluating one of the keys or values.
  ///   - initializer: A function that evaluates the keys and values of the
  ///     dictionary literal and passes them, in order, to the provided
  ///     `append` function.
  nonisolated(nonsending)
  init<E: Error>(
    dictionaryLiteralCapacity capacity: Int,
    asyncInitializingByAppendingWith initializer: nonisolated(nonsending) @once (
      _ append: (consuming Self.Key, consuming Self.Value) -> Void
    ) async throws(E) -> Void
  ) async throws(E)
}

// MARK: - Standard library conformances

@available(SwiftStdlib 6.6, *)
extension UniqueArray: ExpressibleByAsyncConsumingArrayLiteral
  where Element: ~Copyable
{
  /// Creates an array from the elements of an array literal, which are
  /// evaluated asynchronously.
  @export(implementation)
  nonisolated(nonsending)
  public init<E: Error>(
    arrayLiteralCapacity capacity: Int,
    asyncInitializingByAppendingWith initializer: nonisolated(nonsending) @once (
      _ append: (consuming Element) -> Void
    ) async throws(E) -> Void
  ) async throws(E) {
    self.init(capacity: capacity)
    try await initializer { element in
      self.append(element)
    }
  }
}

@available(SwiftStdlib 6.6, *)
extension Set: ExpressibleByAsyncConsumingArrayLiteral {
  /// Creates a set from the elements of an array literal, which are
  /// evaluated asynchronously.
  ///
  /// - Note: If the array literal contains duplicate elements, only the
  ///   first occurrence is kept, and subsequent duplicates are ignored.
  @export(implementation)
  nonisolated(nonsending)
  public init<E: Error>(
    arrayLiteralCapacity capacity: Int,
    asyncInitializingByAppendingWith initializer: nonisolated(nonsending) @once (
      _ append: (consuming Element) -> Void
    ) async throws(E) -> Void
  ) async throws(E) {
    if capacity == 0 {
      self.init()
    } else {
      self.init(minimumCapacity: capacity)
    }
    try await initializer { element in
      self.insert(element)
    }
  }
}

// This initializer satisfies the requirement of
// `ExpressibleByAsyncConsumingArrayLiteral`, so that a SetAlgebra type whose
// array literal elements are its elements, e.g. an option set, can conform to
// that protocol with an empty extension.
@available(SwiftStdlib 5.1, *)
extension SetAlgebra where Element == ArrayLiteralElement {
  /// Creates a set from the elements of an array literal, which are
  /// evaluated asynchronously, by inserting each of them into an empty set.
  ///
  /// - Parameters:
  ///   - capacity: The number of elements in the array literal. This is
  ///     unused.
  ///   - initializer: A function that evaluates the elements of the array
  ///     literal and passes them, in order, to the provided `append`
  ///     function.
  @export(implementation)
  nonisolated(nonsending)
  public init<E: Error>(
    arrayLiteralCapacity capacity: Int,
    asyncInitializingByAppendingWith initializer: nonisolated(nonsending) @once (
      _ append: (consuming Element) -> Void
    ) async throws(E) -> Void
  ) async throws(E) {
    self.init()
    try await initializer { element in
      self.insert(element)
    }
  }
}

@available(SwiftStdlib 6.6, *)
extension Dictionary: ExpressibleByAsyncConsumingDictionaryLiteral {
  /// Creates a dictionary from the key-value pairs of a dictionary literal,
  /// which are evaluated asynchronously.
  ///
  /// - Precondition: The keys must be unique.
  @export(implementation)
  nonisolated(nonsending)
  public init<E: Error>(
    dictionaryLiteralCapacity capacity: Int,
    asyncInitializingByAppendingWith initializer: nonisolated(nonsending) @once (
      _ append: (consuming Key, consuming Value) -> Void
    ) async throws(E) -> Void
  ) async throws(E) {
    self.init(minimumCapacity: capacity)
    try await initializer { key, value in
      precondition(self.updateValue(value, forKey: key) == nil,
                   "Dictionary literal contains duplicate keys")
    }
  }
}

// This initializer satisfies the requirement of
// `ExpressibleByAsyncConsumingArrayLiteral` for the SIMD vector types.
@available(SwiftStdlib 5.1, *)
extension SIMD where ArrayLiteralElement == Scalar {
  /// Creates a vector from the elements of an array literal, which are
  /// evaluated asynchronously.
  ///
  /// - Precondition: `capacity` must be the number of elements in the vector
  ///   type, and `initializer` must call `append` exactly that many times.
  @export(implementation)
  nonisolated(nonsending)
  public init<E: Error>(
    arrayLiteralCapacity capacity: Int,
    asyncInitializingByAppendingWith initializer: nonisolated(nonsending) @once (
      _ append: (consuming Scalar) -> Void
    ) async throws(E) -> Void
  ) async throws(E) {
    precondition(capacity == Self.scalarCount,
                 "Array literal size doesn't match the vector size.")
    self.init()
    var index = 0
    try await initializer { scalar in
      precondition(index < Self.scalarCount,
                   "Too many elements in array literal.")
      self[index] = scalar
      index += 1
    }
    precondition(index == Self.scalarCount,
                 "Not enough elements in array literal.")
  }
}

@available(SwiftStdlib 6.6, *)
extension SIMD2: ExpressibleByAsyncConsumingArrayLiteral {}
@available(SwiftStdlib 6.6, *)
extension SIMD3: ExpressibleByAsyncConsumingArrayLiteral {}
@available(SwiftStdlib 6.6, *)
extension SIMD4: ExpressibleByAsyncConsumingArrayLiteral {}
@available(SwiftStdlib 6.6, *)
extension SIMD8: ExpressibleByAsyncConsumingArrayLiteral {}
@available(SwiftStdlib 6.6, *)
extension SIMD16: ExpressibleByAsyncConsumingArrayLiteral {}
@available(SwiftStdlib 6.6, *)
extension SIMD32: ExpressibleByAsyncConsumingArrayLiteral {}
@available(SwiftStdlib 6.6, *)
extension SIMD64: ExpressibleByAsyncConsumingArrayLiteral {}
@available(SwiftStdlib 6.6, *)
extension SIMDMask: ExpressibleByAsyncConsumingArrayLiteral {}

// Array literals of InlineArray types don't use this conformance. The compiler
// initializes their storage directly. It lets generic code over
// ExpressibleByAsyncConsumingArrayLiteral create inline arrays.
@available(SwiftStdlib 6.6, *)
extension InlineArray: ExpressibleByAsyncConsumingArrayLiteral
  where Element: ~Copyable
{
  /// Creates an inline array from the elements of an array literal, which
  /// are evaluated asynchronously.
  ///
  /// The elements are stored in a temporary heap allocation, because the
  /// array's own storage can't be initialized across a suspension point.
  ///
  /// - Precondition: `capacity` must be the number of elements in the array
  ///   type, and `initializer` must call `append` exactly that many times.
  @export(implementation)
  nonisolated(nonsending)
  public init<E: Error>(
    arrayLiteralCapacity capacity: Int,
    asyncInitializingByAppendingWith initializer: nonisolated(nonsending) @once (
      _ append: (consuming Element) -> Void
    ) async throws(E) -> Void
  ) async throws(E) {
    precondition(capacity == count,
                 "Array literal size doesn't match the InlineArray size.")
    let storage = UnsafeMutablePointer<Self>.allocate(capacity: 1)
    defer { unsafe storage.deallocate() }
    let elements = unsafe UnsafeMutableRawPointer(storage)
      .assumingMemoryBound(to: Element.self)
    var initialized = 0
    do throws(E) {
      try await initializer { element in
        precondition(initialized < count,
                     "Too many elements in array literal.")
        unsafe (elements + initialized).initialize(to: element)
        initialized += 1
      }
    } catch {
      unsafe elements.deinitialize(count: initialized)
      throw error
    }
    precondition(initialized == count,
                 "Not enough elements in array literal.")
    self = unsafe storage.move()
  }
}
