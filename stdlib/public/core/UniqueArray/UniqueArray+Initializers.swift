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

extension UniqueArray where Element: ~Copyable {
  /// Initializes a new unique array with no elements.
  @export(implementation)
  public init() {
    _storage = .init(capacity: 0)
  }
  
  /// Initializes a new unique array with the specified capacity and no elements.
  @export(implementation)
  public init(capacity: Int) {
    _storage = .init(capacity: capacity)
  }

  /// Initializes a new unique array with the specified capacity and no elements.
  @export(implementation)
  public init(minimumCapacity: Int) {
    self.init(capacity: minimumCapacity)
  }
}

extension UniqueArray where Element: ~Copyable {
  /// Creates a new array with the specified capacity, directly initializing
  /// its storage using an output span.
  ///
  /// - Parameters:
  ///   - capacity: The storage capacity of the new array.
  ///   - body: A callback that gets called at most once to directly
  ///       populate newly reserved storage within the array. The function
  ///       is allowed to add fewer than `capacity` items. The array is
  ///       initialized with however many items the callback adds to the
  ///       output span before it returns (or before it throws an error).
  @export(implementation)
  public init<E: Error>(
    capacity: Int,
    initializingWith body: (inout OutputSpan<Element>) throws(E) -> Void
  ) throws(E) {
    self.init(capacity: capacity)
    try edit(body)
  }
}

extension UniqueArray where Element: Copyable {
  /// Creates a new array containing the specified number of a single,
  /// repeated value.
  ///
  /// - Parameters:
  ///   - repeatedValue: The element to repeat.
  ///   - count: The number of times to repeat the value passed in the
  ///     `repeating` parameter. `count` must be zero or greater.
  ///
  /// - Complexity: O(`count`)
  @export(implementation)
  public init(repeating repeatedValue: Element, count: Int) {
    self.init(consuming: _RigidArray(repeating: repeatedValue, count: count))
  }
}

extension UniqueArray where Element: ~Copyable {
  /// Creates a new unique array taking over the storage of the specified
  /// rigid array instance, consuming it in the process.
  ///
  /// - Complexity: O(1)
  @export(implementation)
  internal init(consuming storage: consuming _RigidArray<Element>) {
    self._storage = storage
  }
}

extension UniqueArray where Element: Copyable {
  /// Creates a new array with the specified initial capacity, holding a copy
  /// of the contents of a given sequence.
  ///
  /// - Parameters:
  ///   - capacity: The storage capacity of the new array, or nil to allocate
  ///      just enough capacity to store the contents.
  ///   - contents: The sequence whose contents to copy into the new array.
  @export(implementation)
  public init(
    capacity: Int? = nil,
    copying contents: some Sequence<Element>
  ) {
    self.init(capacity: capacity ?? 0)
    self.append(copying: contents)
  }

  /// Creates a new array with the specified capacity, holding a copy
  /// of the contents of the given span.
  ///
  /// - Parameters:
  ///   - capacity: The storage capacity of the new array, or nil to allocate
  ///      just enough capacity to store the contents of the span.
  ///   - span: The span whose contents to copy into the new array.
  ///      The span must not contain more than `capacity` elements.
  @export(implementation)
  public init(
    capacity: Int? = nil,
    copying span: Span<Element>
  ) {
    self.init(capacity: capacity ?? span.count)
    self.append(copying: span)
  }
}

@available(SwiftStdlib 6.6, *)
extension UniqueArray: ExpressibleByConsumingArrayLiteral
  where Element: ~Copyable { }

// The initializer is emitted into clients and only uses existing APIs, so it
// is available to array literals in code that deploys to earlier releases.
extension UniqueArray where Element: ~Copyable {
  @export(implementation)
  public init<E: Error>(
    arrayLiteralCapacity capacity: Int,
    initializingByAppendingWith initializer: @once (
      _ append: (consuming Element) -> Void
    ) throws(E) -> Void
  ) throws(E) {
    // The initializer is '@once', so call it directly rather than from
    // within another closure.
    self.init(capacity: capacity)
    try initializer { element in
      self.append(element)
    }
  }
}
