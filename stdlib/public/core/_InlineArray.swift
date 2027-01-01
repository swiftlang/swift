//===----------------------------------------------------------------------===//
//
// This source file is part of the Swift.org open source project
//
// Copyright (c) 2024 - 2025 Apple Inc. and the Swift project authors
// Licensed under Apache License v2.0 with Runtime Library Exception
//
// See https://swift.org/LICENSE.txt for license information
// See https://swift.org/CONTRIBUTORS.txt for the list of Swift project authors
//
//===----------------------------------------------------------------------===//

/// Internal implementation of InlineArray
@safe
@_addressableForDependencies
internal struct _InlineArray<let count: Int, Element: ~Copyable>: ~Copyable {
  @usableFromInline
  internal var _storage: Builtin.FixedArray<count, Element>
}

extension _InlineArray: Copyable where Element: Copyable {}

extension _InlineArray: BitwiseCopyable where Element: BitwiseCopyable {}

extension _InlineArray: @unchecked Sendable where Element: Sendable & ~Copyable {}

//===----------------------------------------------------------------------===//
// MARK: - Address & Buffer
//===----------------------------------------------------------------------===//

extension _InlineArray where Element: ~Copyable {
  /// Returns a pointer to the first element in the array.
  @export(implementation)
  @_transparent
  internal var _address: UnsafePointer<Element> {
#if $AddressOfProperty2
    unsafe UnsafePointer<Element>(Builtin.unprotectedAddressOfBorrow(_storage))
#else
    unsafe UnsafePointer<Element>(Builtin.unprotectedAddressOfBorrow(self))
#endif
  }

  /// Returns a buffer pointer over the entire array.
  @export(implementation)
  @_transparent
  internal var _buffer: UnsafeBufferPointer<Element> {
    unsafe UnsafeBufferPointer<Element>(start: _address, count: count)
  }

  /// Returns a pointer to the first element in the array while performing stack
  /// checking.
  ///
  /// Use this when the value of the pointer could potentially be directly used
  /// by users (e.g. through the use of span or the unchecked subscript).
  @export(implementation)
  @_transparent
  internal var _protectedAddress: UnsafePointer<Element> {
#if $AddressOfProperty2
    unsafe UnsafePointer<Element>(Builtin.addressOfBorrow(_storage))
#else
    unsafe UnsafePointer<Element>(Builtin.addressOfBorrow(self))
#endif
  }

  /// Returns a buffer pointer over the entire array while performing stack
  /// checking.
  ///
  /// Use this when the value of the pointer could potentially be directly used
  /// by users (e.g. through the use of span or the unchecked subscript).
  @export(implementation)
  @_transparent
  internal var _protectedBuffer: UnsafeBufferPointer<Element> {
    unsafe UnsafeBufferPointer<Element>(start: _protectedAddress, count: count)
  }

  /// Returns a mutable pointer to the first element in the array.
  @export(implementation)
  @_transparent
  internal var _mutableAddress: UnsafeMutablePointer<Element> {
    mutating get {
#if $AddressOfProperty2
      unsafe UnsafeMutablePointer<Element>(Builtin.unprotectedAddressOf(&_storage))
#else
      unsafe UnsafeMutablePointer<Element>(Builtin.unprotectedAddressOf(&self))
#endif
    }
  }

  /// Returns a mutable buffer pointer over the entire array.
  @export(implementation)
  @_transparent
  internal var _mutableBuffer: UnsafeMutableBufferPointer<Element> {
    mutating get {
      unsafe UnsafeMutableBufferPointer<Element>(
        start: _mutableAddress,
        count: count
      )
    }
  }

  /// Returns a mutable pointer to the first element in the array while
  /// performing stack checking.
  ///
  /// Use this when the value of the pointer could potentially be directly used
  /// by users (e.g. through the use of span or the unchecked subscript).
  @export(implementation)
  @_transparent
  internal var _protectedMutableAddress: UnsafeMutablePointer<Element> {
    mutating get {
#if $AddressOfProperty2
      unsafe UnsafeMutablePointer<Element>(Builtin.addressof(&_storage))
#else
      unsafe UnsafeMutablePointer<Element>(Builtin.addressof(&self))
#endif
    }
  }

  /// Returns a mutable buffer pointer over the entire array while performing
  /// stack checking.
  ///
  /// Use this when the value of the pointer could potentially be directly used
  /// by users (e.g. through the use of span or the unchecked subscript).
  @export(implementation)
  @_transparent
  internal var _protectedMutableBuffer: UnsafeMutableBufferPointer<Element> {
    mutating get {
      unsafe UnsafeMutableBufferPointer<Element>(
        start: _protectedMutableAddress,
        count: count
      )
    }
  }

  /// Converts the given raw pointer, which points at an uninitialized array
  /// instance, to a mutable buffer suitable for initialization.
  @unsafe
  @export(implementation)
  @_transparent
  internal static func _initializationBuffer(
    start: Builtin.RawPointer
  ) -> UnsafeMutableBufferPointer<Element> {
    unsafe UnsafeMutableBufferPointer<Element>(
      start: UnsafeMutablePointer<Element>(start),
      count: count
    )
  }
}

//===----------------------------------------------------------------------===//
// MARK: - Initialization APIs
//===----------------------------------------------------------------------===//

extension _InlineArray where Element: ~Copyable {
  /// Initializes every element in this array, by calling the given closure
  /// with each index.
  ///
  /// This will call the closure `count` times, where `count` is the static
  /// count of the array, to initialize every element by passing the closure
  /// the index of the current element being initialized.
  ///
  ///     _InlineArray<4, Int> { 1 << $0 }  //-> [1, 2, 4, 8]
  ///
  /// The closure is allowed to throw an error at any point during
  /// initialization at which point the array will stop initialization,
  /// deinitialize every currently initialized element, and throw the given
  /// error back out to the caller.
  ///
  /// - Parameter body: A closure that returns an owned `Element` to emplace at
  ///   the passed in index.
  @export(implementation)
  internal init<E: Error>(_ body: (Index) throws(E) -> Element) throws(E) {
    _storage = try Builtin.emplace { (rawPtr) throws(E) -> () in
      let buffer = unsafe Self._initializationBuffer(start: rawPtr)

      for i in 0 ..< count {
        do throws(E) {
          // `i` comes from `0 ..< count` so it's in bounds and doesn't need
          // a stack-protection guard.
          try unsafe buffer._unprotectedInitializeElement(at: i, to: body(i))
        } catch {
          // The closure threw an error. We need to deinitialize every element
          // we've initialized up to this point.
          for j in 0 ..< i {
            unsafe buffer._unprotectedDeinitializeElement(at: j)
          }

          // Throw the error we were given back out to the caller.
          throw error
        }
      }
    }
  }

  /// Initializes every element in this array, by calling the given closure
  /// with each preceding element.
  ///
  /// This will call the closure `count - 1` times, where `count` is the static
  /// count of the array, to initialize every element by passing the closure an
  /// immutable borrow reference to the preceding element.
  ///
  ///     _InlineArray<4, Int>(first: 1) { $0 << 1 }  //-> [1, 2, 4, 8]
  ///
  /// The closure is allowed to throw an error at any point during
  /// initialization at which point the array will stop initialization,
  /// deinitialize every currently initialized element, and throw the given
  /// error back out to the caller.
  ///
  /// - Parameters:
  ///   - first: The first value to emplace into the array.
  ///   - next: A closure that takes an immutable borrow reference to the
  ///     preceding element, and returns an owned `Element` instance to emplace
  ///     into the array.
  @export(implementation)
  internal init<E: Error>(
    first: consuming Element,
    next: (borrowing Element) throws(E) -> Element
  ) throws(E) {
    // FIXME: We should be able to mark 'Builtin.emplace' as '@once' or something
    //        to give the compiler enough information to know we will only run
    //        it once so it can consume the capture. For now, we use an optional
    //        and take the underlying value within the closure.
    var o: Element? = first

    _storage = try Builtin.emplace { (rawPtr) throws(E) -> () in
      let buffer = unsafe Self._initializationBuffer(start: rawPtr)

      guard Self.count > 0 else {
        return
      }

      // `count > 0` was just checked, so index 0 is in bounds and doesn't need
      // a stack-protection guard.
      unsafe buffer._unprotectedInitializeElement(
        at: 0,
        to: o.take()._unsafelyUnwrappedUnchecked
      )

      for i in 1 ..< count {
        do throws(E) {
          // `i` comes from `1 ..< count` so it's in bounds and doesn't need
          // a stack-protection guard.
          try unsafe buffer._unprotectedInitializeElement(at: i, to: next(buffer[i &- 1]))
        } catch {
          // The closure threw an error. We need to deinitialize every element
          // we've initialized up to this point.
          for j in 0 ..< i {
            unsafe buffer._unprotectedDeinitializeElement(at: j)
          }

          // Throw the error we were given back out to the caller.
          throw error
        }
      }
    }
  }

  @export(implementation)
  internal init<E: Error>(
    initializingWith initializer: (inout OutputSpan<Element>) throws(E) -> Void
  ) throws(E) {
    _storage = try Builtin.emplace { (rawPtr) throws(E) -> () in
      let buffer = unsafe Self._initializationBuffer(start: rawPtr)
      _internalInvariant(Self.count == buffer.count)
      var output = unsafe OutputSpan(buffer: buffer, initializedCount: 0)
      // no need to finalize in a `defer` block, since throwing will cause
      // changes to be deinitialized when the output span is deinited.
      try initializer(&output)
      let initialized = unsafe output.finalize(for: buffer)
      _precondition(count == initialized, "_InlineArray initialization underflow")
    }
  }
}

extension _InlineArray where Element: ~Copyable {
  /// Creates an inline array from the elements of an array literal.
  ///
  /// - Precondition: `capacity` must be the number of elements in the array
  ///   type, and `initializer` must call `append` exactly that many times.
  @export(implementation)
  internal init<E: Error>(
    arrayLiteralCapacity capacity: Int,
    initializingByAppendingWith initializer: @once (
      _ append: (consuming Element) -> Void
    ) throws(E) -> Void
  ) throws(E) {
    _precondition(capacity == count,
                  "Array literal size doesn't match the _InlineArray size.")
    _storage = try Builtin.emplace { (rawPtr) throws(E) -> () in
      let buffer = unsafe Self._initializationBuffer(start: rawPtr)
      var output = unsafe OutputSpan(buffer: buffer, initializedCount: 0)
      // If 'initializer' throws, the output span deinitializes the elements
      // appended so far.
      try initializer { element in
        output.append(element)
      }
      let initialized = unsafe output.finalize(for: buffer)
      _precondition(count == initialized,
                    "Not enough elements in array literal.")
    }
  }
}

// Array literals of _InlineArray types don't use this conformance; the
// compiler initializes their storage directly.
@available(SwiftStdlib 6.6, *)
extension _InlineArray: ExpressibleByConsumingArrayLiteral
  where Element: ~Copyable {}

extension _InlineArray where Element: Copyable {
  /// Initializes every element in this array to a copy of the given value.
  ///
  /// - Parameter value: The instance to initialize this array with.
  @export(implementation)
  internal init(repeating value: Element) {
    _storage = Builtin.emplace {
      let buffer = unsafe Self._initializationBuffer(start: $0)

      unsafe buffer.initialize(repeating: value)
    }
  }
}

//===----------------------------------------------------------------------===//
// MARK: - Collection APIs
//===----------------------------------------------------------------------===//

extension _InlineArray where Element: ~Copyable {
  /// The type of the array's elements.
  internal typealias Element = Element

  /// A type that represents a position in the array.
  ///
  /// Valid indices consist of the position of every element and a
  /// "past the end" position that's not valid for use as a subscript
  /// argument.
  internal typealias Index = Int

  /// The number of elements in the array.
  ///
  /// - Complexity: O(1)
  @export(implementation)
  @_semantics("fixed_storage.get_count")
  @inline(__always)
  internal var count: Int {
    count
  }

  /// A Boolean value indicating whether the array is empty.
  ///
  /// - Complexity: O(1)
  @export(implementation)
  @_transparent
  internal var isEmpty: Bool {
    count == 0
  }

  /// The position of the first element in a nonempty array.
  ///
  /// If the array is empty, `startIndex` is equal to `endIndex`.
  ///
  /// - Complexity: O(1)
  @export(implementation)
  @_transparent
  internal var startIndex: Index {
    0
  }

  /// The array's "past the end" position---that is, the position one greater
  /// than the last valid subscript argument.
  ///
  /// If the array is empty, `endIndex` is equal to `startIndex`.
  ///
  /// - Complexity: O(1)
  @export(implementation)
  @_transparent
  internal var endIndex: Index {
    count
  }

  /// The indices that are valid for subscripting the array, in ascending order.
  ///
  /// - Complexity: O(1)
  @export(implementation)
  @_transparent
  internal var indices: Range<Index> {
    unsafe Range(_uncheckedBounds: (0, count))
  }

  /// Returns the position immediately after the given index.
  ///
  /// - Parameter i: A valid index of the array. `i` must be less than
  ///   `endIndex`.
  /// - Returns: The index immediately after `i`.
  ///
  /// - Complexity: O(1)
  @export(implementation)
  @_transparent
  internal borrowing func index(after i: Index) -> Index {
    i &+ 1
  }

  /// Returns the position immediately before the given index.
  ///
  /// - Parameter i: A valid index of the array. `i` must be greater than
  ///   `startIndex`.
  /// - Returns: The index value immediately before `i`.
  ///
  /// - Complexity: O(1)
  @export(implementation)
  @_transparent
  internal borrowing func index(before i: Index) -> Index {
    i &- 1
  }

  @export(implementation)
  @_semantics("fixed_storage.check_index")
  @inline(__always)
  internal func _checkIndex(_ i: Index) {
    _precondition(indices.contains(i), "Index out of bounds")
  }

  /// Accesses the element at the specified position.
  ///
  /// - Parameter i: The position of the element to access. `i` must be a valid
  ///   index of the array that is not equal to the `endIndex` property.
  ///
  /// - Complexity: O(1)
  @_addressableSelf
  @export(implementation)
  internal subscript(_ i: Index) -> Element {
    @_transparent
    // Needed because the compiler cannot verify on its own that this `pointee`
    // deref lifetime depends on self.
    @_unsafeSelfDependentResult
    borrow {
      _checkIndex(i)
      let p: UnsafePointer<Element>
      if _isFastAssertConfiguration() {
        // Use protected project when -Ounchecked
        unsafe p = _address.project(i)
      } else {
        unsafe p = _address.unprotectedProject(i)
      }
      return unsafe p.pointee
    }

    @_transparent
    // see the borrow accessor above
    @_unsafeSelfDependentResult
    mutate {
      _checkIndex(i)
      let p: UnsafeMutablePointer<Element>
      if _isFastAssertConfiguration() {
        // Use protected project when -Ounchecked
        unsafe p = _mutableAddress.project(i)
      } else {
        unsafe p = _mutableAddress.unprotectedProject(i)
      }
      return unsafe &p.pointee
    }
  }

  /// Accesses the element at the specified position.
  ///
  /// - Warning: This subscript trades safety for performance. Using an invalid
  ///   index results in undefined behavior.
  ///
  /// - Parameter i: The position of the element to access. `i` must be a valid
  ///   index of the array that is not equal to the `endIndex` property.
  ///
  /// - Complexity: O(1)
  @_addressableSelf
  @export(implementation)
  @unsafe
  internal subscript(unchecked i: Index) -> Element {
    @_transparent
    @_unsafeSelfDependentResult
    borrow {
      unsafe _protectedAddress.project(i).pointee
    }

    @_transparent
    @_unsafeSelfDependentResult
    mutate {
      unsafe &_protectedMutableAddress.project(i).pointee
    }
  }
}

//===----------------------------------------------------------------------===//
// MARK: - MutableCollection APIs
//===----------------------------------------------------------------------===//

extension _InlineArray where Element: ~Copyable {
  /// Exchanges the values at the specified indices of the array.
  ///
  /// Both parameters must be valid indices of the array and not equal to
  /// `endIndex`. Passing the same index as both `i` and `j` has no effect.
  ///
  /// - Parameters:
  ///   - i: The index of the first value to swap.
  ///   - j: The index of the second value to swap.
  ///
  /// - Complexity: O(1)
  @export(implementation)
  internal mutating func swapAt(
    _ i: Index,
    _ j: Index
  ) {
    guard i != j else {
      return
    }

    _checkIndex(i)
    _checkIndex(j)

    let ithElement = unsafe _mutableBuffer.moveElement(from: i)
    let jthElement = unsafe _mutableBuffer.moveElement(from: j)
    unsafe _mutableBuffer.initializeElement(at: i, to: jthElement)
    unsafe _mutableBuffer.initializeElement(at: j, to: ithElement)
  }
}

//===----------------------------------------------------------------------===//
// MARK: - Span APIs
//===----------------------------------------------------------------------===//

extension _InlineArray where Element: ~Copyable {
  /// A span over the elements of this array.
  ///
  /// - Returns: A `Span` over the elements of this array.
  ///
  /// - Complexity: O(1)
  @export(implementation)
  internal var span: Span<Element> {
    @_lifetime(borrow self)
    @_transparent
    borrowing get {
      guard count > 0 else {
        let span = Span<Element>()
        return unsafe _overrideLifetime(span, borrowing: self)
      }
      let span = unsafe Span(_unchecked: _protectedAddress, count: count)
      return unsafe _overrideLifetime(span, borrowing: self)
    }
  }

  /// A mutable span over the elements of this array.
  ///
  /// - Returns: A `MutableSpan` over the elements of this array.
  ///
  /// - Complexity: O(1)
  @export(implementation)
  internal var mutableSpan: MutableSpan<Element> {
    @_lifetime(&self)
    @_transparent
    mutating get {
      guard count > 0 else {
        let span = MutableSpan<Element>()
        return unsafe _overrideLifetime(span, mutating: &self)
      }
      let span = unsafe MutableSpan(
        _unchecked: _protectedMutableAddress,
        count: count
      )
      return unsafe _overrideLifetime(span, mutating: &self)
    }
  }
}

//===----------------------------------------------------------------------===//
// MARK: - Iterable & Other Conformances
//===----------------------------------------------------------------------===//

extension _InlineArray: Iterable where Element: ~Copyable {
  @available(SwiftStdlib 6.4, *)
  internal typealias BorrowingIterator = Span<Element>.BorrowingIterator

  internal typealias Failure = Never

  @export(implementation)
  internal var underestimatedCount: Int {
    self.count
  }

  @available(SwiftStdlib 6.4, *)
  @export(implementation)
  @_lifetime(borrow self)
  internal func makeBorrowingIterator() -> BorrowingIterator {
    Span.BorrowingIterator(self.span)
  }
}

extension _InlineArray: ConvertibleToBytes
  where Element: ConvertibleToBytes {}
extension _InlineArray: ConvertibleFromBytes
  where Element: ConvertibleFromBytes {}

extension _InlineArray: Equatable where Element: ~Copyable & Equatable { }

extension _InlineArray: Hashable where Element: ~Copyable & Hashable { }

// _Implementations_ for Equatable and Hashable are defined in a separate
// extension just as in InlineArray to maintain parity for ease of editing.
extension _InlineArray where Element: ~Copyable & Equatable {
  /// Returns a Boolean value indicating whether two inline arrays contain
  /// the same elements in the same order.
  ///
  /// You can use the equal-to operator (`==`) to compare two inline
  /// arrays when the element type is `Equatable`.
  ///
  /// - Parameters:
  ///   - lhs: An array to compare.
  ///   - rhs: Another array to compare.
  @export(implementation)
  internal static func ==(lhs: borrowing Self, rhs: borrowing Self) -> Bool {
    lhs.span._elementsEqual(to: rhs.span)
  }
}

extension _InlineArray where Element: ~Copyable & Hashable {
  @export(implementation)
  internal func hash(into hasher: inout Hasher) {
    span._hashContents(into: &hasher)
  }
}
