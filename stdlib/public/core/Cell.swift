//===----------------------------------------------------------------------===//
//
// This source file is part of the Swift Atomics open source project
//
// Copyright (c) 2026 Apple Inc. and the Swift project authors
// Licensed under Apache License v2.0 with Runtime Library Exception
//
// See https://swift.org/LICENSE.txt for license information
// See https://swift.org/CONTRIBUTORS.txt for the list of Swift project authors
//
//===----------------------------------------------------------------------===//

@available(SwiftStdlib 5.0, *)
@backDeployed(before: SwiftStdlib 6.5)
@frozen
@_rawLayout(like: Value, movesAsLike)
public struct Cell<Value: ~Copyable>: ~Copyable {
  @export(implementation)
  @_transparent
  internal var _address: UnsafeMutablePointer<Value> {
    unsafe UnsafeMutablePointer<Value>(_rawAddress)
  }

  @export(implementation)
  @_transparent
  internal var _rawAddress: Builtin.RawPointer {
    Builtin.addressOfRawLayout(self)
  }

  @export(implementation)
  @_transparent
  public init(_ initialValue: consuming Value) {
    unsafe _address.initialize(to: initialValue)
  }

  @export(implementation)
  deinit {
    unsafe _address.deinitialize(count: 1)
  }
}

/// An alias for `Cell` with a proposed new name.
@available(SwiftStdlib 5.0, *)
public typealias MutableCell<Element: ~Copyable> = Cell<Element>

extension Cell where Value: ~Copyable {
  @export(implementation)
  @_transparent
  public func withUnsafeMutablePointer<Result: ~Copyable, E>(
    _ body: (UnsafeMutablePointer<Value>) throws(E) -> Result
  ) throws(E) -> Result {
    unsafe try body(_address)
  }

  @discardableResult
  @export(implementation)
  @_transparent
  public func replace(with newValue: consuming Value) -> Value {
    unsafe exchange(&_address.pointee, with: newValue)
  }

  @export(implementation)
  public func set(_ newValue: consuming Value) {
    replace(with: newValue)
  }
}

extension Cell where Value: ~Copyable {
  /// Unsafely accesses the value within the cell through a borrow.
  ///
  /// This is unsafe because while borrows are outstanding, mutating the value
  /// within the cell is formally disallowed under the Law of Exclusivity.
  @unsafe
  @export(implementation)
  public var unsafeBorrow: Value {
    @_transparent
    @_unsafeSelfDependentResult
    borrow {
      unsafe _address.pointee
    }

    @_transparent
    @_unsafeSelfDependentResult
    nonmutating mutate {
      unsafe &_address.pointee
    }
  }
}

extension Cell where Value: Copyable {
  @export(implementation)
  @_transparent
  public var value: Value {
    get {
      unsafe _address.pointee
    }

    nonmutating set {
      set(newValue)
    }
  }
}

@available(SwiftStdlib 6.2, *)
extension MutableRef where Value: ~Copyable {
  /// Converts this exclusive reference into a shared reference to a cell
  /// containing the referenced value.
  ///
  /// This is safe because the mutable reference guarantees exclusive access
  /// to the value. Consuming it gives up that exclusivity in exchange for
  /// shared access through `Cell`, which permits mutation through any copy
  /// of the resulting reference.
  @export(implementation)
  @_lifetime(copy self)
  @_transparent
  public consuming func cell() -> Ref<Cell<Value>> {
    let ref = unsafe Ref(
      unsafeAddress: UnsafeRawPointer(pointer)
        .assumingMemoryBound(to: Cell<Value>.self),
      borrowing: ()
    )
    return unsafe _overrideLifetime(ref, copying: self)
  }
}

@available(SwiftCompatibilitySpan 5.0, *)
extension MutableSpan where Element: ~Copyable {
  /// Converts this exclusive span into a shared span of cells containing its
  /// elements.
  ///
  /// This is safe because the mutable span guarantees exclusive access to its
  /// elements. Consuming it gives up that exclusivity in exchange for shared
  /// access through `Cell`, which permits mutation through any copy of the
  /// resulting span.
  @export(implementation)
  @_lifetime(copy self)
  public consuming func cells() -> Span<Cell<Element>> {
    let span = unsafe Span<Cell<Element>>(_unchecked: _pointer, count: _count)
    return unsafe _overrideLifetime(span, copying: self)
  }
}
