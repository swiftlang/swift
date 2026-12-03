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
public struct ConstCell<Value: ~Copyable>: ~Copyable {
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

extension ConstCell where Value: ~Copyable {
  @export(implementation)
  @_transparent
  public func withUnsafePointer<Result: ~Copyable, E>(
    _ body: (UnsafePointer<Value>) throws(E) -> Result
  ) throws(E) -> Result {
    unsafe try body(UnsafePointer(_address))
  }
}

extension ConstCell where Value: ~Copyable {
  /// Unsafely accesses the value within the cell through a borrow.
  ///
  /// This is unsafe because the value may be mutated outside of Swift while
  /// borrows are outstanding, which is formally disallowed under the Law of
  /// Exclusivity.
  @unsafe
  @export(implementation)
  public var unsafeBorrow: Value {
    @_transparent
    @_unsafeSelfDependentResult
    borrow {
      unsafe _address.pointee
    }
  }
}

extension ConstCell where Value: Copyable {
  @export(implementation)
  @_transparent
  public var value: Value {
    unsafe _address.pointee
  }
}

@available(SwiftCompatibilitySpan 5.0, *)
extension Span where Element: ~Copyable {
  /// Views the elements of this span as constant cells.
  @export(implementation)
  @_lifetime(copy self)
  public func constCells() -> Span<ConstCell<Element>> {
    let span = unsafe Span<ConstCell<Element>>(
      _unchecked: _pointer, count: _count
    )
    return unsafe _overrideLifetime(span, copying: self)
  }
}

@available(SwiftStdlib 6.2, *)
extension Cell where Value: ~Copyable {
  /// Returns a shared, read-only reference to the value in this cell as a
  /// constant cell.
  @export(implementation)
  @_lifetime(borrow self)
  @_transparent
  public func constCell() -> Ref<ConstCell<Value>> {
    unsafe Ref(
      unsafeAddress: UnsafeRawPointer(_rawAddress)
        .assumingMemoryBound(to: ConstCell<Value>.self),
      borrowing: self
    )
  }
}

/// Returns the address of a value that is already borrowed in memory.
///
/// The returned pointer is only valid while the caller's borrow of `value`
/// remains active, and only if `value` was passed in memory rather than as a
/// temporary materialized for this call.
@unsafe
@export(implementation)
@_transparent
private func _addressOfBorrowedValue<T: ~Copyable>(
  _ value: borrowing T
) -> UnsafeRawPointer {
  UnsafeRawPointer(Builtin.addressOfBorrow(value))
}

@available(SwiftStdlib 6.2, *)
extension Ref where Value: ~Copyable {
  /// Returns a reference to the referenced value as a constant cell.
  ///
  /// The result depends on a borrow of this reference rather than on the
  /// referenced value, because a `Ref` may hold an inline copy of a small
  /// referent instead of a pointer to it.
  @export(implementation)
  @_addressableSelf
  @_lifetime(borrow self)
  @_transparent
  public func constCell() -> Ref<ConstCell<Value>> {
    unsafe Ref<ConstCell<Value>>(
      unsafeAddress: _addressOfBorrowedValue(value)
        .assumingMemoryBound(to: ConstCell<Value>.self),
      borrowing: self
    )
  }
}
