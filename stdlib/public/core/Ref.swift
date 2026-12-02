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

/// A safe reference allowing in-place reads to a shared value.
@available(SwiftStdlib 6.2, *)
@backDeployed(before: SwiftStdlib 6.4)
@frozen
public struct Ref<Value: ~Copyable>: Copyable, ~Escapable {
  @usableFromInline
  let builtin: Builtin.Borrow<Value>

  /// Initializes an instance of `Ref` with the given borrowed value. This
  /// creates a constant reference to that value preventing writes on the 
  /// original value while this reference is still active.
  @export(implementation)
  @_lifetime(borrow value)
  @_transparent
  public init(_ value: borrowing Value) {
    builtin = Builtin.makeBorrow(value)
  }

  /// Unsafely initializes an instance of `Ref` using the given
  /// 'unsafeAddress' as the reference based on the borrowed lifetime of the
  /// given 'owner' argument.
  ///
  /// - Parameter pointer: The address to use to reference an instance of
  ///                            type `Value`.
  /// - Parameter owner: The owning instance that this `Ref` instance's
  ///                    lifetime is based on.
  @unsafe
  @export(implementation)
  @_lifetime(borrow owner)
  @_transparent
  public init<Owner: ~Copyable & ~Escapable>(
    unsafeAddress pointer: UnsafePointer<Value>,
    borrowing owner: borrowing Owner
  ) {
    builtin = unsafe Builtin.makeBorrow(pointer.pointee)
  }
}

@available(SwiftStdlib 6.2, *)
extension Ref: @unchecked Sendable where Value: Sendable & ~Copyable {}

@available(SwiftStdlib 6.2, *)
extension Ref: BitwiseCopyable {}

@available(SwiftStdlib 6.2, *)
extension Ref where Value: ~Copyable {
  /// Dereferences the constant reference allowing for in-place reads to the
  /// underlying value.
  @export(implementation)
  @_transparent
  public var value: Value {
    borrow {
      Builtin.dereferenceBorrow(builtin)
    }
  }
}

@available(SwiftStdlib 6.5, *)
extension Ref: Equatable where Value: Equatable & ~Copyable {}

@available(SwiftStdlib 6.5, *)
extension Ref: Hashable where Value: Hashable & ~Copyable {}

@available(SwiftStdlib 6.2, *)
extension Ref where Value: Equatable & ~Copyable {
  /// Returns a Boolean value indicating whether two references refer to equal
  /// values.
  ///
  /// `==` compares the referenced values, not where they are stored. Two
  /// references to different values are equal when the values are equal:
  ///
  ///     let number1 = 1
  ///     let anotherNumber1 = 1
  ///     Ref(number1) == Ref(anotherNumber1) // true
  ///
  /// - Parameters:
  ///   - lhs: A reference to compare.
  ///   - rhs: Another reference to compare.
  @export(implementation)
  public static func ==(lhs: borrowing Self, rhs: borrowing Self) -> Bool {
    lhs.value == rhs.value
  }
}

@available(SwiftStdlib 6.2, *)
extension Ref where Value: Hashable & ~Copyable {
  /// Hashes the referenced value by feeding it into the given hasher.
  ///
  /// - Parameter hasher: The hasher to use when combining the referenced
  ///   value.
  @export(implementation)
  public func hash(into hasher: inout Hasher) {
    self.value.hash(into: &hasher)
  }
}
