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

/// A safe mutable reference allowing in-place mutation to an exclusive value.
@available(SwiftStdlib 5.0, *)
@backDeployed(before: SwiftStdlib 6.4)
@frozen
@safe
public struct MutableRef<Value: ~Copyable>: ~Copyable, ~Escapable {
  @usableFromInline
  let pointer: UnsafeMutablePointer<Value>

  /// Initializes an instance of `MutableRef` with the given mutable value. This
  /// creates a mutable reference to that value preventing writes to the
  /// original value while this mutable reference is still active.
  @export(implementation)
  @_lifetime(&value)
  @_transparent
  public init(_ value: inout Value) {
    unsafe pointer = UnsafeMutablePointer(Builtin.unprotectedAddressOf(&value))
  }

  /// Unsafely initializes an instance of `MutableRef` using the given
  /// 'unsafeAddress' as the mutable reference based on the mutating lifetime of
  /// the given 'owner' argument.
  ///
  /// - Parameter pointer: The address to use to mutably reference an
  ///                      instance of type `Value`.
  /// - Parameter owner: The owning instance that this `MutableRef` instance's
  ///                    lifetime is based on.
  @unsafe
  @export(implementation)
  @_lifetime(&owner)
  @_transparent
  public init<Owner: ~Copyable & ~Escapable>(
    unsafeAddress pointer: UnsafeMutablePointer<Value>,
    mutating owner: inout Owner
  ) {
    unsafe self.pointer = pointer
  }
}

extension MutableRef: @unchecked Sendable where Value: Sendable & ~Copyable {}

extension MutableRef where Value: ~Copyable {
  /// Dereferences the mutable reference allowing for in-place reads and writes
  /// to the underlying value.
  @export(implementation)
  @_transparent
  public var value: Value {
    @_unsafeSelfDependentResult
    borrow {
      unsafe pointer.pointee
    }

    @_unsafeSelfDependentResult
    mutate {
      unsafe &pointer.pointee
    }
  }
}

@available(SwiftStdlib 6.5, *)
extension MutableRef: Equatable where Value: Equatable & ~Copyable {}

@available(SwiftStdlib 6.5, *)
extension MutableRef: Hashable where Value: Hashable & ~Copyable {}

extension MutableRef where Value: Equatable & ~Copyable {
  /// Returns a Boolean value indicating whether two mutable references refer
  /// to equal values.
  ///
  /// `==` compares the referenced values, not where they are stored. Two
  /// mutable references to different values are equal when the values are
  /// equal:
  ///
  ///     var number1 = 1
  ///     var anotherNumber1 = 1
  ///     MutableRef(&number1) == MutableRef(&anotherNumber1) // true
  ///
  /// - Parameters:
  ///   - lhs: A mutable reference to compare.
  ///   - rhs: Another mutable reference to compare.
  @export(implementation)
  public static func ==(lhs: borrowing Self, rhs: borrowing Self) -> Bool {
    lhs.value == rhs.value
  }
}

extension MutableRef where Value: Hashable & ~Copyable {
  /// Hashes the referenced value by feeding it into the given hasher.
  ///
  /// - Parameter hasher: The hasher to use when combining the referenced
  ///   value.
  @export(implementation)
  public func hash(into hasher: inout Hasher) {
    self.value.hash(into: &hasher)
  }
}
