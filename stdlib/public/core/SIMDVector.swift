//===--- SIMDVector.swift -------------------------------------*- swift -*-===//
//
// This source file is part of the Swift.org open source project
//
// Copyright (c) 2018 - 2026 Apple Inc. and the Swift project authors
// Licensed under Apache License v2.0 with Runtime Library Exception
//
// See https://swift.org/LICENSE.txt for license information
// See https://swift.org/CONTRIBUTORS.txt for the list of Swift project authors
//
//===----------------------------------------------------------------------===//

infix operator .==: ComparisonPrecedence
infix operator .!=: ComparisonPrecedence
infix operator .<: ComparisonPrecedence
infix operator .<=: ComparisonPrecedence
infix operator .>: ComparisonPrecedence
infix operator .>=: ComparisonPrecedence

infix operator .&: LogicalConjunctionPrecedence
infix operator .^: LogicalDisjunctionPrecedence
infix operator .|: LogicalDisjunctionPrecedence
infix operator .&=: AssignmentPrecedence
infix operator .^=: AssignmentPrecedence
infix operator .|=: AssignmentPrecedence
prefix operator .!

/// A type that can function as storage for a SIMD vector type.
///
/// The `SIMDStorage` protocol defines a storage layout and provides
/// elementwise accesses. Computational operations are defined on the `SIMD`
/// protocol, which refines this protocol, and on the concrete types that
/// conform to `SIMD`.
public protocol SIMDStorage {
  /// The type of scalars in the vector space.
  #if $Embedded
  associatedtype Scalar: Hashable
  #else
  associatedtype Scalar: Codable, Hashable
  #endif

  /// The number of scalars, or elements, in the vector.
  var scalarCount: Int { get }
  
  /// Creates a vector with zero in all lanes.
  init()
  
  /// Accesses the element at the specified index.
  ///
  /// - Parameter index: The index of the element to access. `index` must be in
  ///   the range `0..<scalarCount`.
  subscript(index: Int) -> Scalar { get set }
}

extension SIMDStorage {
  /// The number of scalars, or elements, in a vector of this type.
  @export(implementation)
  public static var scalarCount: Int {
    // Wouldn't it make more sense to define the instance var in terms of the
    // static var? Yes, probably, but by doing it this way we make the static
    // var backdeployable.
    return Self().scalarCount
  }
}

/// A type that can be used as an element in a SIMD vector.
public protocol SIMDScalar : BitwiseCopyable {
  associatedtype SIMDMaskScalar: SIMDScalar & FixedWidthInteger & SignedInteger
    where SIMDMaskScalar.SIMDMaskScalar == SIMDMaskScalar
  associatedtype SIMD2Storage: SIMDStorage where SIMD2Storage.Scalar == Self
  associatedtype SIMD4Storage: SIMDStorage where SIMD4Storage.Scalar == Self
  associatedtype SIMD8Storage: SIMDStorage where SIMD8Storage.Scalar == Self
  associatedtype SIMD16Storage: SIMDStorage where SIMD16Storage.Scalar == Self
  associatedtype SIMD32Storage: SIMDStorage where SIMD32Storage.Scalar == Self
  associatedtype SIMD64Storage: SIMDStorage where SIMD64Storage.Scalar == Self
}

#if $Embedded
/// A SIMD vector of a fixed number of elements.
public protocol SIMD<Scalar>:
  SIMDStorage,
  Hashable,
  ExpressibleByArrayLiteral,
  ExpressibleByConsumingArrayLiteral
{
  /// The mask type resulting from pointwise comparisons of this vector type.
  associatedtype MaskStorage: SIMD
    where MaskStorage.Scalar: FixedWidthInteger & SignedInteger
}

#else

/// A SIMD vector of a fixed number of elements.
public protocol SIMD<Scalar>:
  SIMDStorage,
  Codable,
  Hashable,
  CustomStringConvertible,
  ExpressibleByArrayLiteral,
  ExpressibleByConsumingArrayLiteral
{
  /// The mask type resulting from pointwise comparisons of this vector type.
  associatedtype MaskStorage: SIMD
    where MaskStorage.Scalar: FixedWidthInteger & SignedInteger
}

#endif

extension SIMD {
  /// The valid indices for subscripting the vector.
  @_transparent
  public var indices: Range<Int> {
    return 0 ..< scalarCount
  }
  
  /// A vector with the specified scalar in all lanes.
  ///
  /// Equivalent to:
  /// ```
  /// var result = Self()
  /// for i in result.indices {
  ///   result[i] = scalar
  /// }
  /// ```
  @_transparent
  public init(repeating value: Scalar) {
    self.init()
    for i in indices { self[i] = value }
  }
  
  /// Returns a Boolean value that indicates whether two vectors are equal.
  ///
  /// - Parameters:
  ///   - a: The left-hand side operand.
  ///   - b: The right-hand side operand.
  @_transparent
  public static func ==(a: Self, b: Self) -> Bool {
    var result = true
    for i in a.indices { result = result && a[i] == b[i] }
    return result
  }
  
  /// Hashes the elements of the vector using the given hasher.
  @inlinable
  public func hash(into hasher: inout Hasher) {
    for i in indices { hasher.combine(self[i]) }
  }

#if !$Embedded

  /// Encodes the scalars of this vector into the given encoder in an unkeyed
  /// container.
  ///
  /// This function throws an error if any values are invalid for the given
  /// encoder's format.
  ///
  /// - Parameter encoder: The encoder to write data to.
  public func encode(to encoder: Encoder) throws {
    var container = encoder.unkeyedContainer()
    for i in indices {
      try container.encode(self[i])
    }
  }

  /// Creates a new vector by decoding scalars from the given decoder.
  ///
  /// This initializer throws an error if reading from the decoder fails, or
  /// if the data read is corrupted or otherwise invalid.
  ///
  /// - Parameter decoder: The decoder to read data from.
  public init(from decoder: Decoder) throws {
    self.init()
    var container = try decoder.unkeyedContainer()
    guard container.count == scalarCount else {
      throw DecodingError.dataCorrupted(
        DecodingError.Context(
          codingPath: decoder.codingPath,
          debugDescription: "Expected vector with exactly \(scalarCount) elements."
        )
      )
    }
    for i in indices {
      self[i] = try container.decode(Scalar.self)
    }
  }

  /// A textual description of the vector.
  public var description: String {
    get {
      return "\(Self.self)(" + indices.map({"\(self[$0])"}).joined(separator: ", ") + ")"
    }
  }

#endif

  /// A vector mask with the result of a pointwise equality comparison.
  ///
  /// Equivalent to:
  /// ```
  /// var result = SIMDMask<MaskStorage>()
  /// for i in result.indices {
  ///   result[i] = a[i] == b[i]
  /// }
  /// ```
  ///
  /// - Parameters:
  ///   - a: The left-hand side operand.
  ///   - b: The right-hand side operand.
  @_transparent
  public static func .==(a: Self, b: Self) -> SIMDMask<MaskStorage> {
    var result = SIMDMask<MaskStorage>()
    for i in result.indices { result[i] = a[i] == b[i] }
    return result
  }
  
  /// A vector mask with the result of a pointwise inequality comparison.
  ///
  /// Equivalent to:
  /// ```
  /// var result = SIMDMask<MaskStorage>()
  /// for i in result.indices {
  ///   result[i] = a[i] != b[i]
  /// }
  /// ```
  ///
  /// - Parameters:
  ///   - a: The left-hand side operand.
  ///   - b: The right-hand side operand.
  @_transparent
  public static func .!=(a: Self, b: Self) -> SIMDMask<MaskStorage> {
    var result = SIMDMask<MaskStorage>()
    for i in result.indices { result[i] = a[i] != b[i] }
    return result
  }
  
  /// Replaces elements of this vector with elements of `other` in the lanes
  /// where `mask` is `true`.
  ///
  /// Equivalent to:
  /// ```
  /// for i in indices {
  ///   if mask[i] { self[i] = other[i] }
  /// }
  /// ```
  @_transparent
  public mutating func replace(with other: Self, where mask: SIMDMask<MaskStorage>) {
    for i in indices { self[i] = mask[i] ? other[i] : self[i] }
  }
  
  /// Creates a vector from the specified elements.
  ///
  /// - Parameter scalars: The elements to use in the vector. `scalars` must
  ///   have the same number of elements as the vector type.
  @inlinable
  public init(arrayLiteral scalars: Scalar...) {
    self.init(scalars)
  }
  
  /// Creates a vector from the given sequence.
  ///
  /// - Precondition: `scalars` must have the same number of elements as the
  ///   vector type.
  ///
  /// - Parameter scalars: The elements to use in the vector.
  @inlinable
  public init<S: Sequence>(_ scalars: S) where S.Element == Scalar {
    self.init()
    var index = 0
    for scalar in scalars {
      if index == scalarCount {
        _preconditionFailure("Too many elements in sequence.")
      }
      self[index] = scalar
      index += 1
    }
    if index < scalarCount {
      _preconditionFailure("Not enough elements in sequence.")
    }
  }
}

/// The default ExpressibleByConsumingArrayLiteral initializer for SIMD vector
/// types whose array literal elements are their scalars. It is emitted into
/// clients and only uses existing APIs, so it is available to array literals
/// in code that deploys to earlier releases.
extension SIMD where ArrayLiteralElement == Scalar {
  /// Creates a vector from the elements of an array literal, without creating
  /// an intermediate array.
  ///
  /// - Precondition: `capacity` must be the number of elements in the vector
  ///   type, and `initializer` must call `append` exactly that many times.
  ///
  /// - Parameters:
  ///   - capacity: The number of elements in the array literal.
  ///   - initializer: A function that passes the elements of the array
  ///     literal, in order, to the provided `append` function.
  @export(implementation)
  public init<E: Error>(
    arrayLiteralCapacity capacity: Int,
    initializingByAppendingWith initializer: @once (
      _ append: (consuming Scalar) -> Void
    ) throws(E) -> Void
  ) throws(E) {
    _precondition(capacity == Self.scalarCount,
                  "Array literal size doesn't match the vector size.")
    self.init()
    var index = 0
    try initializer { scalar in
      if index == scalarCount {
        _preconditionFailure("Too many elements in array literal.")
      }
      self[index] = scalar
      index += 1
    }
    if index < scalarCount {
      _preconditionFailure("Not enough elements in array literal.")
    }
  }
}

@available(SwiftStdlib 6.6, *)
extension SIMD: @reparented ExpressibleByConsumingArrayLiteral { }

@available(SwiftStdlib 6.6, *)
extension ExpressibleByConsumingArrayLiteral where Self: SIMD {
  /// Creates a vector from the elements of an array literal by passing them
  /// to `init(arrayLiteral:)`.
  ///
  /// This is the ExpressibleByConsumingArrayLiteral initializer of SIMD types
  /// whose array literal elements aren't their scalars, and of types that
  /// conformed to SIMD before it refined ExpressibleByConsumingArrayLiteral.
  ///
  /// - Parameters:
  ///   - capacity: The number of elements in the array literal.
  ///   - initializer: A function that passes the elements of the array
  ///     literal, in order, to the provided `append` function.
  @inlinable
  public init<E: Error>(
    arrayLiteralCapacity capacity: Int,
    initializingByAppendingWith initializer: @once (
      _ append: (consuming ArrayLiteralElement) -> Void
    ) throws(E) -> Void
  ) throws(E) {
    var elements: [ArrayLiteralElement] = []
    elements.reserveCapacity(capacity)
    try initializer { element in
      elements.append(element)
    }
    self = Self._fromArrayLiteralElements(elements)
  }
}

extension SIMD {
  /// Extracts the scalars at specified indices to form a SIMD2.
  ///
  /// The elements of the index vector are wrapped modulo the count of elements
  /// in this vector. Because of this, the index is always in-range and no trap
  /// can occur.
  @export(implementation)
  public subscript<Index>(index: SIMD2<Index>) -> SIMD2<Scalar>
  where Index: FixedWidthInteger {
    var result = SIMD2<Scalar>()
    let n = scalarCount
    for i in result.indices {
      var position = Int(truncatingIfNeeded: index[i]) % n
      if position < 0 { position &+= n }
      result[i] = self[position]
    }
    return result
  }
  
  /// Extracts the scalars at specified indices to form a SIMD3.
  ///
  /// The elements of the index vector are wrapped modulo the count of elements
  /// in this vector. Because of this, the index is always in-range and no trap
  /// can occur.
  @export(implementation)
  public subscript<Index>(index: SIMD3<Index>) -> SIMD3<Scalar>
  where Index: FixedWidthInteger {
    var result = SIMD3<Scalar>()
    let n = scalarCount
    for i in result.indices {
      var position = Int(truncatingIfNeeded: index[i]) % n
      if position < 0 { position &+= n }
      result[i] = self[position]
    }
    return result
  }
  
  /// Extracts the scalars at specified indices to form a SIMD4.
  ///
  /// The elements of the index vector are wrapped modulo the count of elements
  /// in this vector. Because of this, the index is always in-range and no trap
  /// can occur.
  @export(implementation)
  public subscript<Index>(index: SIMD4<Index>) -> SIMD4<Scalar>
  where Index: FixedWidthInteger {
    var result = SIMD4<Scalar>()
    let n = scalarCount
    for i in result.indices {
      var position = Int(truncatingIfNeeded: index[i]) % n
      if position < 0 { position &+= n }
      result[i] = self[position]
    }
    return result
  }
  
  /// Extracts the scalars at specified indices to form a SIMD8.
  ///
  /// The elements of the index vector are wrapped modulo the count of elements
  /// in this vector. Because of this, the index is always in-range and no trap
  /// can occur.
  @export(implementation)
  public subscript<Index>(index: SIMD8<Index>) -> SIMD8<Scalar>
  where Index: FixedWidthInteger {
    var result = SIMD8<Scalar>()
    let n = scalarCount
    for i in result.indices {
      var position = Int(truncatingIfNeeded: index[i]) % n
      if position < 0 { position &+= n }
      result[i] = self[position]
    }
    return result
  }
  
  /// Extracts the scalars at specified indices to form a SIMD16.
  ///
  /// The elements of the index vector are wrapped modulo the count of elements
  /// in this vector. Because of this, the index is always in-range and no trap
  /// can occur.
  @export(implementation)
  public subscript<Index>(index: SIMD16<Index>) -> SIMD16<Scalar>
  where Index: FixedWidthInteger {
    var result = SIMD16<Scalar>()
    let n = scalarCount
    for i in result.indices {
      var position = Int(truncatingIfNeeded: index[i]) % n
      if position < 0 { position &+= n }
      result[i] = self[position]
    }
    return result
  }
  
  /// Extracts the scalars at specified indices to form a SIMD32.
  ///
  /// The elements of the index vector are wrapped modulo the count of elements
  /// in this vector. Because of this, the index is always in-range and no trap
  /// can occur.
  @export(implementation)
  public subscript<Index>(index: SIMD32<Index>) -> SIMD32<Scalar>
  where Index: FixedWidthInteger {
    var result = SIMD32<Scalar>()
    let n = scalarCount
    for i in result.indices {
      var position = Int(truncatingIfNeeded: index[i]) % n
      if position < 0 { position &+= n }
      result[i] = self[position]
    }
    return result
  }
  
  /// Extracts the scalars at specified indices to form a SIMD64.
  ///
  /// The elements of the index vector are wrapped modulo the count of elements
  /// in this vector. Because of this, the index is always in-range and no trap
  /// can occur.
  @export(implementation)
  public subscript<Index>(index: SIMD64<Index>) -> SIMD64<Scalar>
  where Index: FixedWidthInteger {
    var result = SIMD64<Scalar>()
    let n = scalarCount
    for i in result.indices {
      var position = Int(truncatingIfNeeded: index[i]) % n
      if position < 0 { position &+= n }
      result[i] = self[position]
    }
    return result
  }
}

//  Implementations of comparison operations. These should eventually all
//  be replaced with @_semantics to lower directly to vector IR nodes.
extension SIMD where Scalar: Comparable {
  /// Returns a vector mask with the result of a pointwise less than
  /// comparison.
  ///
  /// - Parameters:
  ///   - a: The left-hand side operand.
  ///   - b: The right-hand side operand.
  @_transparent
  public static func .<(a: Self, b: Self) -> SIMDMask<MaskStorage> {
    var result = SIMDMask<MaskStorage>()
    for i in result.indices { result[i] = a[i] < b[i] }
    return result
  }
  
  /// Returns a vector mask with the result of a pointwise less than or equal
  /// comparison.
  ///
  /// - Parameters:
  ///   - a: The left-hand side operand.
  ///   - b: The right-hand side operand.
  @_transparent
  public static func .<=(a: Self, b: Self) -> SIMDMask<MaskStorage> {
    var result = SIMDMask<MaskStorage>()
    for i in result.indices { result[i] = a[i] <= b[i] }
    return result
  }
  
  /// The least element in the vector.
  @export(implementation)
  @_transparent
  public func min() -> Scalar {
    var result = self[0]
    for i in 1 ..< scalarCount {
      result = Swift.min(result, self[i])
    }
    return result
  }

  /// The greatest element in the vector.
  @export(implementation)
  @_transparent
  public func max() -> Scalar {
    var result = self[0]
    for i in 1 ..< scalarCount {
      result = Swift.max(result, self[i])
    }
    return result
  }
}

//  These operations should never need @_semantics; they should be trivial
//  wrappers around the core operations defined above.
extension SIMD {
  /// Returns a vector mask with the result of a pointwise equality comparison.
  ///
  /// - Parameters:
  ///   - a: The left-hand side operand.
  ///   - b: The right-hand side operand.
  @_transparent
  public static func .==(a: Scalar, b: Self) -> SIMDMask<MaskStorage> {
    return Self(repeating: a) .== b
  }

  /// Returns a vector mask with the result of a pointwise inequality comparison.
  ///
  /// - Parameters:
  ///   - a: The left-hand side operand.
  ///   - b: The right-hand side operand.
  @_transparent
  public static func .!=(a: Scalar, b: Self) -> SIMDMask<MaskStorage> {
    return Self(repeating: a) .!= b
  }

  /// Returns a vector mask with the result of a pointwise equality comparison.
  ///
  /// - Parameters:
  ///   - a: The left-hand side operand.
  ///   - b: The right-hand side operand.
  @_transparent
  public static func .==(a: Self, b: Scalar) -> SIMDMask<MaskStorage> {
    return a .== Self(repeating: b)
  }

  /// Returns a vector mask with the result of a pointwise inequality comparison.
  ///
  /// - Parameters:
  ///   - a: The left-hand side operand.
  ///   - b: The right-hand side operand.
  @_transparent
  public static func .!=(a: Self, b: Scalar) -> SIMDMask<MaskStorage> {
    return a .!= Self(repeating: b)
  }
  
  /// Replaces elements of this vector with `other` in the lanes where `mask`
  /// is `true`.
  ///
  /// Equivalent to:
  /// ```
  /// for i in indices {
  ///   if mask[i] { self[i] = other }
  /// }
  /// ```
  @_transparent
  public mutating func replace(with other: Scalar, where mask: SIMDMask<MaskStorage>) {
    replace(with: Self(repeating: other), where: mask)
  }
  
  /// Returns a copy of this vector, with elements replaced by elements of
  /// `other` in the lanes where `mask` is `true`.
  ///
  /// Equivalent to:
  /// ```
  /// var result = Self()
  /// for i in indices {
  ///   result[i] = mask[i] ? other[i] : self[i]
  /// }
  /// ```
  @_transparent
  public func replacing(with other: Self, where mask: SIMDMask<MaskStorage>) -> Self {
    var result = self
    result.replace(with: other, where: mask)
    return result
  }
  
  /// Returns a copy of this vector, with elements `other` in the lanes where
  /// `mask` is `true`.
  ///
  /// Equivalent to:
  /// ```
  /// var result = Self()
  /// for i in indices {
  ///   result[i] = mask[i] ? other : self[i]
  /// }
  /// ```
  @_transparent
  public func replacing(with other: Scalar, where mask: SIMDMask<MaskStorage>) -> Self {
    return replacing(with: Self(repeating: other), where: mask)
  }
}

extension SIMD where Scalar: Comparable {
  /// Returns a vector mask with the result of a pointwise greater than or
  /// equal comparison.
  ///
  /// - Parameters:
  ///   - a: The left-hand side operand.
  ///   - b: The right-hand side operand.
  @_transparent
  public static func .>=(a: Self, b: Self) -> SIMDMask<MaskStorage> {
    return b .<= a
  }

  /// Returns a vector mask with the result of a pointwise greater than
  /// comparison.
  ///
  /// - Parameters:
  ///   - a: The left-hand side operand.
  ///   - b: The right-hand side operand.
  @_transparent
  public static func .>(a: Self, b: Self) -> SIMDMask<MaskStorage> {
    return b .< a
  }

  /// Returns a vector mask with the result of a pointwise less than comparison.
  ///
  /// - Parameters:
  ///   - a: The left-hand side operand.
  ///   - b: The right-hand side operand.
  @_transparent
  public static func .<(a: Scalar, b: Self) -> SIMDMask<MaskStorage> {
    return Self(repeating: a) .< b
  }

  /// Returns a vector mask with the result of a pointwise less than or equal
  /// comparison.
  ///
  /// - Parameters:
  ///   - a: The left-hand side operand.
  ///   - b: The right-hand side operand.
  @_transparent
  public static func .<=(a: Scalar, b: Self) -> SIMDMask<MaskStorage> {
    return Self(repeating: a) .<= b
  }

  /// Returns a vector mask with the result of a pointwise greater than or
  /// equal comparison.
  ///
  /// - Parameters:
  ///   - a: The left-hand side operand.
  ///   - b: The right-hand side operand.
  @_transparent
  public static func .>=(a: Scalar, b: Self) -> SIMDMask<MaskStorage> {
    return Self(repeating: a) .>= b
  }

  /// Returns a vector mask with the result of a pointwise greater than
  /// comparison.
  ///
  /// - Parameters:
  ///   - a: The left-hand side operand.
  ///   - b: The right-hand side operand.
  @_transparent
  public static func .>(a: Scalar, b: Self) -> SIMDMask<MaskStorage> {
    return Self(repeating: a) .> b
  }

  /// Returns a vector mask with the result of a pointwise less than comparison.
  ///
  /// - Parameters:
  ///   - a: The left-hand side operand.
  ///   - b: The right-hand side operand.
  @_transparent
  public static func .<(a: Self, b: Scalar) -> SIMDMask<MaskStorage> {
    return a .< Self(repeating: b)
  }

  /// Returns a vector mask with the result of a pointwise less than or equal
  /// comparison.
  ///
  /// - Parameters:
  ///   - a: The left-hand side operand.
  ///   - b: The right-hand side operand.
  @_transparent
  public static func .<=(a: Self, b: Scalar) -> SIMDMask<MaskStorage> {
    return a .<= Self(repeating: b)
  }
  
  /// Returns a vector mask with the result of a pointwise greater than or
  /// equal comparison.
  ///
  /// - Parameters:
  ///   - a: The left-hand side operand.
  ///   - b: The right-hand side operand.
  @_transparent
  public static func .>=(a: Self, b: Scalar) -> SIMDMask<MaskStorage> {
    return a .>= Self(repeating: b)
  }
  
  /// Returns a vector mask with the result of a pointwise greater than
  /// comparison.
  ///
  /// - Parameters:
  ///   - a: The left-hand side operand.
  ///   - b: The right-hand side operand.
  @_transparent
  public static func .>(a: Self, b: Scalar) -> SIMDMask<MaskStorage> {
    return a .> Self(repeating: b)
  }
  
  @export(implementation)
  public mutating func clamp(lowerBound: Self, upperBound: Self) {
    self = self.clamped(lowerBound: lowerBound, upperBound: upperBound)
  }

  @export(implementation)
  public func clamped(lowerBound: Self, upperBound: Self) -> Self {
    return pointwiseMin(upperBound, pointwiseMax(lowerBound, self))
  }
}

extension SIMD where Scalar: FixedWidthInteger {
  /// A vector with zero in all lanes.
  @_transparent
  public static var zero: Self {
    return Self()
  }
  
  /// A vector with one in all lanes.
  @export(implementation)
  public static var one: Self {
    return Self(repeating: 1)
  }
  
  /// Returns a vector with random values from within the specified range in
  /// all lanes, using the given generator as a source for randomness.
  @inlinable
  public static func random<T: RandomNumberGenerator>(
    in range: Range<Scalar>,
    using generator: inout T
  ) -> Self {
    var result = Self()
    for i in result.indices {
      result[i] = Scalar.random(in: range, using: &generator)
    }
    return result
  }
  
  /// Returns a vector with random values from within the specified range in
  /// all lanes.
  @inlinable
  public static func random(in range: Range<Scalar>) -> Self {
    var g = SystemRandomNumberGenerator()
    return Self.random(in: range, using: &g)
  }

  /// Returns a vector with random values from within the specified range in
  /// all lanes, using the given generator as a source for randomness.
  @inlinable
  public static func random<T: RandomNumberGenerator>(
    in range: ClosedRange<Scalar>,
    using generator: inout T
  ) -> Self {
    var result = Self()
    for i in result.indices {
      result[i] = Scalar.random(in: range, using: &generator)
    }
    return result
  }
  
  /// Returns a vector with random values from within the specified range in
  /// all lanes.
  @inlinable
  public static func random(in range: ClosedRange<Scalar>) -> Self {
    var g = SystemRandomNumberGenerator()
    return Self.random(in: range, using: &g)
  }

}

extension SIMD where Scalar: FloatingPoint {
  /// A vector with zero in all lanes.
  @_transparent
  public static var zero: Self {
    return Self()
  }
  
  /// A vector with one in all lanes.
  @export(implementation)
  public static var one: Self {
    return Self(repeating: 1)
  }
  
  @export(implementation)
  public mutating func clamp(lowerBound: Self, upperBound: Self) {
    self = self.clamped(lowerBound: lowerBound, upperBound: upperBound)
  }

  @export(implementation)
  public func clamped(lowerBound: Self, upperBound: Self) -> Self {
    return pointwiseMin(upperBound, pointwiseMax(lowerBound, self))
  }
}

extension SIMD
where Scalar: BinaryFloatingPoint, Scalar.RawSignificand: FixedWidthInteger {
  /// Returns a vector with random values from within the specified range in
  /// all lanes, using the given generator as a source for randomness.
  @inlinable
  public static func random<T: RandomNumberGenerator>(
    in range: Range<Scalar>,
    using generator: inout T
  ) -> Self {
    var result = Self()
    for i in result.indices {
      result[i] = Scalar.random(in: range, using: &generator)
    }
    return result
  }
  
  /// Returns a vector with random values from within the specified range in
  /// all lanes.
  @inlinable
  public static func random(in range: Range<Scalar>) -> Self {
    var g = SystemRandomNumberGenerator()
    return Self.random(in: range, using: &g)
  }
  
  /// Returns a vector with random values from within the specified range in
  /// all lanes, using the given generator as a source for randomness.
  @inlinable
  public static func random<T: RandomNumberGenerator>(
    in range: ClosedRange<Scalar>,
    using generator: inout T
  ) -> Self {
    var result = Self()
    for i in result.indices {
      result[i] = Scalar.random(in: range, using: &generator)
    }
    return result
  }
  
  /// Returns a vector with random values from within the specified range in
  /// all lanes.
  @inlinable
  public static func random(in range: ClosedRange<Scalar>) -> Self {
    var g = SystemRandomNumberGenerator()
    return Self.random(in: range, using: &g)
  }
}

@frozen
public struct SIMDMask<Storage>: SIMD
                  where Storage: SIMD,
                 Storage.Scalar: FixedWidthInteger & SignedInteger {
  
  public var _storage: Storage
  
  public typealias MaskStorage = Storage
  
  public typealias Scalar = Bool

  @_transparent
  public init() {
    _storage = Storage()
  }

  @_transparent
  public var scalarCount: Int {
    return _storage.scalarCount
  }

  @_transparent
  public init(_ _storage: Storage) {
    self._storage = _storage
  }
  
  public subscript(index: Int) -> Bool {
    @_transparent
    get {
      _precondition(indices.contains(index))
      return _storage[index] < 0
    }
    @_transparent
    set {
      _precondition(indices.contains(index))
      _storage[index] = newValue ? -1 : 0
    }
  }
}

extension SIMDMask: Sendable where Storage: Sendable {}

extension SIMDMask {
  /// Returns a vector mask with `true` or `false` randomly assigned in each
  /// lane, using the given generator as a source for randomness.
  @inlinable
  public static func random<T: RandomNumberGenerator>(using generator: inout T) -> SIMDMask {
    var result = SIMDMask()
    for i in result.indices { result[i] = Bool.random(using: &generator) }
    return result
  }
  
  /// Returns a vector mask with `true` or `false` randomly assigned in each
  /// lane.
  @inlinable
  public static func random() -> SIMDMask {
    var g = SystemRandomNumberGenerator()
    return SIMDMask.random(using: &g)
  }
}

//  Implementations of integer operations. These should eventually all
//  be replaced with @_semantics to lower directly to vector IR nodes.
extension SIMD where Scalar: FixedWidthInteger {
  @_transparent
  public var leadingZeroBitCount: Self {
    var result = Self()
    for i in indices { result[i] = Scalar(self[i].leadingZeroBitCount) }
    return result
  }
  
  @_transparent
  public var trailingZeroBitCount: Self {
    var result = Self()
    for i in indices { result[i] = Scalar(self[i].trailingZeroBitCount) }
    return result
  }
  
  @_transparent
  public var nonzeroBitCount: Self {
    var result = Self()
    for i in indices { result[i] = Scalar(self[i].nonzeroBitCount) }
    return result
  }
  
  /// Returns the pointwise bitwise complement of the given vector.
  ///
  /// - Parameter a: The operand.
  @_transparent
  public static prefix func ~(a: Self) -> Self {
    var result = Self()
    for i in result.indices { result[i] = ~a[i] }
    return result
  }
  
  /// Returns the pointwise result of a bitwise AND operation on the operands.
  ///
  /// - Parameters:
  ///   - a: The left-hand side operand.
  ///   - b: The right-hand side operand.
  @_transparent
  public static func &(a: Self, b: Self) -> Self {
    var result = Self()
    for i in result.indices { result[i] = a[i] & b[i] }
    return result
  }
  
  /// Returns the pointwise result of a bitwise XOR operation on the operands.
  ///
  /// - Parameters:
  ///   - a: The left-hand side operand.
  ///   - b: The right-hand side operand.
  @_transparent
  public static func ^(a: Self, b: Self) -> Self {
    var result = Self()
    for i in result.indices { result[i] = a[i] ^ b[i] }
    return result
  }
  
  /// Returns the pointwise result of a bitwise OR operation on the operands.
  ///
  /// - Parameters:
  ///   - a: The left-hand side operand.
  ///   - b: The right-hand side operand.
  @_transparent
  public static func |(a: Self, b: Self) -> Self {
    var result = Self()
    for i in result.indices { result[i] = a[i] | b[i] }
    return result
  }
  
  /// Returns the pointwise result of shifting `a` left by `b`, masking the
  /// shift amount to the bit width of the element type.
  ///
  /// - Parameters:
  ///   - a: The left-hand side operand.
  ///   - b: The right-hand side operand.
  @_transparent
  public static func &<<(a: Self, b: Self) -> Self {
    var result = Self()
    for i in result.indices { result[i] = a[i] &<< b[i] }
    return result
  }
  
  /// Returns the pointwise result of shifting `a` right by `b`, masking the
  /// shift amount to the bit width of the element type.
  ///
  /// - Parameters:
  ///   - a: The left-hand side operand.
  ///   - b: The right-hand side operand.
  @_transparent
  public static func &>>(a: Self, b: Self) -> Self {
    var result = Self()
    for i in result.indices { result[i] = a[i] &>> b[i] }
    return result
  }
  
  /// Returns the pointwise sum of the operands, wrapping on overflow.
  ///
  /// - Parameters:
  ///   - a: The left-hand side operand.
  ///   - b: The right-hand side operand.
  @_transparent
  public static func &+(a: Self, b: Self) -> Self {
    var result = Self()
    for i in result.indices { result[i] = a[i] &+ b[i] }
    return result
  }
  
  /// Returns the pointwise difference of the operands, wrapping on overflow.
  ///
  /// - Parameters:
  ///   - a: The left-hand side operand.
  ///   - b: The right-hand side operand.
  @_transparent
  public static func &-(a: Self, b: Self) -> Self {
    var result = Self()
    for i in result.indices { result[i] = a[i] &- b[i] }
    return result
  }
  
  /// Returns the pointwise product of the operands, wrapping on overflow.
  ///
  /// - Parameters:
  ///   - a: The left-hand side operand.
  ///   - b: The right-hand side operand.
  @_transparent
  public static func &*(a: Self, b: Self) -> Self {
    var result = Self()
    for i in result.indices { result[i] = a[i] &* b[i] }
    return result
  }
  
  /// Returns the pointwise quotient of the operands.
  ///
  /// - Parameters:
  ///   - a: The left-hand side operand.
  ///   - b: The right-hand side operand.
  @_transparent
  public static func /(a: Self, b: Self) -> Self {
    var result = Self()
    for i in result.indices { result[i] = a[i] / b[i] }
    return result
  }
  
  /// Returns the pointwise remainder of the operands.
  ///
  /// - Parameters:
  ///   - a: The left-hand side operand.
  ///   - b: The right-hand side operand.
  @_transparent
  public static func %(a: Self, b: Self) -> Self {
    var result = Self()
    for i in result.indices { result[i] = a[i] % b[i] }
    return result
  }
  
  /// Returns the sum of the scalars in the vector, computed with wrapping
  /// addition.
  ///
  /// Equivalent to `indices.reduce(into: 0) { $0 &+= self[$1] }`.
  @export(implementation)
  @_transparent
  public func wrappedSum() -> Scalar {
    var result: Scalar = 0
    for i in indices {
      result &+= self[i]
    }
    return result
  }
}

//  Implementations of floating-point operations. These should eventually all
//  be replaced with @_semantics to lower directly to vector IR nodes.
extension SIMD where Scalar: FloatingPoint {
  /// Returns the pointwise sum of the operands.
  ///
  /// - Parameters:
  ///   - a: The left-hand side operand.
  ///   - b: The right-hand side operand.
  @_transparent
  public static func +(a: Self, b: Self) -> Self {
    var result = Self()
    for i in result.indices { result[i] = a[i] + b[i] }
    return result
  }
  
  /// Returns the pointwise difference of the operands.
  ///
  /// - Parameters:
  ///   - a: The left-hand side operand.
  ///   - b: The right-hand side operand.
  @_transparent
  public static func -(a: Self, b: Self) -> Self {
    var result = Self()
    for i in result.indices { result[i] = a[i] - b[i] }
    return result
  }
  
  /// Returns the pointwise product of the operands.
  ///
  /// - Parameters:
  ///   - a: The left-hand side operand.
  ///   - b: The right-hand side operand.
  @_transparent
  public static func *(a: Self, b: Self) -> Self {
    var result = Self()
    for i in result.indices { result[i] = a[i] * b[i] }
    return result
  }
  
  /// Returns the pointwise quotient of the operands.
  ///
  /// - Parameters:
  ///   - a: The left-hand side operand.
  ///   - b: The right-hand side operand.
  @_transparent
  public static func /(a: Self, b: Self) -> Self {
    var result = Self()
    for i in result.indices { result[i] = a[i] / b[i] }
    return result
  }
  
  @_transparent
  public func addingProduct(_ a: Self, _ b: Self) -> Self {
    var result = Self()
    for i in result.indices { result[i] = self[i].addingProduct(a[i], b[i]) }
    return result
  }
  
  @_transparent
  public func squareRoot( ) -> Self {
    var result = Self()
    for i in result.indices { result[i] = self[i].squareRoot() }
    return result
  }
  
  /// A vector formed by rounding each lane of the source vector to an integral
  /// value according to the specified rounding `rule`.
  @_transparent
  public func rounded(_ rule: FloatingPointRoundingRule) -> Self {
    var result = Self()
    for i in result.indices { result[i] = self[i].rounded(rule) }
    return result
  }
  
  /// The least scalar in the vector.
  @export(implementation)
  @_transparent
  public func min() -> Scalar {
    var result = self[0]
    for i in 1 ..< scalarCount {
      result = Scalar.minimum(result, self[i])
    }
    return result
  }

  /// The greatest scalar in the vector.
  @export(implementation)
  @_transparent
  public func max() -> Scalar {
    var result = self[0]
    for i in 1 ..< scalarCount {
      result = Scalar.maximum(result, self[i])
    }
    return result
  }
  
  /// The sum of the scalars in the vector.
  @export(implementation)
  public func sum() -> Scalar {
    // Implementation note: this eventually be defined to lower to either
    // llvm.experimental.vector.reduce.fadd or an explicit tree-sum. Open-
    // coding the tree sum is problematic, we probably need to define a
    // Swift Builtin to support it.
    //
    // Use -0 so that LLVM can optimize away initial value + self[0].
    var result = -Scalar.zero
    for i in indices {
      result += self[i]
    }
    return result
  }
}

extension SIMDMask {
  /// A vector mask that is the pointwise logical negation of the input.
  ///
  /// Equivalent to:
  /// ```
  /// var result = SIMDMask<${Vector}>()
  /// for i in result.indices {
  ///   result[i] = !a[i]
  /// }
  /// ```
  ///
  /// - Parameter a: The operand.
  @_transparent
  public static prefix func .!(a: SIMDMask) -> SIMDMask {
    return SIMDMask(~a._storage)
  }
  
  /// A vector mask that is the pointwise logical conjunction of the inputs.
  ///
  /// Equivalent to:
  /// ```
  /// var result = SIMDMask<${Vector}>()
  /// for i in result.indices {
  ///   result[i] = a[i] && b[i]
  /// }
  /// ```
  ///
  /// Note that unlike the scalar `&&` operator, the SIMD `.&` operator
  /// always fully evaluates both arguments.
  ///
  /// - Parameters:
  ///   - a: The left-hand side operand.
  ///   - b: The right-hand side operand.
  @_transparent
  public static func .&(a: SIMDMask, b: SIMDMask) -> SIMDMask {
    return SIMDMask(a._storage & b._storage)
  }
  
  /// A vector mask that is the pointwise exclusive or of the inputs.
  ///
  /// Equivalent to:
  /// ```
  /// var result = SIMDMask<${Vector}>()
  /// for i in result.indices {
  ///   result[i] = a[i] != b[i]
  /// }
  /// ```
  ///
  /// - Parameters:
  ///   - a: The left-hand side operand.
  ///   - b: The right-hand side operand.
  @_transparent
  public static func .^(a: SIMDMask, b: SIMDMask) -> SIMDMask {
    return SIMDMask(a._storage ^ b._storage)
  }
  
  /// A vector mask that is the pointwise logical disjunction of the inputs.
  ///
  /// Equivalent to:
  /// ```
  /// var result = SIMDMask<${Vector}>()
  /// for i in result.indices {
  ///   result[i] = a[i] || b[i]
  /// }
  /// ```
  ///
  /// Note that unlike the scalar `||` operator, the SIMD `.|` operator
  /// always fully evaluates both arguments.
  ///
  /// - Parameters:
  ///   - a: The left-hand side operand.
  ///   - b: The right-hand side operand.
  @_transparent
  public static func .|(a: SIMDMask, b: SIMDMask) -> SIMDMask {
    return SIMDMask(a._storage | b._storage)
  }
}

//  These operations should never need @_semantics; they should be trivial
//  wrappers around the core operations defined above.
extension SIMD where Scalar: FixedWidthInteger {
  
  /// Returns the pointwise result of a bitwise AND operation on the operands.
  ///
  /// - Parameters:
  ///   - a: The left-hand side operand.
  ///   - b: The right-hand side operand.
  @_transparent
  public static func &(a: Scalar, b: Self) -> Self {
    return Self(repeating: a) & b
  }
  
  /// Returns the pointwise result of a bitwise XOR operation on the operands.
  ///
  /// - Parameters:
  ///   - a: The left-hand side operand.
  ///   - b: The right-hand side operand.
  @_transparent
  public static func ^(a: Scalar, b: Self) -> Self {
    return Self(repeating: a) ^ b
  }
  
  /// Returns the pointwise result of a bitwise OR operation on the operands.
  ///
  /// - Parameters:
  ///   - a: The left-hand side operand.
  ///   - b: The right-hand side operand.
  @_transparent
  public static func |(a: Scalar, b: Self) -> Self {
    return Self(repeating: a) | b
  }
  
  /// Returns the pointwise result of shifting `a` left by `b`, masking the
  /// shift amount to the bit width of the element type.
  ///
  /// - Parameters:
  ///   - a: The left-hand side operand.
  ///   - b: The right-hand side operand.
  @_transparent
  public static func &<<(a: Scalar, b: Self) -> Self {
    return Self(repeating: a) &<< b
  }
  
  /// Returns the pointwise result of shifting `a` right by `b`, masking the
  /// shift amount to the bit width of the element type.
  ///
  /// - Parameters:
  ///   - a: The left-hand side operand.
  ///   - b: The right-hand side operand.
  @_transparent
  public static func &>>(a: Scalar, b: Self) -> Self {
    return Self(repeating: a) &>> b
  }
  
  /// Returns the pointwise sum of the operands, wrapping on overflow.
  ///
  /// - Parameters:
  ///   - a: The left-hand side operand.
  ///   - b: The right-hand side operand.
  @_transparent
  public static func &+(a: Scalar, b: Self) -> Self {
    return Self(repeating: a) &+ b
  }
  
  /// Returns the pointwise difference of the operands, wrapping on overflow.
  ///
  /// - Parameters:
  ///   - a: The left-hand side operand.
  ///   - b: The right-hand side operand.
  @_transparent
  public static func &-(a: Scalar, b: Self) -> Self {
    return Self(repeating: a) &- b
  }
  
  /// Returns the pointwise product of the operands, wrapping on overflow.
  ///
  /// - Parameters:
  ///   - a: The left-hand side operand.
  ///   - b: The right-hand side operand.
  @_transparent
  public static func &*(a: Scalar, b: Self) -> Self {
    return Self(repeating: a) &* b
  }
  
  /// Returns the pointwise quotient of the operands.
  ///
  /// - Parameters:
  ///   - a: The left-hand side operand.
  ///   - b: The right-hand side operand.
  @_transparent
  public static func /(a: Scalar, b: Self) -> Self {
    return Self(repeating: a) / b
  }
  
  /// Returns the pointwise remainder of the operands.
  ///
  /// - Parameters:
  ///   - a: The left-hand side operand.
  ///   - b: The right-hand side operand.
  @_transparent
  public static func %(a: Scalar, b: Self) -> Self {
    return Self(repeating: a) % b
  }
  
  /// Returns the pointwise result of a bitwise AND operation on the operands.
  ///
  /// - Parameters:
  ///   - a: The left-hand side operand.
  ///   - b: The right-hand side operand.
  @_transparent
  public static func &(a: Self, b: Scalar) -> Self {
    return a & Self(repeating: b)
  }
  
  /// Returns the pointwise result of a bitwise XOR operation on the operands.
  ///
  /// - Parameters:
  ///   - a: The left-hand side operand.
  ///   - b: The right-hand side operand.
  @_transparent
  public static func ^(a: Self, b: Scalar) -> Self {
    return a ^ Self(repeating: b)
  }
  
  /// Returns the pointwise result of a bitwise OR operation on the operands.
  ///
  /// - Parameters:
  ///   - a: The left-hand side operand.
  ///   - b: The right-hand side operand.
  @_transparent
  public static func |(a: Self, b: Scalar) -> Self {
    return a | Self(repeating: b)
  }
  
  /// Returns the pointwise result of shifting `a` left by `b`, masking the
  /// shift amount to the bit width of the element type.
  ///
  /// - Parameters:
  ///   - a: The left-hand side operand.
  ///   - b: The right-hand side operand.
  @_transparent
  public static func &<<(a: Self, b: Scalar) -> Self {
    return a &<< Self(repeating: b)
  }
  
  /// Returns the pointwise result of shifting `a` right by `b`, masking the
  /// shift amount to the bit width of the element type.
  ///
  /// - Parameters:
  ///   - a: The left-hand side operand.
  ///   - b: The right-hand side operand.
  @_transparent
  public static func &>>(a: Self, b: Scalar) -> Self {
    return a &>> Self(repeating: b)
  }
  
  /// Returns the pointwise sum of the operands, wrapping on overflow.
  ///
  /// - Parameters:
  ///   - a: The left-hand side operand.
  ///   - b: The right-hand side operand.
  @_transparent
  public static func &+(a: Self, b: Scalar) -> Self {
    return a &+ Self(repeating: b)
  }
  
  /// Returns the pointwise difference of the operands, wrapping on overflow.
  ///
  /// - Parameters:
  ///   - a: The left-hand side operand.
  ///   - b: The right-hand side operand.
  @_transparent
  public static func &-(a: Self, b: Scalar) -> Self {
    return a &- Self(repeating: b)
  }
  
  /// Returns the pointwise product of the operands, wrapping on overflow.
  ///
  /// - Parameters:
  ///   - a: The left-hand side operand.
  ///   - b: The right-hand side operand.
  @_transparent
  public static func &*(a: Self, b: Scalar) -> Self {
    return a &* Self(repeating: b)
  }
  
  /// Returns the pointwise quotient of the operands.
  ///
  /// - Parameters:
  ///   - a: The left-hand side operand.
  ///   - b: The right-hand side operand.
  @_transparent
  public static func /(a: Self, b: Scalar) -> Self {
    return a / Self(repeating: b)
  }
  
  /// Returns the pointwise remainder of the operands.
  ///
  /// - Parameters:
  ///   - a: The left-hand side operand.
  ///   - b: The right-hand side operand.
  @_transparent
  public static func %(a: Self, b: Scalar) -> Self {
    return a % Self(repeating: b)
  }
  
  /// Replaces `a` with the pointwise result of a bitwise AND operation on `a`
  /// and `b`.
  ///
  /// - Parameters:
  ///   - a: The left-hand side operand, which is updated with the result.
  ///   - b: The right-hand side operand.
  @_transparent
  public static func &=(a: inout Self, b: Self) {
    a = a & b
  }
  
  /// Replaces `a` with the pointwise result of a bitwise XOR operation on `a`
  /// and `b`.
  ///
  /// - Parameters:
  ///   - a: The left-hand side operand, which is updated with the result.
  ///   - b: The right-hand side operand.
  @_transparent
  public static func ^=(a: inout Self, b: Self) {
    a = a ^ b
  }
  
  /// Replaces `a` with the pointwise result of a bitwise OR operation on `a`
  /// and `b`.
  ///
  /// - Parameters:
  ///   - a: The left-hand side operand, which is updated with the result.
  ///   - b: The right-hand side operand.
  @_transparent
  public static func |=(a: inout Self, b: Self) {
    a = a | b
  }
  
  /// Replaces `a` with the result of shifting `a` left by `b`, masking the
  /// shift amount to the bit width of the element type.
  ///
  /// - Parameters:
  ///   - a: The left-hand side operand, which is updated with the result.
  ///   - b: The right-hand side operand.
  @_transparent
  public static func &<<=(a: inout Self, b: Self) {
    a = a &<< b
  }
  
  /// Replaces `a` with the result of shifting `a` right by `b`, masking the
  /// shift amount to the bit width of the element type.
  ///
  /// - Parameters:
  ///   - a: The left-hand side operand, which is updated with the result.
  ///   - b: The right-hand side operand.
  @_transparent
  public static func &>>=(a: inout Self, b: Self) {
    a = a &>> b
  }
  
  /// Replaces `a` with the pointwise sum of `a` and `b`, wrapping on overflow.
  ///
  /// - Parameters:
  ///   - a: The left-hand side operand, which is updated with the result.
  ///   - b: The right-hand side operand.
  @_transparent
  public static func &+=(a: inout Self, b: Self) {
    a = a &+ b
  }
  
  /// Replaces `a` with the pointwise difference of `a` and `b`, wrapping on
  /// overflow.
  ///
  /// - Parameters:
  ///   - a: The left-hand side operand, which is updated with the result.
  ///   - b: The right-hand side operand.
  @_transparent
  public static func &-=(a: inout Self, b: Self) {
    a = a &- b
  }
  
  /// Replaces `a` with the pointwise product of `a` and `b`, wrapping on
  /// overflow.
  ///
  /// - Parameters:
  ///   - a: The left-hand side operand, which is updated with the result.
  ///   - b: The right-hand side operand.
  @_transparent
  public static func &*=(a: inout Self, b: Self) {
    a = a &* b
  }
  
  /// Replaces `a` with the pointwise quotient of `a` and `b`.
  ///
  /// - Parameters:
  ///   - a: The left-hand side operand, which is updated with the result.
  ///   - b: The right-hand side operand.
  @_transparent
  public static func /=(a: inout Self, b: Self) {
    a = a / b
  }
  
  /// Replaces `a` with the pointwise remainder of `a` and `b`.
  ///
  /// - Parameters:
  ///   - a: The left-hand side operand, which is updated with the result.
  ///   - b: The right-hand side operand.
  @_transparent
  public static func %=(a: inout Self, b: Self) {
    a = a % b
  }
  
  /// Replaces `a` with the pointwise result of a bitwise AND operation on `a`
  /// and `b`.
  ///
  /// - Parameters:
  ///   - a: The left-hand side operand, which is updated with the result.
  ///   - b: The right-hand side operand.
  @_transparent
  public static func &=(a: inout Self, b: Scalar) {
    a = a & b
  }
  
  /// Replaces `a` with the pointwise result of a bitwise XOR operation on `a`
  /// and `b`.
  ///
  /// - Parameters:
  ///   - a: The left-hand side operand, which is updated with the result.
  ///   - b: The right-hand side operand.
  @_transparent
  public static func ^=(a: inout Self, b: Scalar) {
    a = a ^ b
  }
  
  /// Replaces `a` with the pointwise result of a bitwise OR operation on `a`
  /// and `b`.
  ///
  /// - Parameters:
  ///   - a: The left-hand side operand, which is updated with the result.
  ///   - b: The right-hand side operand.
  @_transparent
  public static func |=(a: inout Self, b: Scalar) {
    a = a | b
  }
  
  /// Replaces `a` with the result of shifting `a` left by `b`, masking the
  /// shift amount to the bit width of the element type.
  ///
  /// - Parameters:
  ///   - a: The left-hand side operand, which is updated with the result.
  ///   - b: The right-hand side operand.
  @_transparent
  public static func &<<=(a: inout Self, b: Scalar) {
    a = a &<< b
  }
  
  /// Replaces `a` with the result of shifting `a` right by `b`, masking the
  /// shift amount to the bit width of the element type.
  ///
  /// - Parameters:
  ///   - a: The left-hand side operand, which is updated with the result.
  ///   - b: The right-hand side operand.
  @_transparent
  public static func &>>=(a: inout Self, b: Scalar) {
    a = a &>> b
  }
  
  /// Replaces `a` with the pointwise sum of `a` and `b`, wrapping on overflow.
  ///
  /// - Parameters:
  ///   - a: The left-hand side operand, which is updated with the result.
  ///   - b: The right-hand side operand.
  @_transparent
  public static func &+=(a: inout Self, b: Scalar) {
    a = a &+ b
  }
  
  /// Replaces `a` with the pointwise difference of `a` and `b`, wrapping on
  /// overflow.
  ///
  /// - Parameters:
  ///   - a: The left-hand side operand, which is updated with the result.
  ///   - b: The right-hand side operand.
  @_transparent
  public static func &-=(a: inout Self, b: Scalar) {
    a = a &- b
  }
  
  /// Replaces `a` with the pointwise product of `a` and `b`, wrapping on
  /// overflow.
  ///
  /// - Parameters:
  ///   - a: The left-hand side operand, which is updated with the result.
  ///   - b: The right-hand side operand.
  @_transparent
  public static func &*=(a: inout Self, b: Scalar) {
    a = a &* b
  }
  
  /// Replaces `a` with the pointwise quotient of `a` and `b`.
  ///
  /// - Parameters:
  ///   - a: The left-hand side operand, which is updated with the result.
  ///   - b: The right-hand side operand.
  @_transparent
  public static func /=(a: inout Self, b: Scalar) {
    a = a / b
  }
  
  /// Replaces `a` with the pointwise remainder of `a` and `b`.
  ///
  /// - Parameters:
  ///   - a: The left-hand side operand, which is updated with the result.
  ///   - b: The right-hand side operand.
  @_transparent
  public static func %=(a: inout Self, b: Scalar) {
    a = a % b
  }
  
  /// Returns the pointwise sum of the operands.
  ///
  /// - Parameters:
  ///   - a: The left-hand side operand.
  ///   - b: The right-hand side operand.
  @available(*, unavailable, message: "integer vector types do not support checked arithmetic; use the wrapping operator '&+' instead")
  public static func +(a: Self, b: Self) -> Self {
    fatalError()
  }
  
  /// Returns the pointwise difference of the operands.
  ///
  /// - Parameters:
  ///   - a: The left-hand side operand.
  ///   - b: The right-hand side operand.
  @available(*, unavailable, message: "integer vector types do not support checked arithmetic; use the wrapping operator '&-' instead")
  public static func -(a: Self, b: Self) -> Self {
    fatalError()
  }
  
  /// Returns the pointwise product of the operands.
  ///
  /// - Parameters:
  ///   - a: The left-hand side operand.
  ///   - b: The right-hand side operand.
  @available(*, unavailable, message: "integer vector types do not support checked arithmetic; use the wrapping operator '&*' instead")
  public static func *(a: Self, b: Self) -> Self {
    fatalError()
  }
  
  /// Returns the pointwise sum of the operands.
  ///
  /// - Parameters:
  ///   - a: The left-hand side operand.
  ///   - b: The right-hand side operand.
  @available(*, unavailable, message: "integer vector types do not support checked arithmetic; use the wrapping operator '&+' instead")
  public static func +(a: Self, b: Scalar) -> Self {
    fatalError()
  }
  
  /// Returns the pointwise difference of the operands.
  ///
  /// - Parameters:
  ///   - a: The left-hand side operand.
  ///   - b: The right-hand side operand.
  @available(*, unavailable, message: "integer vector types do not support checked arithmetic; use the wrapping operator '&-' instead")
  public static func -(a: Self, b: Scalar) -> Self {
    fatalError()
  }
  
  /// Returns the pointwise product of the operands.
  ///
  /// - Parameters:
  ///   - a: The left-hand side operand.
  ///   - b: The right-hand side operand.
  @available(*, unavailable, message: "integer vector types do not support checked arithmetic; use the wrapping operator '&*' instead")
  public static func *(a: Self, b: Scalar) -> Self {
    fatalError()
  }
  
  /// Returns the pointwise sum of the operands.
  ///
  /// - Parameters:
  ///   - a: The left-hand side operand.
  ///   - b: The right-hand side operand.
  @available(*, unavailable, message: "integer vector types do not support checked arithmetic; use the wrapping operator '&+' instead")
  public static func +(a: Scalar, b: Self) -> Self {
    fatalError()
  }
  
  /// Returns the pointwise difference of the operands.
  ///
  /// - Parameters:
  ///   - a: The left-hand side operand.
  ///   - b: The right-hand side operand.
  @available(*, unavailable, message: "integer vector types do not support checked arithmetic; use the wrapping operator '&-' instead")
  public static func -(a: Scalar, b: Self) -> Self {
    fatalError()
  }
  
  /// Returns the pointwise product of the operands.
  ///
  /// - Parameters:
  ///   - a: The left-hand side operand.
  ///   - b: The right-hand side operand.
  @available(*, unavailable, message: "integer vector types do not support checked arithmetic; use the wrapping operator '&*' instead")
  public static func *(a: Scalar, b: Self) -> Self {
    fatalError()
  }
  
  /// Replaces `a` with the pointwise sum of `a` and `b`.
  ///
  /// - Parameters:
  ///   - a: The left-hand side operand, which is updated with the result.
  ///   - b: The right-hand side operand.
  @available(*, unavailable, message: "integer vector types do not support checked arithmetic; use the wrapping operator '&+=' instead")
  public static func +=(a: inout Self, b: Self) {
    fatalError()
  }
  
  /// Replaces `a` with the pointwise difference of `a` and `b`.
  ///
  /// - Parameters:
  ///   - a: The left-hand side operand, which is updated with the result.
  ///   - b: The right-hand side operand.
  @available(*, unavailable, message: "integer vector types do not support checked arithmetic; use the wrapping operator '&-=' instead")
  public static func -=(a: inout Self, b: Self) {
    fatalError()
  }
  
  /// Replaces `a` with the pointwise product of `a` and `b`.
  ///
  /// - Parameters:
  ///   - a: The left-hand side operand, which is updated with the result.
  ///   - b: The right-hand side operand.
  @available(*, unavailable, message: "integer vector types do not support checked arithmetic; use the wrapping operator '&*=' instead")
  public static func *=(a: inout Self, b: Self) {
    fatalError()
  }
  
  /// Replaces `a` with the pointwise sum of `a` and `b`.
  ///
  /// - Parameters:
  ///   - a: The left-hand side operand, which is updated with the result.
  ///   - b: The right-hand side operand.
  @available(*, unavailable, message: "integer vector types do not support checked arithmetic; use the wrapping operator '&+=' instead")
  public static func +=(a: inout Self, b: Scalar) {
    fatalError()
  }
  
  /// Replaces `a` with the pointwise difference of `a` and `b`.
  ///
  /// - Parameters:
  ///   - a: The left-hand side operand, which is updated with the result.
  ///   - b: The right-hand side operand.
  @available(*, unavailable, message: "integer vector types do not support checked arithmetic; use the wrapping operator '&-=' instead")
  public static func -=(a: inout Self, b: Scalar) {
    fatalError()
  }
  
  /// Replaces `a` with the pointwise product of `a` and `b`.
  ///
  /// - Parameters:
  ///   - a: The left-hand side operand, which is updated with the result.
  ///   - b: The right-hand side operand.
  @available(*, unavailable, message: "integer vector types do not support checked arithmetic; use the wrapping operator '&*=' instead")
  public static func *=(a: inout Self, b: Scalar) {
    fatalError()
  }
}

extension SIMD where Scalar: FloatingPoint {
  
  /// Returns the pointwise difference of the operands.
  ///
  /// - Parameter a: The operand.
  @_transparent
  public static prefix func -(a: Self) -> Self {
    return -1 * a
  }
  
  /// Returns the pointwise sum of the operands.
  ///
  /// - Parameters:
  ///   - a: The left-hand side operand.
  ///   - b: The right-hand side operand.
  @_transparent
  public static func +(a: Scalar, b: Self) -> Self {
    return Self(repeating: a) + b
  }
  
  /// Returns the pointwise difference of the operands.
  ///
  /// - Parameters:
  ///   - a: The left-hand side operand.
  ///   - b: The right-hand side operand.
  @_transparent
  public static func -(a: Scalar, b: Self) -> Self {
    return Self(repeating: a) - b
  }
  
  /// Returns the pointwise product of the operands.
  ///
  /// - Parameters:
  ///   - a: The left-hand side operand.
  ///   - b: The right-hand side operand.
  @_transparent
  public static func *(a: Scalar, b: Self) -> Self {
    return Self(repeating: a) * b
  }
  
  /// Returns the pointwise quotient of the operands.
  ///
  /// - Parameters:
  ///   - a: The left-hand side operand.
  ///   - b: The right-hand side operand.
  @_transparent
  public static func /(a: Scalar, b: Self) -> Self {
    return Self(repeating: a) / b
  }
  
  /// Returns the pointwise sum of the operands.
  ///
  /// - Parameters:
  ///   - a: The left-hand side operand.
  ///   - b: The right-hand side operand.
  @_transparent
  public static func +(a: Self, b: Scalar) -> Self {
    return a + Self(repeating: b)
  }
  
  /// Returns the pointwise difference of the operands.
  ///
  /// - Parameters:
  ///   - a: The left-hand side operand.
  ///   - b: The right-hand side operand.
  @_transparent
  public static func -(a: Self, b: Scalar) -> Self {
    return a - Self(repeating: b)
  }
  
  /// Returns the pointwise product of the operands.
  ///
  /// - Parameters:
  ///   - a: The left-hand side operand.
  ///   - b: The right-hand side operand.
  @_transparent
  public static func *(a: Self, b: Scalar) -> Self {
    return a * Self(repeating: b)
  }
  
  /// Returns the pointwise quotient of the operands.
  ///
  /// - Parameters:
  ///   - a: The left-hand side operand.
  ///   - b: The right-hand side operand.
  @_transparent
  public static func /(a: Self, b: Scalar) -> Self {
    return a / Self(repeating: b)
  }
  
  /// Replaces `a` with the pointwise sum of `a` and `b`.
  ///
  /// - Parameters:
  ///   - a: The left-hand side operand, which is updated with the result.
  ///   - b: The right-hand side operand.
  @_transparent
  public static func +=(a: inout Self, b: Self) {
    a = a + b
  }
  
  /// Replaces `a` with the pointwise difference of `a` and `b`.
  ///
  /// - Parameters:
  ///   - a: The left-hand side operand, which is updated with the result.
  ///   - b: The right-hand side operand.
  @_transparent
  public static func -=(a: inout Self, b: Self) {
    a = a - b
  }
  
  /// Replaces `a` with the pointwise product of `a` and `b`.
  ///
  /// - Parameters:
  ///   - a: The left-hand side operand, which is updated with the result.
  ///   - b: The right-hand side operand.
  @_transparent
  public static func *=(a: inout Self, b: Self) {
    a = a * b
  }
  
  /// Replaces `a` with the pointwise quotient of `a` and `b`.
  ///
  /// - Parameters:
  ///   - a: The left-hand side operand, which is updated with the result.
  ///   - b: The right-hand side operand.
  @_transparent
  public static func /=(a: inout Self, b: Self) {
    a = a / b
  }
  
  /// Replaces `a` with the pointwise sum of `a` and `b`.
  ///
  /// - Parameters:
  ///   - a: The left-hand side operand, which is updated with the result.
  ///   - b: The right-hand side operand.
  @_transparent
  public static func +=(a: inout Self, b: Scalar) {
    a = a + b
  }
  
  /// Replaces `a` with the pointwise difference of `a` and `b`.
  ///
  /// - Parameters:
  ///   - a: The left-hand side operand, which is updated with the result.
  ///   - b: The right-hand side operand.
  @_transparent
  public static func -=(a: inout Self, b: Scalar) {
    a = a - b
  }
  
  /// Replaces `a` with the pointwise product of `a` and `b`.
  ///
  /// - Parameters:
  ///   - a: The left-hand side operand, which is updated with the result.
  ///   - b: The right-hand side operand.
  @_transparent
  public static func *=(a: inout Self, b: Scalar) {
    a = a * b
  }
  
  /// Replaces `a` with the pointwise quotient of `a` and `b`.
  ///
  /// - Parameters:
  ///   - a: The left-hand side operand, which is updated with the result.
  ///   - b: The right-hand side operand.
  @_transparent
  public static func /=(a: inout Self, b: Scalar) {
    a = a / b
  }
  
  @_transparent
  public func addingProduct(_ a: Scalar, _ b: Self) -> Self {
    return self.addingProduct(Self(repeating: a), b)
  }
  
  @_transparent
  public func addingProduct(_ a: Self, _ b: Scalar) -> Self {
    return self.addingProduct(a, Self(repeating: b))
  }
  
  @_transparent
  public mutating func addProduct(_ a: Self, _ b: Self) {
    self = self.addingProduct(a, b)
  }
  
  @_transparent
  public mutating func addProduct(_ a: Scalar, _ b: Self) {
    self = self.addingProduct(a, b)
  }
  
  @_transparent
  public mutating func addProduct(_ a: Self, _ b: Scalar) {
    self = self.addingProduct(a, b)
  }
  
  @_transparent
  public mutating func formSquareRoot( ) {
    self = self.squareRoot()
  }
  
  @_transparent
  public mutating func round(_ rule: FloatingPointRoundingRule) {
    self = self.rounded(rule)
  }
}

extension SIMDMask {
  /// A vector mask that is the pointwise logical conjunction of the inputs.
  ///
  /// Equivalent to `a ? b : SIMDMask(repeating: false)`.
  ///
  /// - Parameters:
  ///   - a: The left-hand side operand.
  ///   - b: The right-hand side operand.
  @_transparent
  public static func .&(a: Bool, b: SIMDMask) -> SIMDMask {
    return SIMDMask(repeating: a) .& b
  }
  
  /// A vector mask that is the pointwise exclusive or of the inputs.
  ///
  /// Equivalent to `a ? .!b : b`.
  ///
  /// - Parameters:
  ///   - a: The left-hand side operand.
  ///   - b: The right-hand side operand.
  @_transparent
  public static func .^(a: Bool, b: SIMDMask) -> SIMDMask {
    return SIMDMask(repeating: a) .^ b
  }
  
  /// A vector mask that is the pointwise logical disjunction of the inputs.
  ///
  /// Equivalent to `a ? SIMDMask(repeating: true) : b`.
  ///
  /// - Parameters:
  ///   - a: The left-hand side operand.
  ///   - b: The right-hand side operand.
  @_transparent
  public static func .|(a: Bool, b: SIMDMask) -> SIMDMask {
    return SIMDMask(repeating: a) .| b
  }
  
  /// A vector mask that is the pointwise logical conjunction of the inputs.
  ///
  /// Equivalent to `b ? a : SIMDMask(repeating: false)`.
  ///
  /// - Parameters:
  ///   - a: The left-hand side operand.
  ///   - b: The right-hand side operand.
  @_transparent
  public static func .&(a: SIMDMask, b: Bool) -> SIMDMask {
    return a .& SIMDMask(repeating: b)
  }
  
  /// A vector mask that is the pointwise exclusive or of the inputs.
  ///
  /// Equivalent to `b ? .!a : a`.
  ///
  /// - Parameters:
  ///   - a: The left-hand side operand.
  ///   - b: The right-hand side operand.
  @_transparent
  public static func .^(a: SIMDMask, b: Bool) -> SIMDMask {
    return a .^ SIMDMask(repeating: b)
  }
  
  /// A vector mask that is the pointwise logical disjunction of the inputs.
  ///
  /// Equivalent to `b ? SIMDMask(repeating: true) : a`
  ///
  /// - Parameters:
  ///   - a: The left-hand side operand.
  ///   - b: The right-hand side operand.
  @_transparent
  public static func .|(a: SIMDMask, b: Bool) -> SIMDMask {
    return a .| SIMDMask(repeating: b)
  }
  
  /// Replaces `a` with the pointwise logical conjunction of `a` and `b`.
  ///
  /// Equivalent to:
  /// ```
  /// for i in a.indices {
  ///   a[i] = a[i] && b[i]
  /// }
  /// ```
  ///
  /// - Parameters:
  ///   - a: The left-hand side operand, which is updated with the result.
  ///   - b: The right-hand side operand.
  @_transparent
  public static func .&=(a: inout SIMDMask, b: SIMDMask) {
    a = a .& b
  }
  
  /// Replaces `a` with the pointwise exclusive or of `a` and `b`.
  ///
  /// Equivalent to:
  /// ```
  /// for i in a.indices {
  ///   a[i] = a[i] != b[i]
  /// }
  /// ```
  ///
  /// - Parameters:
  ///   - a: The left-hand side operand, which is updated with the result.
  ///   - b: The right-hand side operand.
  @_transparent
  public static func .^=(a: inout SIMDMask, b: SIMDMask) {
    a = a .^ b
  }
  
  /// Replaces `a` with the pointwise logical disjunction of `a` and `b`.
  ///
  /// Equivalent to:
  /// ```
  /// for i in a.indices {
  ///   a[i] = a[i] || b[i]
  /// }
  /// ```
  ///
  /// - Parameters:
  ///   - a: The left-hand side operand, which is updated with the result.
  ///   - b: The right-hand side operand.
  @_transparent
  public static func .|=(a: inout SIMDMask, b: SIMDMask) {
    a = a .| b
  }
  
  /// Replaces `a` with the pointwise logical conjunction of `a` and `b`.
  ///
  /// Equivalent to:
  /// ```
  /// if !b { a = SIMDMask(repeating: false) }
  /// ```
  ///
  /// - Parameters:
  ///   - a: The left-hand side operand, which is updated with the result.
  ///   - b: The right-hand side operand.
  @_transparent
  public static func .&=(a: inout SIMDMask, b: Bool) {
    a = a .& b
  }
  
  /// Replaces `a` with the pointwise exclusive or of `a` and `b`.
  ///
  /// Equivalent to:
  /// ```
  /// if b { a = .!a }
  /// ```
  ///
  /// - Parameters:
  ///   - a: The left-hand side operand, which is updated with the result.
  ///   - b: The right-hand side operand.
  @_transparent
  public static func .^=(a: inout SIMDMask, b: Bool) {
    a = a .^ b
  }
  
  /// Replaces `a` with the pointwise logical disjunction of `a` and `b`.
  ///
  /// Equivalent to:
  /// ```
  /// if b { a = SIMDMask(repeating: true) }
  /// ```
  ///
  /// - Parameters:
  ///   - a: The left-hand side operand, which is updated with the result.
  ///   - b: The right-hand side operand.
  @_transparent
  public static func .|=(a: inout SIMDMask, b: Bool) {
    a = a .| b
  }
}

/// True if any lane of mask is true.
@export(implementation)
@_transparent
public func any<Storage>(_ mask: SIMDMask<Storage>) -> Bool {
  return mask._storage.min() < 0
}

/// True if every lane of mask is true.
@export(implementation)
@_transparent
public func all<Storage>(_ mask: SIMDMask<Storage>) -> Bool {
  return mask._storage.max() < 0
}

/// The lanewise minimum of two vectors.
///
/// Each element of the result is the minimum of the corresponding elements
/// of the inputs.
@export(implementation)
public func pointwiseMin<T>(_ a: T, _ b: T) -> T
where T: SIMD, T.Scalar: Comparable {
  var result = T()
  for i in result.indices {
    result[i] = min(a[i], b[i])
  }
  return result
}

/// The lanewise maximum of two vectors.
///
/// Each element of the result is the minimum of the corresponding elements
/// of the inputs.
@export(implementation)
public func pointwiseMax<T>(_ a: T, _ b: T) -> T
where T: SIMD, T.Scalar: Comparable {
  var result = T()
  for i in result.indices {
    result[i] = max(a[i], b[i])
  }
  return result
}


/// The lanewise minimum of two vectors.
///
/// Each element of the result is the minimum of the corresponding elements
/// of the inputs.
@export(implementation)
public func pointwiseMin<T>(_ a: T, _ b: T) -> T
where T: SIMD, T.Scalar: FloatingPoint {
  var result = T()
  for i in result.indices {
    result[i] = T.Scalar.minimum(a[i], b[i])
  }
  return result
}

/// The lanewise maximum of two vectors.
///
/// Each element of the result is the maximum of the corresponding elements
/// of the inputs.
@export(implementation)
public func pointwiseMax<T>(_ a: T, _ b: T) -> T
where T: SIMD, T.Scalar: FloatingPoint {
  var result = T()
  for i in result.indices {
    result[i] = T.Scalar.maximum(a[i], b[i])
  }
  return result
}

// Break the ambiguity between AdditiveArithmetic and SIMD for += and -=
extension SIMD where Self: AdditiveArithmetic, Self.Scalar: FloatingPoint {
  /// Replaces `a` with the pointwise sum of `a` and `b`.
  ///
  /// - Parameters:
  ///   - a: The left-hand side operand, which is updated with the result.
  ///   - b: The right-hand side operand.
  @export(implementation)
  public static func +=(a: inout Self, b: Self) {
    a = a + b
  }

  /// Replaces `a` with the pointwise difference of `a` and `b`.
  ///
  /// - Parameters:
  ///   - a: The left-hand side operand, which is updated with the result.
  ///   - b: The right-hand side operand.
  @export(implementation)
  public static func -=(a: inout Self, b: Self) {
    a = a - b
  }
}
