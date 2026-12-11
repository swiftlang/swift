//===----------------------------------------------------------------------===//
//
// This source file is part of the Swift.org open source project
//
// Copyright (c) 2014 - 2026 Apple Inc. and the Swift project authors
// Licensed under Apache License v2.0 with Runtime Library Exception
//
// See https://swift.org/LICENSE.txt for license information
// See https://swift.org/CONTRIBUTORS.txt for the list of Swift project authors
//
//===----------------------------------------------------------------------===//

import SwiftShims

fileprivate struct DynamicCastFlags {
  static let Default           = UInt(bitPattern: 0x0)
  static let Unconditional     = UInt(bitPattern: 0x1)
  static let TakeOnSuccess     = UInt(bitPattern: 0x2)
  static let DestroyOnFailure  = UInt(bitPattern: 0x4)
}

struct ValueWitnessFlags {
  static let IsNonInline = UInt32(0x00020000)
  static let IsNonCopyable = UInt32(0x00800000)
}

/// The mangled name stored in the header of Embedded Swift type metadata, or
/// nil if the metadata is unique.
///
/// A type's metadata can be emitted by more than one module, so the same type
/// can have several metadata records. Each such non-unique record stores the
/// type's mangled name two words before its address point (see
/// `MetadataAdjustmentIndex::EmbeddedWithExistentials` in IRGen).
@inline(__always)
internal func _embeddedMetadataTypeName(
  _ metadata: UnsafeRawPointer
) -> UnsafePointer<UInt8>? {
  unsafe metadata.load(
    fromByteOffset: -2 * MemoryLayout<UnsafeRawPointer>.size,
    as: UnsafePointer<UInt8>?.self)
}

/// Whether two type metadata pointers denote the same type.
///
/// Unique metadata is identified by its address. Non-unique metadata is
/// identified by its mangled name. A type has either unique or non-unique
/// metadata, so names only need to be compared if both have one.
@c
public func swift_isSameTypeMetadata(
  _ lhs: UnsafeRawPointer,
  _ rhs: UnsafeRawPointer
) -> Bool {
  if unsafe lhs == rhs {
    return true
  }
  guard let lhsName = unsafe _embeddedMetadataTypeName(lhs),
        let rhsName = unsafe _embeddedMetadataTypeName(rhs) else {
    return false
  }
  var i = 0
  while true {
    let c = unsafe lhsName[i]
    let d = unsafe rhsName[i]
    if c != d {
      return false
    }
    if c == 0 {
      return true
    }
    i &+= 1
  }
}

/// A hash of the type that `metadata` denotes, consistent with
/// `swift_isSameTypeMetadata`.
internal func _embeddedTypeMetadataHash(
  _ metadata: UnsafeRawPointer,
  into hasher: inout Hasher
) {
  guard let name = unsafe _embeddedMetadataTypeName(metadata) else {
    hasher.combine(UInt(bitPattern: metadata))
    return
  }
  var i = 0
  while true {
    let c = unsafe name[i]
    if c == 0 {
      break
    }
    hasher.combine(c)
    i &+= 1
  }
}

/// The representation of an existential type, which describes its layout it
/// memory.
enum ExistentialTypeRepresentation: UInt8 {
  /// An opaque existential, which has a 3-word buffer followed by the type
  /// metadata.
  case opaque = 0

  /// A class-bound existential, which stores the object.
  case `class` = 1

  /// An error existential, i.e., `any Error`, which stores a boxed error.
  case error = 2

  /// Given an address of an existential value that has the representation
  /// described by `self`, project to the stored metadata and value.
  func project(
    _ existentialRaw: UnsafeRawPointer
  ) -> (metadata: UnsafeRawPointer, value: UnsafeRawPointer) {
    // Extract the metadata pointer.
    let existential = unsafe existentialRaw.assumingMemoryBound(to: UnsafeRawPointer.self)
    switch self {
    case .opaque:
      // For an opaque existential, there is a 3-word buffer followed by the
      // metadata. If the value is stored out-of-line, word 0 holds a pointer to
      // a heap box instead.
      let storedMetadata = unsafe existential[3]
      return unsafe (
        metadata: storedMetadata,
        value: projectOpaqueValue(existentialRaw, storedMetadata: storedMetadata)
      )

    case .class:
      /// For a class-bound existential, the payload is the object itself and
      /// the metadata is available within the object.
      let object = unsafe existential[0]
      return unsafe (
        metadata: unsafe object.assumingMemoryBound(to: UnsafeRawPointer.self)
          .pointee,
        value: object
      )
    
    case .error:
      /// For an 'any Error' existential, we have an error box containing the
      /// metadata and the value.
      let (type, _, value) = unsafe _errorBoxContents(UnsafeRawPointer(existential[0]))
      return unsafe (metadata: type, value: value)
    }
  }

  /// Project the value address from an opaque existential, handling both
  /// inline storage and non-inline (heap-boxed) storage.
  private func projectOpaqueValue(
    _ existentialRaw: UnsafeRawPointer,
    storedMetadata: UnsafeRawPointer
  ) -> UnsafeRawPointer {
    let flags = unsafe UInt32(_swift_embedded_metadata_get_vwt_flags(
        UnsafeMutableRawPointer(mutating: storedMetadata)))
    if flags & ValueWitnessFlags.IsNonInline != 0 {
      // Non-inline: word 0 is a box pointer; project through to the value.
      let box = unsafe existentialRaw.assumingMemoryBound(to: UnsafeRawPointer.self)[0]
      let alignMask = Int(unsafe _swift_embedded_metadata_get_align_mask(
        UnsafeMutableRawPointer(mutating: storedMetadata)))
      let startOfValue = unsafe (MemoryLayout<HeapObject>.size + alignMask) & ~alignMask
      return unsafe box.advanced(by: startOfValue)
    }
    // Inline: value starts at word 0 of the existential buffer.
    return unsafe existentialRaw
  }
}

/// Describes the different kinds of metadata.
enum MetadataKind: Equatable {
  /// The type is a class.
  case `class`

  /// The type is a struct.
  case `struct`

  /// The type is an enum.
  case `enum`

  /// The type is an Optional. Its metadata records the payload's metadata.
  case optional

  /// The type is an existential with the given representation.
  case existential(ExistentialTypeRepresentation)

  /// Given a pointer to metadata, figure out its kind.
  init?(metadata: UnsafeRawPointer) {
    // The kinds here match those in swift/ABI/MetadataKind.def.
    let addrOfMetadataKind = unsafe metadata.assumingMemoryBound(to: UInt.self)
    let kind = unsafe addrOfMetadataKind.pointee
    switch kind {
    case 0: self = .class
    case 0 | Self.metadataKindIsNonHeap: self = .struct
    case 1 | Self.metadataKindIsNonHeap: self = .enum
    case 2 | Self.metadataKindIsNonHeap: self = .optional
 
    case 3 | Self.metadataKindIsNonHeap | Self.metadataKindIsRuntimePrivate:
      let rawRepr = unsafe (addrOfMetadataKind + 1).pointee
      if let rawRepr8 = UInt8(exactly: rawRepr),
         let repr = ExistentialTypeRepresentation(rawValue: rawRepr8) {
        self = .existential(repr)
      } else {
        return nil
      }
 
    default:
      if kind > Self.lastEnumerated {
        self = .class
      } else {
        return nil
      }
    }
  }

  /// Metadata that represents something that isn't a type.
  static let metadataKindIsNonType: UInt = 0x400

  /// Metadata that represents something that isn't always stored on the heap.
  static let metadataKindIsNonHeap: UInt = 0x200

  /// Metadata that is private to the ABI-stable runtime.
  static let metadataKindIsRuntimePrivate: UInt = 0x100

  /// The last enumerated value for the metadata. Any value greater than this is
  /// considered a class.
  static let lastEnumerated = 0x7FF
}

@_silgen_name("swift_isClassType")
@used
public func swift_isClassType(metadata: UnsafeRawPointer) -> Bool {
  if let kind = unsafe MetadataKind(metadata: metadata) {
    return kind == .class
  }

  return false
}


func projectHeapObject(_ exist: UnsafeRawPointer) -> UnsafeRawPointer{
  return unsafe exist.assumingMemoryBound(to: UnsafeRawPointer.self).pointee
}

/// The result of performing a dynamic cast.
private enum DynamicCastResult {
  /// The cast failed.
  case failure

  /// The cast succeeded by copying the source. The source is still valid.
  case successViaCopy

  /// The cast succeeded by taking from the source. The source is now
  /// uninitialized.
  case successViaTake

  /// The cast would succeed. Only returned for a test (a nil destination);
  /// nothing was produced and the source is unchanged.
  case testSuccess
}

/// Attempt to perform a dynamic cast from src to dst, where we have information
/// about the metadata for each.  If `dst` is nil, then this only checks
/// whether the cast would succeed without producing any result.
private func tryCast(
  dst: UnsafeMutableRawPointer?,
  dstMetadata: UnsafeRawPointer,
  src: UnsafeMutableRawPointer,
  srcMetadata: UnsafeRawPointer,
  takeOnSuccess: Bool,
) -> DynamicCastResult {
  // If types match exactly, the cast succeeds. We just move/copy the data.
  if unsafe swift_isSameTypeMetadata(srcMetadata, dstMetadata) {
    guard let dst = unsafe dst else {
      return .testSuccess
    }
    switch takeOnSuccess {
    case true:
      unsafe _swift_embedded_metadata_initialize_with_take(
        srcMetadata,
        dst,
        UnsafeMutableRawPointer(mutating: src)
      )
      return .successViaTake

    case false:
      unsafe _swift_embedded_metadata_initialize_with_copy(
        srcMetadata,
        dst,
        src
      )
      return .successViaCopy
    }
  }

  // If we can't figure out the source metadata kind, only the exact match
  // above can result in a successful cast, so fail quickly.
  guard let srcMetadataKind = unsafe MetadataKind(metadata: srcMetadata) else {
    return .failure
  }

  switch srcMetadataKind {
  case .existential(let repr):
    // Project the existential, then try to cast it.
    // Note that we can only "take" on success if the projection didn't change
    // the address. Otherwise, we would be destroying an inner object. The
    // exception is a non-`Copyable` payload, which can't be copied: take it
    // out of its box, and free the box below.
    let (srcInnerMetadata, srcInner) = unsafe repr.project(src)
    let srcIsInline = unsafe src == srcInner
    let srcInnerIsNoncopyable = unsafe UInt32(
      _swift_embedded_metadata_get_vwt_flags(
        UnsafeMutableRawPointer(mutating: srcInnerMetadata)))
      & ValueWitnessFlags.IsNonCopyable != 0
    let result = unsafe tryCast(
      dst: dst,
      dstMetadata: dstMetadata,
      src: UnsafeMutableRawPointer(mutating: srcInner),
      srcMetadata: srcInnerMetadata,
      takeOnSuccess: takeOnSuccess && (srcIsInline || srcInnerIsNoncopyable)
    )

    // If we moved the payload out of the box of an opaque existential, the
    // box itself still needs to be freed. Only compiled code knows how it was
    // allocated, so use the helper that the compiler defines for that.
    if case .successViaTake = result, !srcIsInline, repr == .opaque {
      unsafe __swift_deallocate_boxed_opaque_existential_0(src)
    }
    return result

  case .optional:
    // Unwrap the source: `nil` fails, and `.some(x)` casts `x`, which is stored
    // at the Optional's own address. (The destination isn't an Optional of the
    // same type -- that matched exactly above -- and Embedded Swift has no
    // conformances to look up, so unwrapping first is what the full runtime's
    // tryCastUnwrappingOptionalSource() does too.)
    let srcPayloadMetadata = unsafe srcMetadata
      .assumingMemoryBound(to: UnsafeRawPointer.self)[1]
    if unsafe _swift_embedded_metadata_get_enum_tag_single_payload(
         srcPayloadMetadata, src, 1) != 0 {
      return .failure
    }
    return unsafe tryCast(
      dst: dst,
      dstMetadata: dstMetadata,
      src: src,
      srcMetadata: srcPayloadMetadata,
      takeOnSuccess: takeOnSuccess
    )

  case .class:
    // If the destination is not a class, this cannot succeed.
    guard unsafe MetadataKind(metadata: dstMetadata) == .class else {
      return .failure
    }

    // Attempt to perform the class downcast.
    let srcObject = unsafe projectHeapObject(src)
    guard let resultObject = unsafe swift_dynamicCastClass(
      object: srcObject,
      targetMetadata: dstMetadata
    ) else {
      return .failure
    }
    guard let dst = unsafe dst else {
      return .testSuccess
    }

    // Success! Write the resulting object into the destination.
    unsafe UnsafeMutableRawPointer(mutating: dst)
        .assumingMemoryBound(to: UnsafeRawPointer.self).pointee = resultObject

    // Adjust reference counting if needed.
    switch takeOnSuccess {
    case true:
      return .successViaTake

    case false:
      // The dynamic cast operation is +0, so perform an extra retain on the
      // result object when we were asked to copy.
      swift_retain(object: resultObject._rawValue)
      return .successViaCopy
    }

  default:
    // We handled equivalence above. There are no other subtyping relations
    // permitted in Embedded Swift.
    return .failure
  }
}

@c
public func swift_dynamicCast(
  _ dest: UnsafeMutableRawPointer?, /* points to a concrete type */
  _ src: UnsafeMutableRawPointer, /* points to an existential or class */
  _ srcMetadata: UnsafeRawPointer,
  _ dstMetadata: UnsafeRawPointer,
  _ flags: UInt
) -> Bool {

  let isUnconditionalCast : Bool = (flags & DynamicCastFlags.Unconditional) != 0
  let isTakeOnSuccess : Bool = (flags & DynamicCastFlags.TakeOnSuccess) != 0
  let isDestroyOnFailure : Bool =
    (flags & DynamicCastFlags.DestroyOnFailure) != 0

  // A nil destination means "test only" to tryCast(), so ensure we pass a
  // non-nil one. The address of a zero-sized type may be null.
  var zeroSizedScratch: UInt = 0
  let castResult = withUnsafeMutablePointer(to: &zeroSizedScratch) {
    scratch in
    let dst = unsafe dest ?? UnsafeMutableRawPointer(scratch)
    return unsafe tryCast(
      dst: dst,
      dstMetadata: dstMetadata,
      src: src,
      srcMetadata: srcMetadata,
      takeOnSuccess: isTakeOnSuccess
    )
  }

  switch castResult {
  case .failure:
    if isUnconditionalCast {
      fatalError("failed cast")
    }

    if isDestroyOnFailure {
      unsafe _swift_embedded_metadata_destroy(srcMetadata, src)
    }

    return false

  case .successViaCopy:
    // If we were asked to do a take, but ended up having to copy, destroy the
    // original source.
    if isTakeOnSuccess {
      unsafe _swift_embedded_metadata_destroy(
        UnsafeRawPointer(srcMetadata),
        UnsafeMutableRawPointer(src)
      )
    }

    return true

  case .successViaTake:
    return true

  case .testSuccess:
    // Unreachable: the destination is non-nil by the time tryCast() sees it,
    // and only a nil destination asks for a test.
    fatalError("swift_dynamicCast: a cast with a destination reported a test")
  }
}

/// Answer whether a cast of src to dstMetadata would succeed, as for
/// swift_dynamicCast, but without producing a result: src is only read, and
/// is left as it was whatever the answer.
@c
public func swift_dynamicCastTest(
  _ src: UnsafeRawPointer, /* points to an existential or class */
  _ srcMetadata: UnsafeRawPointer,
  _ dstMetadata: UnsafeRawPointer,
  _ flags: UInt
) -> Bool {
  // Take/destroy flags are meaningless for a test, and there is no value for
  // an unconditional cast to produce.
  let castResult = unsafe tryCast(
    dst: nil,
    dstMetadata: dstMetadata,
    src: UnsafeMutableRawPointer(mutating: src),
    srcMetadata: srcMetadata,
    takeOnSuccess: false
  )

  switch castResult {
  case .failure:
    return false
  case .testSuccess:
    return true
  case .successViaCopy, .successViaTake:
    fatalError("swift_dynamicCastTest: a test produced a value")
  }
}

@c
public func swift_dynamicCastClass(
  object: UnsafeRawPointer,
  targetMetadata: UnsafeRawPointer
) -> UnsafeRawPointer? {
  let sourceObj = unsafe object.assumingMemoryBound(to: HeapObject.self)
  var type = unsafe _swift_embedded_get_heap_object_metadata_pointer(
    UnsafeMutableRawPointer(mutating: sourceObj)
  ).assumingMemoryBound(to: ClassMetadata.self)
  while unsafe !swift_isSameTypeMetadata(UnsafeRawPointer(type), targetMetadata) {
    guard let superType = unsafe type.pointee.superclassMetadata else {
      return nil
    }
    unsafe type = UnsafePointer(superType)
  }
  return unsafe object
}

@c
public func swift_dynamicCastClassUnconditional(
    object: UnsafeMutableRawPointer,
    targetMetadata: UnsafeRawPointer,
    file: UnsafePointer<CChar>,
    line: CUnsignedInt,
    column: CUnsignedInt
) -> UnsafeRawPointer {
  guard let result = unsafe swift_dynamicCastClass(object: object, targetMetadata: targetMetadata) else {
    fatalError("failed cast")
  }
  return unsafe result
}
