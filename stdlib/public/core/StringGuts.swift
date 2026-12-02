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

//
// StringGuts is a parameterization over String's representations. It provides
// functionality and guidance for efficiently working with Strings.
//
@frozen
@_addressableForDependencies
public // SPI(corelibs-foundation)
struct _StringGuts: @unchecked Sendable {
  @usableFromInline
  internal var _object: _StringObject

  @inlinable @inline(__always)
  internal init(_ object: _StringObject) {
    self._object = object
    _invariantCheck()
  }

  // Empty string
  @inlinable @inline(__always)
  init() {
    self.init(_StringObject(empty: ()))
  }
}

// Raw
extension _StringGuts {
  @inlinable @inline(__always)
  internal var rawBits: _StringObject.RawBitPattern {
    return _object.rawBits
  }
}

// Creation
extension _StringGuts {
  @inlinable @inline(__always)
  internal init(_ smol: _SmallString) {
    self.init(_StringObject(smol))
  }

  @inlinable @inline(__always)
  internal init(_ bufPtr: UnsafeBufferPointer<UInt8>, isASCII: Bool) {
    unsafe self.init(_StringObject(immortal: bufPtr, isASCII: isASCII))
  }

  @inlinable @inline(__always)
  internal init(
    _ bufPtr: UnsafeBufferPointer<UInt8>, isASCII: Bool, isNFC: Bool
  ) {
    unsafe self.init(
      _StringObject(immortal: bufPtr, isASCII: isASCII, isNFC: isNFC))
  }

  @inline(__always)
  internal init(_ storage: __StringStorage) {
    self.init(_StringObject(storage))
  }

  internal init(_ storage: __SharedStringStorage) {
    self.init(_StringObject(storage))
  }
  
#if !$Embedded
internal init(
  constantCocoa cocoa: AnyObject,
  providesFastUTF8: Bool,
  isASCII: Bool,
  length: Int
) {
  self.init(_StringObject(
    constantCocoa: cocoa,
    providesFastUTF8: providesFastUTF8,
    isASCII: isASCII,
    length: length))
}
#endif

  #if !$Embedded
  internal init(
    cocoa: AnyObject, providesFastUTF8: Bool, isASCII: Bool, length: Int
  ) {
    self.init(_StringObject(
      cocoa: cocoa,
      providesFastUTF8: providesFastUTF8,
      isASCII: isASCII,
      length: length))
  }
  #endif
}

// Queries
extension _StringGuts {
  // The number of code units
  @inlinable @inline(__always)
  internal var count: Int { return _object.count }

  @inlinable @inline(__always)
  internal var isEmpty: Bool { return count == 0 }

  @inlinable @inline(__always)
  internal var isSmall: Bool { return _object.isSmall }

  @inline(__always)
  internal var isSmallASCII: Bool {
    return _object.isSmall && _object.smallIsASCII
  }

  @inlinable @inline(__always)
  internal var asSmall: _SmallString {
    return _SmallString(_object)
  }

  @inlinable @inline(__always)
  internal var isASCII: Bool  {
    return _object.isASCII
  }

  @inlinable @inline(__always)
  internal var isFastASCII: Bool  {
    return isFastUTF8 && _object.isASCII
  }

  @inline(__always)
  internal var isNFC: Bool { return _object.isNFC }

  @inline(__always)
  internal var isNFCFastUTF8: Bool {
    // TODO(String micro-performance): Consider a dedicated bit for this
    return _object.isNFC && isFastUTF8
  }

  internal var hasNativeStorage: Bool { return _object.hasNativeStorage }

  internal var hasSharedStorage: Bool { return _object.hasSharedStorage }

  // Whether this string has breadcrumbs
  internal var hasBreadcrumbs: Bool {
    return hasSharedStorage
      || (hasNativeStorage && _object.withNativeStorage { $0.hasBreadcrumbs })
  }
  
  internal var hasOneCrumb: Bool {
    return hasNativeStorage && _object.withNativeStorage { $0.hasOneCrumb }
  }
}

//
extension _StringGuts {
  // Whether we can provide fast access to contiguous UTF-8 code units
#if _runtime(_ObjC)
  @_transparent
  @inlinable
  internal var isFastUTF8: Bool { return _fastPath(_object.providesFastUTF8) }
#else
  // A `String` is only ever foreign (non-fast) when it wraps a UTF-16
  // `NSString`, which requires the Objective-C runtime. Without it every
  // `String` is small, native, or shared -- all fast UTF-8 -- so folding this
  // to a compile-time `true` lets the optimizer discard the foreign
  // fallbacks (and the UTF-16 breadcrumb machinery they reference).
  //
  // Deliberately `@inline(always)` rather than `@_transparent`: transparent
  // functions are inlined before the diagnostic unreachable-code pass, which
  // would then see the literal `true` and warn "will never be executed" on the
  // foreign fallback after every `if isFastUTF8 { ... }` in the stdlib.
  // `@inline(always)` is still guaranteed to inline (even at -Onone), but runs
  // at the end of the mandatory diagnostic pipeline, after that check.
  @inlinable @inline(always)
  internal var isFastUTF8: Bool { return true }
#endif

  // A String which does not provide fast access to contiguous UTF-8 code units
  @inlinable @inline(__always)
  internal var isForeign: Bool {
#if _runtime(_ObjC)
    return _slowPath(_object.isForeign)
#else
    // See `isFastUTF8`: no Objective-C runtime means no foreign strings.
    return false
#endif
  }

  @export(implementation) @inline(__always)
  @safe
  internal func withFastUTF8<R, E: Error>(
    _ f: (UnsafeBufferPointer<UInt8>) throws(E) -> R
  ) throws(E) -> R {
    _internalInvariant(isFastUTF8)

    if self.isSmall { return try _SmallString(_object).withUTF8(f) }

    defer { _fixLifetime(self) }
    return try unsafe f(_object.fastUTF8)
  }

#if !hasFeature(Embedded)
  @_spi(SwiftStdlibLegacyABI) @available(swift, obsoleted: 1)
  @abi(
    func withFastUTF8<R>(
      _ f: (UnsafeBufferPointer<UInt8>) throws -> R
    ) throws -> R
  )
  @usableFromInline
  internal func __rethrows_withFastUTF8<R>(
    _ f: (UnsafeBufferPointer<UInt8>) throws -> R
  ) throws -> R {
    return try self.withFastUTF8(f)
  }
#endif // !hasFeature(Embedded)

  @export(implementation) @inline(__always)
  @safe
  internal func withFastUTF8<R, E: Error>(
    range: Range<Int>,
    _ f: (UnsafeBufferPointer<UInt8>) throws(E) -> R
  ) throws(E) -> R {
    return try self.withFastUTF8 { wholeUTF8 throws(E) in
      return try unsafe f(unsafe UnsafeBufferPointer(rebasing: wholeUTF8[range]))
    }
  }

#if !hasFeature(Embedded)
  @_spi(SwiftStdlibLegacyABI) @available(swift, obsoleted: 1)
  @abi(
    func withFastUTF8<R>(
      range: Range<Int>,
      _ f: (UnsafeBufferPointer<UInt8>) throws -> R
    ) throws -> R
  )
  @usableFromInline
  internal func __rethrows_withFastUTF8<R>(
    range: Range<Int>,
    _ f: (UnsafeBufferPointer<UInt8>) throws -> R
  ) throws -> R {
    return try self.withFastUTF8(range: range, f)
  }
#endif // !hasFeature(Embedded)

  @export(implementation) @inline(__always)
  internal func withFastCChar<R, E: Error>(
    _ f: (UnsafeBufferPointer<CChar>) throws(E) -> R
  ) throws(E) -> R {
    return try self.withFastUTF8 { utf8 throws(E) in
      return try unsafe utf8.withMemoryRebound(to: CChar.self, f)
    }
  }

#if !hasFeature(Embedded)
  @_spi(SwiftStdlibLegacyABI) @available(swift, obsoleted: 1)
  @abi(
    func withFastCChar<R>(
      _ f: (UnsafeBufferPointer<CChar>) throws -> R
    ) throws -> R
  )
  @usableFromInline
  internal func __rethrows_withFastCChar<R>(
    _ f: (UnsafeBufferPointer<CChar>) throws -> R
  ) throws -> R {
    return try unsafe self.withFastCChar(f)
  }
#endif // !hasFeature(Embedded)
}

// Internal invariants
extension _StringGuts {
  #if !INTERNAL_CHECKS_ENABLED
  @inlinable @inline(__always) internal func _invariantCheck() {}
  #else
  @usableFromInline @inline(never) @_effects(releasenone)
  internal func _invariantCheck() {
    #if _pointerBitWidth(_64)
    _internalInvariant(MemoryLayout<String>.size == 16, """
    the runtime is depending on this, update Reflection.mm and \
    this if you change it
    """)
    #elseif _pointerBitWidth(_32) || _pointerBitWidth(_16)
    _internalInvariant(MemoryLayout<String>.size == 12, """
    the runtime is depending on this, update Reflection.mm and \
    this if you change it
    """)
    #else
    #error("Unknown platform")
    #endif
  }
  #endif // INTERNAL_CHECKS_ENABLED

  internal func _dump() { _object._dump() }
}

// C String interop
extension _StringGuts {
  @export(implementation) @inline(__always) // fast-path: already C-string compatible
  internal func withCString<Result, E: Error>(
    _ body: (UnsafePointer<Int8>) throws(E) -> Result
  ) throws(E) -> Result {
    if _slowPath(!_object.isFastZeroTerminated) {
      return try unsafe _slowWithCString(body)
    }

    return try unsafe self.withFastCChar { cchar throws(E) in
      return try unsafe body(cchar.baseAddress._unsafelyUnwrappedUnchecked)
    }
  }

#if !hasFeature(Embedded)
  @_spi(SwiftStdlibLegacyABI) @available(swift, obsoleted: 1)
  @abi(
    func withCString<Result>(
      _ body: (UnsafePointer<Int8>) throws -> Result
    ) throws -> Result
  )
  @usableFromInline
  internal func __rethrows_withCString<Result>(
    _ body: (UnsafePointer<Int8>) throws -> Result
  ) throws -> Result {
    return try unsafe self.withCString(body)
  }
#endif // !hasFeature(Embedded)

  @inline(never) // slow-path
  @export(implementation)
  internal func _slowWithCString<Result, E: Error>(
    _ body: (UnsafePointer<Int8>) throws(E) -> Result
  ) throws(E) -> Result {
    _internalInvariant(!_object.isFastZeroTerminated)
    return try String(self).utf8CString.withUnsafeBufferPointer { buffer throws(E) in
      let ptr = unsafe buffer.baseAddress._unsafelyUnwrappedUnchecked
      return try unsafe body(ptr)
    }
  }
  
#if !hasFeature(Embedded)
  @_spi(SwiftStdlibLegacyABI) @available(swift, obsoleted: 1)
  @abi(
    func _slowWithCString<Result>(
      _ body: (UnsafePointer<Int8>) throws -> Result
    ) throws -> Result
  )
  @usableFromInline
  internal func __rethrows_underscore_slowWithCString<Result>(
    _ body: (UnsafePointer<Int8>) throws -> Result
  ) throws -> Result {
    return try unsafe self._slowWithCString(body)
  }
#endif // !hasFeature(Embedded)
}

extension _StringGuts {
  // Copy UTF-8 contents. Returns number written or nil if not enough space.
  // Contents of the buffer are unspecified if nil is returned.
  @inlinable
  internal func copyUTF8(into mbp: UnsafeMutableBufferPointer<UInt8>) -> Int? {
    let ptr = unsafe mbp.baseAddress._unsafelyUnwrappedUnchecked
    if _fastPath(self.isFastUTF8) {
      return self.withFastUTF8 { utf8 in
        guard utf8.count <= mbp.count else { return nil }

        let utf8Start = unsafe utf8.baseAddress._unsafelyUnwrappedUnchecked
        unsafe ptr.initialize(from: utf8Start, count: utf8.count)
        return utf8.count
      }
    }

    return unsafe _foreignCopyUTF8(into: mbp)
  }
  @_effects(releasenone)
  @usableFromInline @inline(never) // slow-path
  internal func _foreignCopyUTF8(
    into mbp: UnsafeMutableBufferPointer<UInt8>
  ) -> Int? {
    #if _runtime(_ObjC)
    // Currently, foreign  means NSString
    let res = _object.withCocoaObject {
      unsafe _cocoaStringCopyUTF8($0, into: UnsafeMutableRawBufferPointer(mbp))
    }
    if let res { return res }

    // If the NSString contains invalid UTF8 (e.g. unpaired surrogates), we
    // can get nil from cocoaStringCopyUTF8 in situations where a character by
    // character loop would get something more useful like repaired contents
    var ptr = unsafe mbp.baseAddress._unsafelyUnwrappedUnchecked
    var numWritten = 0
    for cu in String(self).utf8 {
      guard numWritten < mbp.count else { return nil }
      unsafe ptr.initialize(to: cu)
      unsafe ptr += 1
      numWritten += 1
    }
    
    return numWritten
    #else
    fatalError("No foreign strings on Linux in this version of Swift")
    #endif
  }

  @inline(__always)
  internal var utf8Count: Int {
    if _fastPath(self.isFastUTF8) { return count }
    return String(self).utf8.count
  }
}

// Index
extension _StringGuts {
  @usableFromInline
  internal typealias Index = String.Index

  @inlinable @inline(__always)
  internal var startIndex: String.Index {
    // The start index is always `Character` aligned.
    Index(_encodedOffset: 0)._characterAligned._encodingIndependent
  }

  @inlinable @inline(__always)
  internal var endIndex: String.Index {
    // The end index is always `Character` aligned.
    markEncoding(Index(_encodedOffset: self.count)._characterAligned)
  }
}

// Encoding
extension _StringGuts {
  /// Returns whether this string has a UTF-8 storage representation.
  /// If this returns false, then the string is encoded in UTF-16.
  ///
  /// This always returns a value corresponding to the string's actual encoding.
  @export(implementation)
  @inline(__always)
  internal var isUTF8: Bool { _object.isUTF8 }

  @export(implementation) // Swift 5.7
  @inline(__always)
  internal func markEncoding(_ i: String.Index) -> String.Index {
    isUTF8 ? i._knownUTF8 : i._knownUTF16
  }

  /// Returns true if the encoding of the given index isn't known to be in
  /// conflict with this string's encoding.
  ///
  /// If the index was created by code that was built on a stdlib below 5.7,
  /// then this check may incorrectly return true on a mismatching index, but it
  /// is guaranteed to never incorrectly return false. If all loaded binaries
  /// were built in 5.7+, then this method is guaranteed to always return the
  /// correct value.
  @export(implementation) @inline(__always)
  internal func hasMatchingEncoding(_ i: String.Index) -> Bool {
    i._hasMatchingEncoding(isUTF8: isUTF8)
  }

  /// Return an index whose encoding can be assumed to match that of `self`,
  /// trapping if `i` has an incompatible encoding.
  ///
  /// If `i` is UTF-8 encoded, but `self` is an UTF-16 string, then trap.
  ///
  /// If `i` is UTF-16 encoded, but `self` is an UTF-8 string, then transcode
  /// `i`'s offset to UTF-8 and return the resulting index. This allows the use
  /// of indices from a bridged Cocoa string after the string has been converted
  /// to a native Swift string. (Such indices are technically still considered
  /// invalid, but we allow this specific case to keep compatibility with
  /// existing code that assumes otherwise.)
  ///
  /// Detecting an encoding mismatch isn't always possible -- older binaries did
  /// not set the flags that this method relies on. However, false positives
  /// cannot happen: if this method detects a mismatch, then it is guaranteed to
  /// be a real one.
  @export(implementation)
  @inline(__always)
  internal func ensureMatchingEncoding(_ i: Index) -> Index {
    if _fastPath(hasMatchingEncoding(i)) { return i }
    return _slowEnsureMatchingEncoding(i)
  }

  @export(implementation)
  @inline(never)
  @_effects(releasenone)
  internal func _slowEnsureMatchingEncoding(_ i: Index) -> Index {
    // Attempt to recover from mismatched encodings between a string and its
    // index.

#if !_runtime(_ObjC)
    // Without the Objective-C runtime there is no verbatim `NSString`
    // bridging, so a `String` is always UTF-8 and an index can never carry a
    // genuine UTF-16 offset. The transcoding recovery below -- and the UTF-16
    // `_StringBreadcrumbs` machinery it references -- is therefore unreachable.
    // Just re-stamp the index's encoding to match `self`.
    return markEncoding(i)
#else
    if isUTF8 {
      // Attempt to use an UTF-16 index on a UTF-8 string.
      //
      // This can happen if `self` was originally verbatim-bridged, and someone
      // mistakenly attempts to keep using an old index after a mutation. This
      // is technically an error, but trapping here would trigger a lot of
      // broken code that previously happened to work "fine" on e.g. ASCII
      // strings. Instead, attempt to convert the offset to UTF-8 code units by
      // transcoding the string. This can be slow, but it often results in a
      // usable index, even if non-ASCII characters are present. (UTF-16
      // breadcrumbs help reduce the severity of the slowdown.)

      // FIXME: Consider emitting a runtime warning here.
      // FIXME: Consider performing a linked-on-or-after check & trapping if the
      // client executable was built on some particular future Swift release.
      let utf16 = String.UTF16View(self)
      var r = utf16.index(utf16.startIndex, offsetBy: i._encodedOffset)
      if i.transcodedOffset != 0 {
        r = r.encoded(offsetBy: i.transcodedOffset)
      } else {
        // Preserve alignment bits if possible.
        r = r._copyingAlignment(from: i)
      }
      return r._knownUTF8
    }

    // Attempt to use an UTF-8 index on a UTF-16 string. This is rarer, but it
    // can still happen when e.g. people apply an index they got from
    // `AttributedString` on the original (bridged) string that they constructed
    // it from.
    let utf8 = String.UTF8View(self)
    var r = utf8.index(utf8.startIndex, offsetBy: i._encodedOffset)
    if i.transcodedOffset != 0 {
      r = r.encoded(offsetBy: i.transcodedOffset)
    } else {
      // Preserve alignment bits if possible.
      r = r._copyingAlignment(from: i)
    }
    return r._knownUTF16
#endif
  }
}

extension _StringGuts {
  @inline(__always) // Performance
  internal func isTriviallyIdentical(to other: Self) -> Bool {
    self.rawBits == other.rawBits
  }
}

#if _runtime(_ObjC)
extension _StringGuts {

  private static var _associationKey: UnsafeRawPointer {
    struct AssociationKey {}
    // We never dereference this, we only use this address as a unique key
    return unsafe unsafeBitCast(
      ObjectIdentifier(AssociationKey.self),
      to: UnsafeRawPointer.self
    )
  }

  private func _getAssociatedStorage() -> __StringStorage? {
    _internalInvariant(_object.hasObjCBridgeableObject)
    let getter = unsafe unsafeBitCast(
      getGetAssociatedObjectPtr(),
      to: (@convention(c)(
        AnyObject,
        UnsafeRawPointer
      ) -> UnsafeRawPointer?).self
    )

    if let assocPtr = unsafe getter(
      _object.objCBridgeableObject,
      Self._associationKey
    ) {
      let storage: __StringStorage
      storage = unsafe Unmanaged.fromOpaque(assocPtr).takeUnretainedValue()
      return storage
    }
    return nil
  }

  private func _setAssociatedStorage(_ storage: __StringStorage) {
    _internalInvariant(_object.hasObjCBridgeableObject)
    let setter = unsafe unsafeBitCast(
      getSetAssociatedObjectPtr(),
      to: (@convention(c)(
        AnyObject,
        UnsafeRawPointer,
        AnyObject?,
        UInt
      ) -> Void).self
    )

    unsafe setter(
      _object.objCBridgeableObject,
      Self._associationKey,
      storage,
      1 //OBJC_ASSOCIATION_RETAIN_NONATOMIC
    )
  }

  internal func _getOrAllocateAssociatedStorage() -> __StringStorage {
    _internalInvariant(_object.hasObjCBridgeableObject)
    let unwrapped: __StringStorage
    // libobjc already provides the necessary memory barriers for
    // double checked locking to be safe, per comments on
    // https://github.com/swiftlang/swift/pull/75148
    if let storage = _getAssociatedStorage() {
      unwrapped = storage
    } else {
      let lock = _object.objCBridgeableObject
      objc_sync_enter(lock)
      if let storage  = _getAssociatedStorage() {
        unwrapped = storage
      } else {
        var contents = String.UnicodeScalarView()
        // always reserve a capacity larger than a small string
        contents.reserveCapacity(
          Swift.max(_SmallString.capacity + 1, count + count >> 1)
        )
        for c in String.UnicodeScalarView(self) {
          contents.append(c)
        }
        _precondition(contents._guts._object.hasNativeStorage)
        unwrapped = (consume contents)._guts._object.nativeStorage
        _setAssociatedStorage(unwrapped)
      }
      defer { _fixLifetime(unwrapped) }
      objc_sync_exit(lock)
    }
    return unwrapped
  }
}
#endif

// Old SPI(corelibs-foundation)
extension _StringGuts {
  public // SPI(corelibs-foundation)
  var _isContiguousASCII: Bool {
    return !isSmall && isFastUTF8 && isASCII
  }

  // FIXME: Previously used by swift-corelibs-foundation. Aging for removal.
  @available(*, unavailable)
  public var _isContiguousUTF16: Bool {
    return false
  }

  // FIXME: Mark as obsoleted. Still used by swift-corelibs-foundation.
  @available(*, deprecated)
  public var startASCII: UnsafeMutablePointer<UInt8> {
    return unsafe UnsafeMutablePointer(mutating: _object.fastUTF8.baseAddress!)
  }

  // FIXME: Previously used by swift-corelibs-foundation. Aging for removal.
  @available(*, unavailable)
  public var startUTF16: UnsafeMutablePointer<UTF16.CodeUnit> {
    fatalError("Not contiguous UTF-16")
  }
}

// FIXME: Previously used by swift-corelibs-foundation. Aging for removal.
@available(*, unavailable)
public func _persistCString(_ p: UnsafePointer<CChar>?) -> [CChar]? {
  guard let s = unsafe p else { return nil }
  let bytesToCopy = unsafe UTF8._nullCodeUnitOffset(in: s) + 1 // +1 for the terminating NUL
  let result = unsafe [CChar](unsafeUninitializedCapacity: bytesToCopy) { buf, initedCount in
    unsafe buf.baseAddress!.update(from: s, count: bytesToCopy)
    initedCount = bytesToCopy
  }
  return result
}

