//===----------------------------------------------------------------------===//
//
// This source file is part of the Swift Atomics open source project
//
// Copyright (c) 2024-2026 Apple Inc. and the Swift project authors
// Licensed under Apache License v2.0 with Runtime Library Exception
//
// See https://swift.org/LICENSE.txt for license information
// See https://swift.org/CONTRIBUTORS.txt for the list of Swift project authors
//
//===----------------------------------------------------------------------===//

#if _pointerBitWidth(_64)
@usableFromInline
internal typealias SRWLock = UInt64
#elseif _pointerBitWidth(_32)
@usableFromInline
internal typealias SRWLock = UInt32
#else
#error("Unsupported platform")
#endif

@usableFromInline
@_extern(c, "AcquireSRWLockExclusive")
internal func AcquireSRWLockExclusive(_: UnsafeMutablePointer<SRWLock>)

@usableFromInline
@_extern(c, "ReleaseSRWLockExclusive")
internal func ReleaseSRWLockExclusive(_: UnsafeMutablePointer<SRWLock>)

@usableFromInline
@_extern(c, "TryAcquireSRWLockExclusive")
internal func TryAcquireSRWLockExclusive(
  _: UnsafeMutablePointer<SRWLock>
) -> UInt8

@available(SwiftStdlib 6.0, *)
@frozen
@safe
@_staticExclusiveOnly
public struct _MutexHandle: ~Copyable {
  @usableFromInline
  let value: _Cell<SRWLock>

  @available(SwiftStdlib 6.0, *)
  @export(implementation)
  @_transparent
  public init() {
    unsafe value = _Cell(SRWLock())
  }

  @available(SwiftStdlib 6.0, *)
  @export(implementation)
  @_transparent
  internal borrowing func _lock() {
    unsafe AcquireSRWLockExclusive(value._address)
  }

  @available(SwiftStdlib 6.0, *)
  @export(implementation)
  @_transparent
  internal borrowing func _tryLock() -> Bool {
    // Windows BOOLEAN gets imported as 'UInt8'...
    unsafe TryAcquireSRWLockExclusive(value._address) != 0
  }

  @available(SwiftStdlib 6.0, *)
  @export(implementation)
  @_transparent
  internal borrowing func _unlock() {
    unsafe ReleaseSRWLockExclusive(value._address)
  }
}
