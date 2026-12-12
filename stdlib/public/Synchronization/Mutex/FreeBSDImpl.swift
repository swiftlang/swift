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
// struct umutex
@usableFromInline
internal typealias umutex = (
  // lwpid_t owner;
  Int32,

  // uint32_t flags;
  UInt32,

  // uint32_t ceilings[2];
  [2 of UInt32],

  // uintptr_t rb_link;
  UInt,

  // uint32_t spare[2];
  [2 of UInt32]
)

@export(implementation)
@_transparent
internal func _umutex() -> umutex {
  (0, 0, [0, 0], 0, [0, 0])
}
#elseif _pointerBitWidth(_32)
// struct umutex
@usableFromInline
internal typealias umutex = (
  // lwpid_t owner;
  Int32,

  // uint32_t flags;
  UInt32,

  // uint32_t ceilings[2];
  [2 of UInt32],

  // uintptr_t rb_link
  UInt,

  // uint32_t pad;
  UInt32,

  // uint32_t spare[2];
  [2 of UInt32]
)

@export(implementation)
@_transparent
internal func _umutex() -> umutex {
  (0, 0, [0, 0], 0, 0, [0, 0])
}
#else
#error("Unsupported platform")
#endif

@export(implementation)
@_transparent
internal var UMTX_OP_MUTEX_TRYLOCK: CInt {
  4
}

@export(implementation)
@_transparent
internal var UMTX_OP_MUTEX_LOCK: CInt {
  5
}

@export(implementation)
@_transparent
internal var UMTX_OP_MUTEX_UNLOCK: CInt {
  6
}

@usableFromInline
@_extern(c, "_umtx_op")
internal func _umtx_op(
  obj: UnsafeMutablePointer<umutex>,
  op: CInt,
  val: CUnsignedLong,
  uaddr: UnsafeRawPointer?,
  uaddr: UnsafeRawPointer?
)

@available(SwiftStdlib 6.0, *)
@frozen
@_staticExclusiveOnly
public struct _MutexHandle: ~Copyable {
  @usableFromInline
  let value: _Cell<umutex>

  @available(SwiftStdlib 6.0, *)
  @export(implementation)
  @_transparent
  public init() {
    value = _Cell(_umutex())
  }

  @available(SwiftStdlib 6.0, *)
  @export(implementation)
  @_transparent
  internal borrowing func _lock() {
    unsafe _umtx_op(value._address, UMTX_OP_MUTEX_LOCK, 0, nil, nil)
  }

  @available(SwiftStdlib 6.0, *)
  @export(implementation)
  @_transparent
  internal borrowing func _tryLock() -> Bool {
    unsafe _umtx_op(value._address, UMTX_OP_MUTEX_TRYLOCK, 0, nil, nil) != -1
  }

  @available(SwiftStdlib 6.0, *)
  @export(implementation)
  @_transparent
  internal borrowing func _unlock() {
    unsafe _umtx_op(value._address, UMTX_OP_MUTEX_UNLOCK, 0, nil, nil)
  }
}
