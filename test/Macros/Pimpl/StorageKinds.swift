// REQUIRES: swift_swift_parser

// RUN: %empty-directory(%t)
// RUN: split-file %s %t

// RUN: %target-swift-frontend %t/test.swift -c -o %t/test.o -plugin-path %swift-plugin-dir -strict-memory-safety -verify
// RUN: env SWIFT_BACKTRACE="" %target-swift-frontend %t/test.swift -typecheck -plugin-path %swift-plugin-dir -dump-macro-expansions 2> %t/expansions.out
// RUN: %diff %t/expansions.out %t/expansions.expected

// The kinds of properties that the storage can hold.

//--- test.swift
final class Ref {}
struct NoncopyableCounter: ~Copyable { var value = 0 }

@safe final class Owner {
  var pImpl: UnsafeMutableRawPointer?
}

@Pimpl
extension Owner {
  // Ownership modifiers carry over to the storage field. These properties
  // get get/set accessors, and `deinitPimpl()` makes no access to them.
  weak var delegate: Ref?
  unowned var parent: Ref
  unowned(unsafe) var unsafeParent: Ref

  // Function types are taken `@escaping`, however they are spelled. An
  // optional closure already is.
  var callback: () -> Void = {}
  var sendableCallback: @Sendable (Int) -> Int = { $0 }
  var parenthesized: (() -> Void)
  var cFunction: @convention(c) () -> Void
  var optionalCallback: (() -> Void)?
  // `@escaping` can't precede a type specifier, so the type is parenthesized.
  var nonsending: nonisolated(nonsending) () async -> Void = {}

  // Noncopyable values are moved into the storage.
  var counter: NoncopyableCounter = NoncopyableCounter()

  // Properties named after the generated functions' locals and parameters.
  var storage: Int = 0
  var pointer: Int = 0
  var object: Int = 0
  // Labels keep backticks only where needed: `inout` and raw identifiers.
  var `default`: Int = 0
  var `inout`: Int = 0
  var `two words`: Int = 0

  var implicitlyUnwrapped: Ref!
  @MainActor var isolated: Int = 0
}

/// A generic owner's storage can hold its generic parameters.
@safe struct GenericBox<Value> {
  var pImpl: UnsafeMutableRawPointer?
}

@Pimpl(valueType: true)
extension GenericBox {
  var value: Value
  var values: [Value] = []
}

func use(_ owner: Owner, _ parent: Ref) {
  owner.initPimpl(parent: parent, unsafeParent: parent, parenthesized: {}, cFunction: {})
  owner.counter.value += 1
  owner.deinitPimpl()
}
//--- expansions.expected
@__swiftmacro_4test5OwnerC8delegate5PimplfMr_.swift
------------------------------
@_PimplAccessors(pointer: "pImpl", storage: "PimplStorage")
------------------------------
@__swiftmacro_4test5OwnerC6parent5PimplfMr0_.swift
------------------------------
@_PimplAccessors(pointer: "pImpl", storage: "PimplStorage")
------------------------------
@__swiftmacro_4test5OwnerC12unsafeParent5PimplfMr1_.swift
------------------------------
@_PimplAccessors(pointer: "pImpl", storage: "PimplStorage")
------------------------------
@__swiftmacro_4test5OwnerC8callback5PimplfMr2_.swift
------------------------------
@_PimplAccessors(pointer: "pImpl", storage: "PimplStorage")
------------------------------
@__swiftmacro_4test5OwnerC16sendableCallback5PimplfMr3_.swift
------------------------------
@_PimplAccessors(pointer: "pImpl", storage: "PimplStorage")
------------------------------
@__swiftmacro_4test5OwnerC13parenthesized5PimplfMr4_.swift
------------------------------
@_PimplAccessors(pointer: "pImpl", storage: "PimplStorage")
------------------------------
@__swiftmacro_4test5OwnerC9cFunction5PimplfMr5_.swift
------------------------------
@_PimplAccessors(pointer: "pImpl", storage: "PimplStorage")
------------------------------
@__swiftmacro_4test5OwnerC16optionalCallback5PimplfMr6_.swift
------------------------------
@_PimplAccessors(pointer: "pImpl", storage: "PimplStorage")
------------------------------
@__swiftmacro_4test5OwnerC10nonsending5PimplfMr7_.swift
------------------------------
@_PimplAccessors(pointer: "pImpl", storage: "PimplStorage")
------------------------------
@__swiftmacro_4test5OwnerC7counter5PimplfMr8_.swift
------------------------------
@_PimplAccessors(pointer: "pImpl", storage: "PimplStorage")
------------------------------
@__swiftmacro_4test5OwnerC7storage5PimplfMr9_.swift
------------------------------
@_PimplAccessors(pointer: "pImpl", storage: "PimplStorage")
------------------------------
@__swiftmacro_4test5OwnerC7pointer5PimplfMr10_.swift
------------------------------
@_PimplAccessors(pointer: "pImpl", storage: "PimplStorage")
------------------------------
@__swiftmacro_4test5OwnerC6object5PimplfMr11_.swift
------------------------------
@_PimplAccessors(pointer: "pImpl", storage: "PimplStorage")
------------------------------
@__swiftmacro_4test5OwnerC7default5PimplfMr12_.swift
------------------------------
@_PimplAccessors(pointer: "pImpl", storage: "PimplStorage")
------------------------------
@__swiftmacro_4test5OwnerC5inout5PimplfMr13_.swift
------------------------------
@_PimplAccessors(pointer: "pImpl", storage: "PimplStorage")
------------------------------
@__swiftmacro_4test5OwnerC0020twowords_liaADEDGcja5PimplfMr14_.swift
------------------------------
@_PimplAccessors(pointer: "pImpl", storage: "PimplStorage")
------------------------------
@__swiftmacro_4test5OwnerC19implicitlyUnwrapped5PimplfMr15_.swift
------------------------------
@_PimplAccessors(pointer: "pImpl", storage: "PimplStorage")
------------------------------
@__swiftmacro_4test5OwnerC8isolated5PimplfMr16_.swift
------------------------------
@_PimplAccessors(pointer: "pImpl", storage: "PimplStorage")
------------------------------
@__swiftmacro_4test1_5PimplfMm_.swift
------------------------------
@diagnose(PerformanceHints, as: ignored, reason: "generated by @Pimpl")
@unsafe nonisolated private final class PimplStorage {
  weak var delegate: Ref?
  unowned var parent: Ref
  unowned(unsafe) var unsafeParent: Ref
  var callback: () -> Void
  var sendableCallback: @Sendable (Int) -> Int
  var parenthesized: (() -> Void)
  var cFunction: @convention(c) () -> Void
  var optionalCallback: (() -> Void)?
  var nonsending: nonisolated(nonsending) () async -> Void
  var counter: NoncopyableCounter
  var storage: Int
  var pointer: Int
  var object: Int
  var `default`: Int
  var `inout`: Int
  var `two words`: Int
  var implicitlyUnwrapped: Ref!
  var isolated: Int
  init(delegate: consuming Ref?, parent: consuming Ref, unsafeParent: consuming Ref, callback: consuming @escaping () -> Void, sendableCallback: consuming @escaping @Sendable (Int) -> Int, parenthesized: consuming @escaping (() -> Void), cFunction: consuming @escaping @convention(c) () -> Void, optionalCallback: consuming (() -> Void)?, nonsending: consuming @escaping (nonisolated(nonsending) () async -> Void), counter: consuming NoncopyableCounter, storage: consuming Int, pointer: consuming Int, object: consuming Int, default: consuming Int, `inout`: consuming Int, `two words`: consuming Int, implicitlyUnwrapped: consuming Ref!, isolated: consuming Int) {
    unsafe self.delegate = delegate
    unsafe self.parent = parent
    unsafe self.unsafeParent = unsafeParent
    unsafe self.callback = callback
    unsafe self.sendableCallback = sendableCallback
    unsafe self.parenthesized = parenthesized
    unsafe self.cFunction = cFunction
    unsafe self.optionalCallback = optionalCallback
    unsafe self.nonsending = nonsending
    unsafe self.counter = counter
    unsafe self.storage = storage
    unsafe self.pointer = pointer
    unsafe self.object = object
    unsafe self.`default` = `default`
    unsafe self.`inout` = `inout`
    unsafe self.`two words` = `two words`
    unsafe self.implicitlyUnwrapped = implicitlyUnwrapped
    unsafe self.isolated = isolated
  }
}

/// Allocates out-of-line storage holding the given values and returns a pointer
/// to it.
///
/// The caller takes ownership of the result, which must eventually be passed
/// to `destroyPimpl(_:)`.
@diagnose(PerformanceHints, as: ignored, reason: "generated by @Pimpl")
@unsafe static func allocatePimpl(delegate: consuming Ref? = nil, parent: consuming Ref, unsafeParent: consuming Ref, callback: consuming @escaping () -> Void = {}, sendableCallback: consuming @escaping @Sendable (Int) -> Int = { $0 }, parenthesized: consuming @escaping (() -> Void), cFunction: consuming @escaping @convention(c) () -> Void, optionalCallback: consuming (() -> Void)? = nil, nonsending: consuming @escaping (nonisolated(nonsending) () async -> Void) = {}, counter: consuming NoncopyableCounter = NoncopyableCounter(), storage: consuming Int = 0, pointer: consuming Int = 0, object: consuming Int = 0, default: consuming Int = 0, `inout`: consuming Int = 0, `two words`: consuming Int = 0, implicitlyUnwrapped: consuming Ref! = nil, isolated: consuming Int = 0) -> UnsafeMutableRawPointer {
  unsafe UnsafeMutableRawPointer(Unmanaged.passRetained(PimplStorage(delegate: delegate, parent: parent, unsafeParent: unsafeParent, callback: callback, sendableCallback: sendableCallback, parenthesized: parenthesized, cFunction: cFunction, optionalCallback: optionalCallback, nonsending: nonsending, counter: counter, storage: storage, pointer: pointer, object: object, default: `default`, `inout`: `inout`, `two words`: `two words`, implicitlyUnwrapped: implicitlyUnwrapped, isolated: isolated)).toOpaque())
}

/// Destroys the out-of-line storage at `pointer`, or does nothing if it is `nil`.
@diagnose(PerformanceHints, as: ignored, reason: "generated by @Pimpl")
@unsafe nonisolated static func destroyPimpl(_ pointer: UnsafeMutableRawPointer?) {
  guard let pointer = unsafe pointer else { return }
  let object = unsafe _pimplObject(pointer, PimplStorage.self)
  unsafe _pimplCheckExclusiveAccess(&object.callback)
  unsafe _pimplCheckExclusiveAccess(&object.sendableCallback)
  unsafe _pimplCheckExclusiveAccess(&object.parenthesized)
  unsafe _pimplCheckExclusiveAccess(&object.cFunction)
  unsafe _pimplCheckExclusiveAccess(&object.optionalCallback)
  unsafe _pimplCheckExclusiveAccess(&object.nonsending)
  unsafe _pimplCheckExclusiveAccess(&object.counter)
  unsafe _pimplCheckExclusiveAccess(&object.storage)
  unsafe _pimplCheckExclusiveAccess(&object.pointer)
  unsafe _pimplCheckExclusiveAccess(&object.object)
  unsafe _pimplCheckExclusiveAccess(&object.`default`)
  unsafe _pimplCheckExclusiveAccess(&object.`inout`)
  unsafe _pimplCheckExclusiveAccess(&object.`two words`)
  unsafe _pimplCheckExclusiveAccess(&object.implicitlyUnwrapped)
  unsafe _pimplCheckExclusiveAccess(&object.isolated)
  unsafe Unmanaged<PimplStorage>.fromOpaque(pointer).release()
}

/// Creates the out-of-line storage, holding the given values.
///
/// Traps if the storage already exists. Free it with `deinitPimpl()`.
@diagnose(PerformanceHints, as: ignored, reason: "generated by @Pimpl")
func initPimpl(delegate: consuming Ref? = nil, parent: consuming Ref, unsafeParent: consuming Ref, callback: consuming @escaping () -> Void = {}, sendableCallback: consuming @escaping @Sendable (Int) -> Int = { $0 }, parenthesized: consuming @escaping (() -> Void), cFunction: consuming @escaping @convention(c) () -> Void, optionalCallback: consuming (() -> Void)? = nil, nonsending: consuming @escaping (nonisolated(nonsending) () async -> Void) = {}, counter: consuming NoncopyableCounter = NoncopyableCounter(), storage: consuming Int = 0, pointer: consuming Int = 0, object: consuming Int = 0, default: consuming Int = 0, `inout`: consuming Int = 0, `two words`: consuming Int = 0, implicitlyUnwrapped: consuming Ref! = nil, isolated: consuming Int = 0) {
  unsafe _pimplCheckUninitialized(self.pImpl)
  unsafe self.pImpl = Self.allocatePimpl(delegate: delegate, parent: parent, unsafeParent: unsafeParent, callback: callback, sendableCallback: sendableCallback, parenthesized: parenthesized, cFunction: cFunction, optionalCallback: optionalCallback, nonsending: nonsending, counter: counter, storage: storage, pointer: pointer, object: object, default: `default`, `inout`: `inout`, `two words`: `two words`, implicitlyUnwrapped: implicitlyUnwrapped, isolated: isolated)
}

/// Frees the out-of-line storage, or does nothing if there is none.
///
/// The pointer is cleared before the storage is freed, so a property used
/// while the fields are destroyed traps instead of reading freed memory.
@diagnose(PerformanceHints, as: ignored, reason: "generated by @Pimpl")
func deinitPimpl() {
  guard let pointer = unsafe _pimplTake(&self.pImpl) else { return }
  unsafe Self.destroyPimpl(pointer)
}
------------------------------
@__swiftmacro_4test5OwnerC8delegate15_PimplAccessorsfMa_.swift
------------------------------
{
    get {
        unsafe _pimplObject(pImpl, PimplStorage.self).delegate
    }
    set {
        unsafe _pimplObject(pImpl, PimplStorage.self).delegate = newValue
    }
}
------------------------------
@__swiftmacro_4test5OwnerC6parent15_PimplAccessorsfMa_.swift
------------------------------
{
    get {
        unsafe _pimplObject(pImpl, PimplStorage.self).parent
    }
    set {
        unsafe _pimplObject(pImpl, PimplStorage.self).parent = newValue
    }
}
------------------------------
@__swiftmacro_4test5OwnerC12unsafeParent15_PimplAccessorsfMa_.swift
------------------------------
{
    get {
        unsafe _pimplObject(pImpl, PimplStorage.self).unsafeParent
    }
    set {
        unsafe _pimplObject(pImpl, PimplStorage.self).unsafeParent = newValue
    }
}
------------------------------
@__swiftmacro_4test5OwnerC8callback15_PimplAccessorsfMa_.swift
------------------------------
{
    _read {
        yield unsafe _pimplObject(pImpl, PimplStorage.self).callback
    }
    _modify {
        yield unsafe &_pimplObject(pImpl, PimplStorage.self).callback
    }
}
------------------------------
@__swiftmacro_4test5OwnerC16sendableCallback15_PimplAccessorsfMa_.swift
------------------------------
{
    _read {
        yield unsafe _pimplObject(pImpl, PimplStorage.self).sendableCallback
    }
    _modify {
        yield unsafe &_pimplObject(pImpl, PimplStorage.self).sendableCallback
    }
}
------------------------------
@__swiftmacro_4test5OwnerC13parenthesized15_PimplAccessorsfMa_.swift
------------------------------
{
    _read {
        yield unsafe _pimplObject(pImpl, PimplStorage.self).parenthesized
    }
    _modify {
        yield unsafe &_pimplObject(pImpl, PimplStorage.self).parenthesized
    }
}
------------------------------
@__swiftmacro_4test5OwnerC9cFunction15_PimplAccessorsfMa_.swift
------------------------------
{
    _read {
        yield unsafe _pimplObject(pImpl, PimplStorage.self).cFunction
    }
    _modify {
        yield unsafe &_pimplObject(pImpl, PimplStorage.self).cFunction
    }
}
------------------------------
@__swiftmacro_4test5OwnerC16optionalCallback15_PimplAccessorsfMa_.swift
------------------------------
{
    _read {
        yield unsafe _pimplObject(pImpl, PimplStorage.self).optionalCallback
    }
    _modify {
        yield unsafe &_pimplObject(pImpl, PimplStorage.self).optionalCallback
    }
}
------------------------------
@__swiftmacro_4test5OwnerC10nonsending15_PimplAccessorsfMa_.swift
------------------------------
{
    _read {
        yield unsafe _pimplObject(pImpl, PimplStorage.self).nonsending
    }
    _modify {
        yield unsafe &_pimplObject(pImpl, PimplStorage.self).nonsending
    }
}
------------------------------
@__swiftmacro_4test5OwnerC7counter15_PimplAccessorsfMa_.swift
------------------------------
{
    _read {
        yield unsafe _pimplObject(pImpl, PimplStorage.self).counter
    }
    _modify {
        yield unsafe &_pimplObject(pImpl, PimplStorage.self).counter
    }
}
------------------------------
@__swiftmacro_4test5OwnerC7storage15_PimplAccessorsfMa_.swift
------------------------------
{
    _read {
        yield unsafe _pimplObject(pImpl, PimplStorage.self).storage
    }
    _modify {
        yield unsafe &_pimplObject(pImpl, PimplStorage.self).storage
    }
}
------------------------------
@__swiftmacro_4test5OwnerC7pointer15_PimplAccessorsfMa_.swift
------------------------------
{
    _read {
        yield unsafe _pimplObject(pImpl, PimplStorage.self).pointer
    }
    _modify {
        yield unsafe &_pimplObject(pImpl, PimplStorage.self).pointer
    }
}
------------------------------
@__swiftmacro_4test5OwnerC6object15_PimplAccessorsfMa_.swift
------------------------------
{
    _read {
        yield unsafe _pimplObject(pImpl, PimplStorage.self).object
    }
    _modify {
        yield unsafe &_pimplObject(pImpl, PimplStorage.self).object
    }
}
------------------------------
@__swiftmacro_4test5OwnerC7default15_PimplAccessorsfMa_.swift
------------------------------
{
    _read {
        yield unsafe _pimplObject(pImpl, PimplStorage.self).`default`
    }
    _modify {
        yield unsafe &_pimplObject(pImpl, PimplStorage.self).`default`
    }
}
------------------------------
@__swiftmacro_4test5OwnerC5inout15_PimplAccessorsfMa_.swift
------------------------------
{
    _read {
        yield unsafe _pimplObject(pImpl, PimplStorage.self).`inout`
    }
    _modify {
        yield unsafe &_pimplObject(pImpl, PimplStorage.self).`inout`
    }
}
------------------------------
@__swiftmacro_4test5OwnerC0020twowords_liaADEDGcja15_PimplAccessorsfMa_.swift
------------------------------
{
    _read {
        yield unsafe _pimplObject(pImpl, PimplStorage.self).`two words`
    }
    _modify {
        yield unsafe &_pimplObject(pImpl, PimplStorage.self).`two words`
    }
}
------------------------------
@__swiftmacro_4test5OwnerC19implicitlyUnwrapped15_PimplAccessorsfMa_.swift
------------------------------
{
    _read {
        yield unsafe _pimplObject(pImpl, PimplStorage.self).implicitlyUnwrapped
    }
    _modify {
        yield unsafe &_pimplObject(pImpl, PimplStorage.self).implicitlyUnwrapped
    }
}
------------------------------
@__swiftmacro_4test5OwnerC8isolated15_PimplAccessorsfMa_.swift
------------------------------
{
    _read {
        yield unsafe _pimplObject(pImpl, PimplStorage.self).isolated
    }
    _modify {
        yield unsafe &_pimplObject(pImpl, PimplStorage.self).isolated
    }
}
------------------------------
@__swiftmacro_4test10GenericBoxV5value5PimplfMr_.swift
------------------------------
@_PimplAccessors(pointer: "pImpl", storage: "PimplStorage")
------------------------------
@__swiftmacro_4test10GenericBoxV6values5PimplfMr0_.swift
------------------------------
@_PimplAccessors(pointer: "pImpl", storage: "PimplStorage")
------------------------------
@__swiftmacro_4test1_5PimplfMm_.swift
------------------------------
@diagnose(PerformanceHints, as: ignored, reason: "generated by @Pimpl")
@unsafe nonisolated private final class PimplStorage {
  var value: Value
  var values: [Value]
  init(value: consuming Value, values: consuming [Value]) {
    unsafe self.value = value
    unsafe self.values = values
  }
}

/// Allocates out-of-line storage holding the given values and returns a pointer
/// to it.
///
/// The caller takes ownership of the result, which must eventually be passed
/// to `destroyPimpl(_:)`.
@diagnose(PerformanceHints, as: ignored, reason: "generated by @Pimpl")
@unsafe static func allocatePimpl(value: consuming Value, values: consuming [Value] = []) -> UnsafeMutableRawPointer {
  unsafe UnsafeMutableRawPointer(Unmanaged.passRetained(PimplStorage(value: value, values: values)).toOpaque())
}

/// Destroys the out-of-line storage at `pointer`, or does nothing if it is `nil`.
@diagnose(PerformanceHints, as: ignored, reason: "generated by @Pimpl")
@unsafe nonisolated static func destroyPimpl(_ pointer: UnsafeMutableRawPointer?) {
  guard let pointer = unsafe pointer else { return }
  let object = unsafe _pimplObject(pointer, PimplStorage.self)
  unsafe _pimplCheckExclusiveAccess(&object.value)
  unsafe _pimplCheckExclusiveAccess(&object.values)
  unsafe Unmanaged<PimplStorage>.fromOpaque(pointer).release()
}

/// Creates the out-of-line storage, holding the given values.
///
/// Traps if the storage already exists. Free it with `deinitPimpl()`.
@diagnose(PerformanceHints, as: ignored, reason: "generated by @Pimpl")
mutating func initPimpl(value: consuming Value, values: consuming [Value] = []) {
  unsafe _pimplCheckUninitialized(self.pImpl)
  unsafe self.pImpl = Self.allocatePimpl(value: value, values: values)
}

/// Frees the out-of-line storage, or does nothing if there is none.
///
/// The pointer is cleared before the storage is freed, so a property used
/// while the fields are destroyed traps instead of reading freed memory.
@diagnose(PerformanceHints, as: ignored, reason: "generated by @Pimpl")
mutating func deinitPimpl() {
  guard let pointer = unsafe _pimplTake(&self.pImpl) else { return }
  unsafe Self.destroyPimpl(pointer)
}
------------------------------
@__swiftmacro_4test10GenericBoxV5value15_PimplAccessorsfMa_.swift
------------------------------
{
    _read {
        yield unsafe _pimplObject(pImpl, PimplStorage.self).value
    }
    _modify {
        yield unsafe &_pimplObject(pImpl, PimplStorage.self).value
    }
}
------------------------------
@__swiftmacro_4test10GenericBoxV6values15_PimplAccessorsfMa_.swift
------------------------------
{
    _read {
        yield unsafe _pimplObject(pImpl, PimplStorage.self).values
    }
    _modify {
        yield unsafe &_pimplObject(pImpl, PimplStorage.self).values
    }
}
------------------------------
