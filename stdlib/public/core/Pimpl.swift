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

#if hasFeature(Macros)

/// Implements the "pointer to implementation" (pImpl) idiom: moves the
/// properties declared in an extension into out-of-line storage that the
/// extended type reaches through a raw pointer.
///
/// `@Pimpl` is experimental: using it requires
/// `-enable-experimental-feature PimplMacro`.
///
/// Apply `@Pimpl` to an extension of a type that has an
/// `UnsafeMutableRawPointer` stored property, optional or not, passing the
/// name of that property. Write the properties that should live out of line
/// as if they were stored properties of the extension:
///
/// ```swift
/// final class Person {
///   var pImpl: UnsafeMutableRawPointer?
///   init(name: String) { unsafe pImpl = Self.allocatePimpl(name: name) }
///   deinit { unsafe Self.destroyPimpl(pImpl) }
/// }
///
/// @Pimpl("pImpl")
/// extension Person {
///   var name: String
///   var favoriteColor: Color?
/// }
/// ```
///
/// The macro collects those properties into a private final class named
/// `PimplStorage`, turns each of them into a computed property that accesses
/// its field in place through the pointer, and adds static functions that
/// manage the storage:
///
/// - `allocatePimpl(name:favoriteColor:)` creates the storage, holding the
///   given values, and returns a pointer to it. A property's initial value
///   becomes the default of its parameter, and an optional property without
///   one defaults to `nil`.
/// - `destroyPimpl(_:)` frees the storage, and does nothing if the pointer is
///   `nil`.
/// - `copyPimpl(_:)`, only with `copyable: true`, creates new storage holding
///   a copy of each of the properties, for implementing value semantics.
///   Every property has to be copyable. If the pointer is `nil`, as after a
///   C++ move, so is the result.
///
/// They take or return the raw pointer, which the extended type stores, so
/// they're `@unsafe`: matching each allocation with one destroy, and not using
/// the pointer after it, is the caller's business.
///
/// Accessing a property while the pointer is `nil` traps. An owner that
/// outlives its storage clears the pointer before destroying the storage, so
/// that a use during the teardown, such as from a field's `deinit`, traps
/// instead of reading freed memory.
///
/// ### Value types
///
/// Copying a value-type owner copies the pointer, not the storage. A copyable
/// value-type owner needs a copy operation that calls `copyPimpl(_:)`, such as
/// a C++ copy constructor; otherwise the copies share the storage, and the
/// second `destroyPimpl(_:)` frees it again. For the same reason, a
/// synthesized `Equatable` or `Hashable` conformance compares the pointer, not
/// the properties.
///
/// ### Accesses
///
/// The properties access their fields in place, as stored properties do:
/// reads don't copy, `person.nicknames.append(x)` mutates in place,
/// `&person.name` is the field's address, and a property can be noncopyable.
/// Accesses are checked for exclusivity as a class's stored properties are.
/// Each access holds a reference to the storage, so destroying the storage
/// during an access frees it when the access ends. In a value type, an access
/// to a property is also an access to all of `self`, so `swap(&p.a, &p.b)` is
/// rejected. `weak` and `unowned` properties keep their ownership, and are
/// read and assigned through a strong copy, as stored ones are.
///
/// `Atomic`, `AtomicLazyReference` and `Mutex` can't be computed properties:
/// wrap them in a noncopyable struct.
///
/// ### Access control
///
/// The properties keep their declared access, and `PimplStorage` is
/// `private`. The generated functions are `internal` even in a `public` or
/// `package` extension; the declaring module wraps them in its own API.
///
/// As in a memberwise initializer, a `private` or `fileprivate` property with
/// an initial value isn't a parameter of `allocatePimpl`; any other one
/// narrows it to its access.
///
/// ### Strict memory safety
///
/// The properties are safe to use, except a property of an unsafe type, as
/// for stored properties; the functions that manage the storage are `@unsafe`.
/// If the extended type is unsafe itself, as a C++ class imported as an
/// unsafe reference is, so is every use of its properties. `@safe` on the
/// extension makes those uses safe, but also hides the dereference of a
/// pointer that a pointer-typed property returns.
///
/// ### The storage from a raw pointer
///
/// Code that has only the pointer, such as a C callback, reaches a property
/// with `_pimplObject(pointer, PimplStorage.self).name`, in the file that
/// declares the `@Pimpl` extension; the pointer refers to a class instance,
/// so binding its memory to `PimplStorage` reads garbage.
///
/// - Parameters:
///   - pointer: The name of the `UnsafeMutableRawPointer` stored property of
///     the extended type that holds the storage, which has to be an
///     identifier.
///   - copyable: Whether to generate `copyPimpl(_:)`.
@attached(memberAttribute)
@attached(
  member,
  names: named(PimplStorage), named(allocatePimpl), named(copyPimpl),
  named(destroyPimpl))
public macro Pimpl(_ pointer: String = "pImpl", copyable: Bool = false) =
  #externalMacro(module: "SwiftMacros", type: "PimplMacro")

/// Turns a property into a computed property backed by `@Pimpl` storage.
///
/// This is an implementation detail of `@Pimpl`, which attaches it to each of
/// the properties in the extension it is applied to.
@attached(accessor)
public macro _PimplAccessors(pointer: String, storage: String) =
  #externalMacro(module: "SwiftMacros", type: "_PimplAccessorsMacro")

#endif

// The helpers below are implementation details of `@Pimpl`, which the code it
// generates calls. They are emitted into the client, so that this module
// exports no symbols for them.

/// Returns the storage object `pointer` refers to, trapping if it is `nil`.
///
/// The result is a strong reference, so an access through it keeps the
/// storage alive until the access ends, even if the storage is destroyed
/// during it.
///
/// `file` and `line` default to the location of the property's declaration.
@unsafe
@export(implementation)
@_transparent
public func _pimplObject<T: AnyObject>(
  _ pointer: UnsafeMutableRawPointer?, _: T.Type,
  file: StaticString = #fileID, line: UInt = #line
) -> T {
  guard let pointer = unsafe pointer else {
#if $Embedded
    // A trap in place: calling out of line would make leaf functions non-leaf.
    fatalError(
      "'@Pimpl' property used while its storage pointer is nil",
      file: file, line: line)
#else
    _pimplStorageIsNil(file: file, line: line)
#endif
  }
  return unsafe Unmanaged<T>.fromOpaque(pointer).takeUnretainedValue()
}

/// Returns the storage object `pointer` refers to.
@unsafe
@export(implementation)
@_transparent
public func _pimplObject<T: AnyObject>(
  _ pointer: UnsafeMutableRawPointer, _: T.Type
) -> T {
  unsafe Unmanaged<T>.fromOpaque(pointer).takeUnretainedValue()
}

/// Returns a copy of `value`. A noncopyable field of a `copyable: true`
/// extension fails to type-check here, with an error that names its type.
@export(implementation)
@_transparent
public func _pimplCopy<T>(_ value: borrowing T) -> T {
  copy value
}

#if !$Embedded
// The trap's message, out of line. A `precondition` in an inlined helper
// would be folded into a bare trap in optimized clients, and calling
// `fatalError` in place would grow every accessor.
//
// A program termination point, so that the optimizer doesn't assume that the
// call releases anything, which would keep the accessors' callers from
// borrowing fields without retaining them.

@export(implementation)
@inline(never)
@_semantics("programtermination_point")
internal func _pimplStorageIsNil(file: StaticString, line: UInt) -> Never {
  fatalError(
    "'@Pimpl' property used while its storage pointer is nil",
    file: file, line: line)
}
#endif
