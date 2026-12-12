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
/// Apply `@Pimpl` to an extension of a type that has an
/// `UnsafeMutableRawPointer?` (or `UnsafeMutableRawPointer!`) stored property,
/// passing the name of that property. Write the properties that should live
/// out of line as if they were stored properties of the extension:
///
/// ```swift
/// final class Person {
///   var pImpl: UnsafeMutableRawPointer?
///   init(name: String) { initPimpl(name: name) }
///   deinit { deinitPimpl() }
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
/// its field in place through the pointer, and adds members that manage the
/// storage:
///
/// - `initPimpl(name:favoriteColor:)` creates the storage, holding the given
///   values, and assigns it to the pointer property. A property's initial
///   value becomes the default of its parameter, and an optional property
///   without one defaults to `nil`. It traps if the storage already exists.
/// - `deinitPimpl()` sets the pointer property to `nil` and then frees the
///   storage, and does nothing if there is none.
///
/// These are built on `@unsafe` static functions that take or return the
/// pointer instead of reading it out of `self`, for code that only has the
/// pointer: `allocatePimpl(name:favoriteColor:)` and `destroyPimpl(_:)`.
/// Matching each allocation with one destroy is then the caller's business.
///
/// Accessing a property while the pointer is `nil`, before `initPimpl` or
/// after `deinitPimpl()`, traps.
///
/// ### Value types
///
/// The lifecycle methods assign the pointer property, so on a struct, or a
/// C++ type imported as a value type, they have to be `mutating`, which a
/// class rejects. A macro can't tell the two apart, so a value type passes
/// `valueType: true`:
///
/// ```swift
/// @Pimpl("swiftStorage", valueType: true)
/// extension CxxPerson { … }
/// ```
///
/// A wrong value is a compile error inside the expansion. "'mutating' is not
/// valid on instance methods in classes" means the extended type is a class
/// or a C++ reference type, and `valueType: true` has to go. "Cannot assign to
/// property: 'self' is immutable" in `initPimpl` or `deinitPimpl()` means it's
/// a value type, and needs `valueType: true`.
///
/// Copying a value-type owner copies the pointer, not the storage, so the
/// copies share the storage, and the second `deinitPimpl()` frees it again.
/// For the same reason, a synthesized `Equatable` or `Hashable` conformance
/// compares the pointer, not the properties.
///
/// A noncopyable struct can't call the `mutating` `deinitPimpl()` from its
/// `deinit`, where `self` is immutable. Nothing else shares its storage, so it
/// frees it with `deinit { unsafe Self.destroyPimpl(pImpl) }`.
///
/// ### Accesses
///
/// The properties access their fields in place, as stored properties do:
/// reads don't copy, `person.nicknames.append(x)` mutates in place,
/// `&person.name` is the field's address, and a property can be noncopyable.
/// Accesses are checked for exclusivity as a class's stored properties are,
/// and freeing the storage during an access traps where that is checked at
/// run time. In a value type, an access to a property is also an access to all
/// of `self`, so `swap(&p.a, &p.b)` is rejected. `weak` and `unowned`
/// properties keep their ownership, and are read and assigned through a strong
/// copy, as stored ones are.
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
/// an initial value isn't a parameter of `initPimpl` and `allocatePimpl`;
/// any other one narrows them to its access.
///
/// ### Strict memory safety
///
/// The properties and the instance lifecycle methods are safe to use, except
/// a property of an unsafe type and the `initPimpl` that takes its value, as
/// for stored properties. The static functions take or return the raw pointer,
/// so they're `@unsafe`. If the extended type is unsafe itself, as a C++ class
/// imported as an unsafe reference is, so is every use of its properties and
/// methods. `@safe` on the extension makes those uses safe, but also hides the
/// dereference of a pointer that a pointer-typed property returns.
///
/// ### The storage from a raw pointer
///
/// Code that has only the pointer, such as a C callback, reaches a property
/// with `_pimplObject(pointer, PimplStorage.self).name`, in the file that
/// declares the `@Pimpl` extension; the pointer refers to a class instance,
/// so binding its memory to `PimplStorage` reads garbage.
///
/// - Parameters:
///   - pointer: The name of the `UnsafeMutableRawPointer?` stored property of
///     the extended type that holds the storage, which has to be an
///     identifier.
///   - valueType: Whether the extended type is a value type, whose lifecycle
///     methods are `mutating`.
@attached(memberAttribute)
@attached(
  member,
  names: named(PimplStorage), named(allocatePimpl), named(destroyPimpl),
  named(initPimpl), named(deinitPimpl))
public macro Pimpl(
  _ pointer: String = "pImpl", valueType: Bool = false
) = #externalMacro(module: "SwiftMacros", type: "PimplMacro")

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

/// Returns the storage object `pointer` refers to, at +0, trapping if it is
/// `nil`.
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
    _pimplStorageIsNil(file: file, line: line)
  }
  return unsafe unsafeBitCast(pointer, to: T.self)
}

/// Returns the storage object `pointer` refers to, at +0.
@unsafe
@export(implementation)
@_transparent
public func _pimplObject<T: AnyObject>(
  _ pointer: UnsafeMutableRawPointer, _: T.Type
) -> T {
  unsafe unsafeBitCast(pointer, to: T.self)
}

/// Traps if `pointer` isn't `nil`: `initPimpl` was called on an owner that
/// already has storage.
@unsafe
@export(implementation)
@_transparent
public func _pimplCheckUninitialized(
  _ pointer: UnsafeMutableRawPointer?,
  file: StaticString = #fileID, line: UInt = #line
) {
  if unsafe pointer != nil {
    _pimplAlreadyInitializedTrap(file: file, line: line)
  }
}

/// Returns `pointer` and sets it to `nil`, or returns `nil` if it is `nil`.
///
/// `deinitPimpl()` clears the pointer property with it, so that a non-optional
/// one gets the unavailable overload's error, which says what to change.
@unsafe
@export(implementation)
@_transparent
public func _pimplTake(
  _ pointer: inout UnsafeMutableRawPointer?
) -> UnsafeMutableRawPointer? {
  guard let result = unsafe pointer else { return nil }
  unsafe pointer = nil
  return unsafe result
}

@available(*, unavailable, message: "'@Pimpl' requires the property that holds the storage to be 'UnsafeMutableRawPointer?' or 'UnsafeMutableRawPointer!'")
@unsafe
@export(implementation)
public func _pimplTake(
  _ pointer: inout UnsafeMutableRawPointer
) -> UnsafeMutableRawPointer? {
  nil
}

/// Makes an instantaneous modify access to `value`, which traps if another
/// access to it is in progress, where exclusivity is checked at run time.
///
/// Not inlined, so that the access isn't optimized away.
@export(implementation)
@inline(never)
public func _pimplCheckExclusiveAccess<T: ~Copyable>(_ value: inout T) {}

// The traps' messages, out of line. A `precondition` in an inlined helper
// would be folded into a bare trap in optimized clients, and calling
// `fatalError` in place would grow every accessor.
//
// Program termination points, so that the optimizer doesn't assume that the
// calls release anything, which would keep the accessors' callers from
// borrowing fields without retaining them.

@export(implementation)
@inline(never)
@_semantics("programtermination_point")
internal func _pimplStorageIsNil(file: StaticString, line: UInt) -> Never {
  fatalError(
    "'@Pimpl' property used while its storage pointer is nil, before initPimpl or after deinitPimpl",
    file: file, line: line)
}

@export(implementation)
@inline(never)
@_semantics("programtermination_point")
internal func _pimplAlreadyInitializedTrap(
  file: StaticString, line: UInt
) -> Never {
  fatalError(
    "initPimpl called on an owner that already has '@Pimpl' storage",
    file: file, line: line)
}
