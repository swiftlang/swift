// REQUIRES: swift_swift_parser
// REQUIRES: swift_feature_PimplMacro

// DEFINE: %{pimpl} = -plugin-path %swift-plugin-dir -enable-experimental-feature PimplMacro
// RUN: %empty-directory(%t)
// RUN: split-file %s %t
// RUN: %target-swift-frontend %t/test.swift %{pimpl} -c -strict-memory-safety -verify -o %t/test.o
// RUN: env SWIFT_BACKTRACE="" %target-swift-frontend %t/test.swift %{pimpl} -typecheck \
// RUN:   -dump-macro-expansions 2>&1 | %FileCheck %s

// The kinds of properties that the storage can hold.

// The storage fields keep their ownership modifiers and backticks.
// CHECK:      @unsafe private final class PimplStorage {
// CHECK-NEXT:   weak var delegate: Ref?
// CHECK-NEXT:   unowned var parent: Ref
// CHECK-NEXT:   unowned(unsafe) var unsafeParent: Ref
// CHECK:        var `default`: Int
// CHECK-NEXT:   var `inout`: Int
// CHECK-NEXT:   var `two words`: Int

// Every parameter is `consuming`, function types are `@escaping` however they
// are spelled, and labels keep backticks only where they are needed.
// CHECK:      static func allocatePimpl(
// CHECK-SAME:   callback: consuming @escaping () -> Void = {},
// CHECK-SAME:   sendableCallback: consuming @escaping @Sendable (Int) -> Int = { $0 },
// CHECK-SAME:   parenthesized: consuming @escaping (() -> Void),
// CHECK-SAME:   cFunction: consuming @escaping @convention(c) () -> Void,
// CHECK-SAME:   optionalCallback: consuming (() -> Void)? = nil,
// CHECK-SAME:   nonsending: consuming @escaping (nonisolated(nonsending) () async -> Void) = {},
// CHECK-SAME:   counter: consuming NoncopyableCounter = NoncopyableCounter(),
// CHECK-SAME:   default: consuming Int = 0, `inout`: consuming Int = 0, `two words`: consuming Int = 0,
// CHECK-SAME:   implicitlyUnwrapped: consuming Ref! = nil,
// CHECK-NEXT:   PimplStorage({{.*}} default: `default`, `inout`: `inout`, `two words`: `two words`,

// A property with an ownership modifier gets get/set accessors. The others,
// noncopyable ones included, are accessed in place.
// CHECK-LABEL: @__swiftmacro_4test5OwnerC8delegate15_PimplAccessorsfMa_.swift
// CHECK:         get {
// CHECK-NEXT:      unsafe _pimplObject(pImpl, PimplStorage.self).delegate
// CHECK:         set {
// CHECK-NEXT:      unsafe _pimplObject(pImpl, PimplStorage.self).delegate = newValue
// CHECK-LABEL: @__swiftmacro_4test5OwnerC7counter15_PimplAccessorsfMa_.swift
// CHECK:         _read {
// CHECK-NEXT:      yield unsafe _pimplObject(pImpl, PimplStorage.self).counter
// CHECK:         _modify {
// CHECK-NEXT:      yield unsafe &_pimplObject(pImpl, PimplStorage.self).counter
// CHECK-LABEL: @__swiftmacro_4test5OwnerC7default15_PimplAccessorsfMa_.swift
// CHECK:         yield unsafe &_pimplObject(pImpl, PimplStorage.self).`default`

// A generic owner's storage holds its generic parameter.
// CHECK:      @unsafe private final class PimplStorage {
// CHECK-NEXT:   var value: Value
// CHECK-NEXT:   var values: [Value]

//--- test.swift
final class Ref {}
struct NoncopyableCounter: ~Copyable { var value = 0 }

@safe final class Owner {
  var pImpl: UnsafeMutableRawPointer?
}

@Pimpl
extension Owner {
  // Ownership modifiers carry over to the storage field. These properties
  // get get/set accessors.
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

@Pimpl
extension GenericBox {
  var value: Value
  var values: [Value] = []
}

func use(_ owner: Owner, _ parent: Ref) {
  unsafe owner.pImpl = Owner.allocatePimpl(parent: parent, unsafeParent: parent, parenthesized: {}, cFunction: {})
  owner.counter.value += 1
  unsafe Owner.destroyPimpl(owner.pImpl)
}
