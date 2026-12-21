// REQUIRES: swift_swift_parser
// REQUIRES: swift_feature_PimplMacro

// DEFINE: %{pimpl} = -plugin-path %swift-plugin-dir -enable-experimental-feature PimplMacro
// RUN: %empty-directory(%t)
// RUN: split-file %s %t
// RUN: %target-swift-frontend %t/test.swift %{pimpl} -c -strict-memory-safety -verify -o %t/test.o
// RUN: env SWIFT_BACKTRACE="" %target-swift-frontend %t/test.swift %{pimpl} -typecheck \
// RUN:   -dump-macro-expansions 2>&1 | %FileCheck %s

// `copyable: true` adds `copyPimpl`, which copies the storage field by field;
// copying no storage gives none.

// Each field goes through `_pimplCopy`, so that a noncopyable one is an error
// that names its type (ExpansionErrors.swift).
// CHECK:      static func copyPimpl(_ pointer: UnsafeMutableRawPointer?) -> UnsafeMutableRawPointer? {
// CHECK-NEXT:   guard let pointer = unsafe pointer else { return nil }
// CHECK-NEXT:   let source = unsafe _pimplObject(pointer, PimplStorage.self)
// CHECK-NEXT:   return unsafe UnsafeMutableRawPointer(Unmanaged.passRetained(PimplStorage(
// CHECK-SAME:     name: _pimplCopy(source.name), nicknames: _pimplCopy(source.nicknames),
// CHECK-SAME:     friend: _pimplCopy(source.friend))).toOpaque())
// CHECK-NEXT: }

// The same in a nested class.
// CHECK:      static func copyPimpl(_ pointer: UnsafeMutableRawPointer?) -> UnsafeMutableRawPointer? {
// CHECK:        PimplStorage(lines: _pimplCopy(source.lines))

// With no properties, there is nothing to read.
// CHECK:      static func copyPimpl(_ pointer: UnsafeMutableRawPointer?) -> UnsafeMutableRawPointer? {
// CHECK-NEXT:   guard unsafe pointer != nil else { return nil }
// CHECK-NEXT:   return unsafe UnsafeMutableRawPointer(Unmanaged.passRetained(PimplStorage()).toOpaque())

// Without `copyable: true` there is no `copyPimpl`.
// CHECK:      @__swiftmacro_4test11NotCopyableV4name5PimplfMr_.swift
// CHECK-NOT:  copyPimpl

//--- test.swift
/// A value type with copy support.
@safe struct Person {
  var storage: UnsafeMutableRawPointer?
}

@Pimpl("storage", copyable: true)
extension Person {
  var name: String
  var nicknames: [String] = []
  weak var friend: Friend?
}

final class Friend {}

/// A nested class with copy support.
enum Outer {
  @safe final class Document {
    var pImpl: UnsafeMutableRawPointer?
  }
}

@Pimpl(copyable: true)
extension Outer.Document {
  var lines: [String] = []
}

/// With no properties, `copyPimpl` has no fields to copy.
@safe struct Empty {
  var pImpl: UnsafeMutableRawPointer?
}

@Pimpl(copyable: true)
extension Empty {}

/// `copyable: false` is the default.
@safe struct NotCopyable {
  var pImpl: UnsafeMutableRawPointer?
}

@Pimpl(copyable: false)
extension NotCopyable {
  var name: String
}

func use(_ a: inout Person, _ b: borrowing Person, _ c: Outer.Document, _ d: Outer.Document) {
  unsafe a.storage = Person.copyPimpl(b.storage)
  unsafe c.pImpl = Outer.Document.copyPimpl(d.pImpl)
}
