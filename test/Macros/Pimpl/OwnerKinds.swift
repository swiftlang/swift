// REQUIRES: swift_swift_parser
// REQUIRES: swift_feature_PimplMacro

// DEFINE: %{pimpl} = -plugin-path %swift-plugin-dir -enable-experimental-feature PimplMacro
// RUN: %target-swift-frontend %s %{pimpl} -emit-sil -verify -o /dev/null

// The expansion compiles for each kind of Swift owner; C++ owners are in
// test/Interop/Cxx/pimpl/owner-kinds.swift. Each `use` creates the storage,
// modifies a property, frees the storage and copies another owner's.

/// A final class.
final class SwiftFinalClass {
  var storage: UnsafeMutableRawPointer?
}

@Pimpl("storage", copyable: true)
extension SwiftFinalClass {
  var count: Int = 0
}

func use(_ owner: SwiftFinalClass, _ other: SwiftFinalClass) {
  owner.storage = SwiftFinalClass.allocatePimpl(count: 1)
  owner.count += 1
  SwiftFinalClass.destroyPimpl(owner.storage)
  owner.storage = SwiftFinalClass.copyPimpl(other.storage)
}

/// A non-final class.
class SwiftOpenClass {
  var storage: UnsafeMutableRawPointer?
}

@Pimpl("storage", copyable: true)
extension SwiftOpenClass {
  var count: Int = 0
}

func use(_ owner: SwiftOpenClass, _ other: SwiftOpenClass) {
  owner.storage = SwiftOpenClass.allocatePimpl(count: 1)
  owner.count += 1
  SwiftOpenClass.destroyPimpl(owner.storage)
  owner.storage = SwiftOpenClass.copyPimpl(other.storage)
}

/// A generic class.
final class SwiftGenericClass<T> {
  var storage: UnsafeMutableRawPointer?
}

@Pimpl("storage", copyable: true)
extension SwiftGenericClass {
  var count: Int = 0
}

func use(_ owner: SwiftGenericClass<Int>, _ other: SwiftGenericClass<Int>) {
  owner.storage = SwiftGenericClass<Int>.allocatePimpl(count: 1)
  owner.count += 1
  SwiftGenericClass<Int>.destroyPimpl(owner.storage)
  owner.storage = SwiftGenericClass<Int>.copyPimpl(other.storage)
}

/// A nested class.
enum Outer {
  final class Nested {
    var storage: UnsafeMutableRawPointer?
  }
}

@Pimpl("storage", copyable: true)
extension Outer.Nested {
  var count: Int = 0
}

func use(_ owner: Outer.Nested, _ other: Outer.Nested) {
  owner.storage = Outer.Nested.allocatePimpl(count: 1)
  owner.count += 1
  Outer.Nested.destroyPimpl(owner.storage)
  owner.storage = Outer.Nested.copyPimpl(other.storage)
}

/// A struct.
struct SwiftStruct {
  var storage: UnsafeMutableRawPointer?
}

@Pimpl("storage", copyable: true)
extension SwiftStruct {
  var count: Int = 0
}

func use(_ owner: inout SwiftStruct, _ other: borrowing SwiftStruct) {
  owner.storage = SwiftStruct.allocatePimpl(count: 1)
  owner.count += 1
  SwiftStruct.destroyPimpl(owner.storage)
  owner.storage = SwiftStruct.copyPimpl(other.storage)
}

/// A noncopyable struct.
struct SwiftNoncopyable: ~Copyable {
  var storage: UnsafeMutableRawPointer?
}

@Pimpl("storage", copyable: true)
extension SwiftNoncopyable {
  var count: Int = 0
}

func use(_ owner: inout SwiftNoncopyable, _ other: borrowing SwiftNoncopyable) {
  owner.storage = SwiftNoncopyable.allocatePimpl(count: 1)
  owner.count += 1
  SwiftNoncopyable.destroyPimpl(owner.storage)
  owner.storage = SwiftNoncopyable.copyPimpl(other.storage)
}
