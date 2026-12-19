// RUN: %target-swift-frontend -emit-sil -o /dev/null -verify \
// RUN:   -cxx-interoperability-mode=default \
// RUN:   -enable-experimental-feature PimplMacro \
// RUN:   -plugin-path %swift-plugin-dir \
// RUN:   -target %target-swift-5.8-abi-triple \
// RUN:   -I %S/Inputs \
// RUN:   %s
// REQUIRES: swift_swift_parser
// REQUIRES: swift_feature_PimplMacro

// The expansion compiles for each kind of C++ owner; Swift owners are in
// test/Macros/Pimpl/OwnerKinds.swift. Each `use` creates the storage,
// modifies a property, frees the storage and copies another owner's.

import PimplOwnerKinds

// A shared reference type.

@Pimpl("storage", copyable: true)
extension Shared {
  var count: Int = 0
}

func use(_ owner: Shared, _ other: Shared) {
  owner.storage = Shared.allocatePimpl(count: 1)
  owner.count += 1
  Shared.destroyPimpl(owner.storage)
  owner.storage = Shared.copyPimpl(other.storage)
}

// An immortal reference type.

@Pimpl("storage", copyable: true)
extension Immortal {
  var count: Int = 0
}

func use(_ owner: Immortal, _ other: Immortal) {
  owner.storage = Immortal.allocatePimpl(count: 1)
  owner.count += 1
  Immortal.destroyPimpl(owner.storage)
  owner.storage = Immortal.copyPimpl(other.storage)
}

// A copyable value type.

@Pimpl("storage", copyable: true)
extension CopyableValue {
  var count: Int = 0
}

func use(_ owner: inout CopyableValue, _ other: borrowing CopyableValue) {
  owner.storage = CopyableValue.allocatePimpl(count: 1)
  owner.count += 1
  CopyableValue.destroyPimpl(owner.storage)
  owner.storage = CopyableValue.copyPimpl(other.storage)
}

// A value type in a namespace.

@Pimpl("storage", copyable: true)
extension ns.NamespacedValue {
  var count: Int = 0
}

func use(_ owner: inout ns.NamespacedValue, _ other: borrowing ns.NamespacedValue) {
  owner.storage = ns.NamespacedValue.allocatePimpl(count: 1)
  owner.count += 1
  ns.NamespacedValue.destroyPimpl(owner.storage)
  owner.storage = ns.NamespacedValue.copyPimpl(other.storage)
}

// A move-only value type, which has nothing to copy from.

@Pimpl("storage")
extension MoveOnly {
  var count: Int = 0
}

func use(_ owner: inout MoveOnly) {
  owner.storage = MoveOnly.allocatePimpl(count: 1)
  owner.count += 1
  MoveOnly.destroyPimpl(owner.storage)
}
