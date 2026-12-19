// RUN: %empty-directory(%t)
// RUN: split-file %s %t
// RUN: %target-swift-emit-ir \
// RUN:   -cxx-interoperability-mode=default \
// RUN:   -enable-experimental-feature PimplMacro \
// RUN:   -plugin-path %swift-plugin-dir \
// RUN:   -target %target-swift-5.8-abi-triple \
// RUN:   -module-name PimplForeignReference \
// RUN:   -I %S/Inputs \
// RUN:   %t/owners.swift \
// RUN:   -Osize | %FileCheck %s
// REQUIRES: swift_swift_parser
// REQUIRES: swift_feature_PimplMacro

// Reading a property retains the storage, and a shared reference read out of
// it, but not the owner, even at -Osize. Optional chaining, which keeps the
// `_read` coroutine out of line, isn't checked.

//--- owners.swift
import PimplOwners

final class SwiftObject {
  var value = 0
}

@inline(never) func takeObject(_ object: SwiftObject) { object.value += 1 }

@Pimpl("swiftStorage")
extension SharedOwner {
  var item: Item?
  var requiredItem: Item = Item.create(0)
  var object: SwiftObject?
}

// CHECK-LABEL: define {{.*}} @"$s21PimplForeignReference12bindOptionalyySo11SharedOwnerVF"(
// CHECK-NOT:     {{retain|release}}SharedOwner
// CHECK:         @{{_ZNK4Item4pokeEv|"\?poke@Item@@QEBAXXZ"}}
// CHECK-NOT:     {{retain|release}}SharedOwner
// CHECK:       {{^}}}
@inline(never) public func bindOptional(_ owner: SharedOwner) {
  if let item = owner.item { item.poke() }
}

// CHECK-LABEL: define {{.*}} @"$s21PimplForeignReference10callMethodyySo11SharedOwnerVF"(
// CHECK-NOT:     {{retain|release}}SharedOwner
// CHECK:         @{{_ZNK4Item4pokeEv|"\?poke@Item@@QEBAXXZ"}}
// CHECK-NOT:     {{retain|release}}SharedOwner
// CHECK:       {{^}}}
@inline(never) public func callMethod(_ owner: SharedOwner) {
  owner.requiredItem.poke()
}

// CHECK-LABEL: define {{.*}} @"$s21PimplForeignReference9passFieldyySo11SharedOwnerVF"(
// CHECK-NOT:     {{retain|release}}SharedOwner
// CHECK:         @{{_Z8takeItemP4Item|"\?takeItem@@YAXPEAUItem@@@Z"}}
// CHECK-NOT:     {{retain|release}}SharedOwner
// CHECK:       {{^}}}
@inline(never) public func passField(_ owner: SharedOwner) {
  takeItem(owner.requiredItem)
}

// CHECK-LABEL: define {{.*}} @"$s21PimplForeignReference9readValueys5Int32VSo11SharedOwnerVF"(
// CHECK-NOT:     {{retain|release}}SharedOwner
// CHECK:         load i32
// CHECK-NOT:     {{retain|release}}SharedOwner
// CHECK:       {{^}}}
@inline(never) public func readValue(_ owner: SharedOwner) -> Int32 {
  owner.requiredItem.value
}

// CHECK-LABEL: define {{.*}} @"$s21PimplForeignReference15passSwiftObjectyySo11SharedOwnerVF"(
// CHECK-NOT:     {{retain|release}}SharedOwner
// CHECK:         @"$s21PimplForeignReference10takeObjectyyAA05SwiftE0CF"
// CHECK-NOT:     {{retain|release}}SharedOwner
// CHECK:       {{^}}}
@inline(never) public func passSwiftObject(_ owner: SharedOwner) {
  if let object = owner.object { takeObject(object) }
}
