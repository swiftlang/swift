// RUN: %empty-directory(%t)
// RUN: %target-swift-frontend -emit-module -module-name keypath_protocol_identity_other %S/../Interpreter/Inputs/keypath_protocol_identity_other.swift -emit-module-path %t/keypath_protocol_identity_other.swiftmodule
// RUN: %target-swift-frontend -emit-ir -module-name identity -I %t %s | %FileCheck %s

// https://github.com/swiftlang/swift/issues/94059

import keypath_protocol_identity_other

protocol Base {
  var padding: Int { get }
  var base: Int { get }
}
protocol Derived: Base {
  var derived: Int { get }
}

// `base` and `derived` are at the same witness table offset in their
// protocols, so they must be identified by their requirement descriptors.
// CHECK: @keypath =
// CHECK-SAME: i32 34078720,
// CHECK-SAME: ptr @"$s8identity4BaseMp"
// CHECK: @keypath.{{[0-9]+}} =
// CHECK-SAME: i32 34078720,
// CHECK-SAME: ptr @"$s8identity7DerivedMp"
func local<T: Derived>(_: T.Type) -> [PartialKeyPath<T>] {
  [\T.base, \T.derived]
}

// For protocols from another module, the requirement is found through a
// resolver function, since the base descriptor is referenced indirectly.
func other<T: OtherDerived>(_: T.Type) -> [PartialKeyPath<T>] {
  [\T.base, \T.derived]
}

// CHECK-LABEL: define {{.*}}ptr @"keypath_get_requirement_$s31keypath_protocol_identity_other9OtherBaseP4baseSivgTq"(
// CHECK: ret ptr getelementptr (%swift.protocol_requirement, ptr @"$s31keypath_protocol_identity_other9OtherBaseTL", i32 2)
// CHECK-LABEL: define {{.*}}ptr @"keypath_get_requirement_$s31keypath_protocol_identity_other12OtherDerivedP7derivedSivgTq"(
// CHECK: ret ptr getelementptr (%swift.protocol_requirement, ptr @"$s31keypath_protocol_identity_other12OtherDerivedTL", i32 2)
