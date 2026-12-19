// RUN: %target-swift-emit-module-interface(%t.swiftinterface) %s -module-name attrs -enable-experimental-feature AddressableTypes -enable-experimental-feature AddressableParameters
// RUN: %target-swift-typecheck-module-from-interface(%t.swiftinterface) -module-name attrs
// RUN: %FileCheck %s --input-file %t.swiftinterface

// REQUIRES: swift_feature_AddressableTypes
// REQUIRES: swift_feature_AddressableParameters

@_addressableForDependencies
public struct Foo {}
// CHECK: #if {{.*}} $AddressableTypes
// CHECK: @_addressableForDependencies public struct Foo
// CHECK: #else
// CHECK: {{^}}public struct Foo {
// CHECK: #endif

// rdar://195462467: `@_addressable` on a parameter must be preserved.
// CHECK: #if {{.*}} $AddressableParameters
// CHECK: @inlinable public func addressableParam<T>(_ x: borrowing @_addressable T) {}
// CHECK: #endif
@inlinable
public func addressableParam<T>(_ x: borrowing @_addressable T) {}

// CHECK: #if {{.*}} $AddressableParameters
// CHECK: public func addressableParam2(_ x: @_addressable Swift::Int)
// CHECK: #endif
public func addressableParam2(_ x: @_addressable Int) {}
