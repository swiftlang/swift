// RUN: %empty-directory(%t)
// RUN: %target-swift-frontend %s -module-name Functions -clang-header-expose-decls=all-public -typecheck -verify -emit-clang-header-path %t/functions.h -enable-experimental-feature CxxExistentialInterop
// RUN: %FileCheck %s < %t/functions.h
// RUN: %FileCheck --check-prefix=INOUT %s < %t/functions.h

// RUN: %check-interop-cxx-header-in-clang(%t/functions.h -DSWIFT_CXX_INTEROP_HIDE_STL_OVERLAY)

// REQUIRES: swift_feature_CxxExistentialInterop

public func takeFloat(_ x: Float) {}

public func takesTuple(_ x: (Float, Float)) {}

public func takesVoid(_ x: ()) {}

public func returnsOptionalVoid() -> ()? { nil }

// CHECK:     takeFloat

public protocol TestProtocol {}

// CHECK: class{{.*}} TestProtocol final : public swift::_impl::SwiftExistentialType<_impl::TestProtocolTag> {

public enum MoveOnlyEnum: ~Copyable {
    case a
}

// CHECK: class MoveOnlyEnum { } SWIFT_UNAVAILABLE_MSG("non-'Copyable' enum 'MoveOnlyEnum' can not yet be represented in C++");

public struct MoveOnlyStruct: ~Copyable {
    let x: Int
}

// CHECK: class MoveOnlyStruct { } SWIFT_UNAVAILABLE_MSG("non-'Copyable' struct 'MoveOnlyStruct' can not yet be represented in C++");

// CHECK: // Unavailable in C++: Swift global function 'returnsOptionalVoid()'. Return type '()?' is not representable in C++.
// CHECK: // Unavailable in C++: Swift global function 'takesTuple(_:)'. Parameter 'x' of type '(Float, Float)' is not representable in C++.
// CHECK: // Unavailable in C++: Swift global function 'takesVoid(_:)'. Parameter 'x' of type '()' is not representable in C++.

public typealias unsupportedTypeAlias = () -> (Float, Float)

// CHECK: // Unavailable in C++: Swift type alias 'unsupportedTypeAlias'

public struct Container {
    public struct NestedStruct {}
}

public typealias unsupportedTypeAliasNested = Container.NestedStruct

// CHECK: // Unavailable in C++: Swift type alias 'unsupportedTypeAliasNested'

// Unlike '()', 'inout ()' is passed by address.
public func takesInoutVoid(_ x: inout ()) {}

// INOUT: // Unavailable in C++: Swift global function 'takesInoutVoid(_:)'. Parameter 'x' of type '()' is not representable in C++.
