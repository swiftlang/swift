// RUN: %empty-directory(%t)
// RUN: split-file %s %t

// RUN: %target-swift-emit-module-interface(%t/A.swiftinterface) %t/A.swift -module-name A -enable-experimental-feature Reparenting
// RUN: %target-swift-typecheck-module-from-interface(%t/A.swiftinterface) -module-name A
// RUN: %FileCheck %t/A.swift < %t/A.swiftinterface

// RUN: %target-swift-frontend -emit-module %t/A.swift -module-name A -enable-experimental-feature Reparenting -enable-library-evolution -o %t/A.swiftmodule
// RUN: %target-swift-emit-module-interface(%t/B.swiftinterface) %t/B.swift -module-name B -I %t
// RUN: %target-swift-typecheck-module-from-interface(%t/B.swiftinterface) -module-name B -I %t
// RUN: %FileCheck %t/B.swift --implicit-check-not '$Reparenting' < %t/B.swiftinterface

// RUN: %target-swift-emit-module-interface(%t/C.swiftinterface) %t/C.swift -module-name C
// RUN: %target-swift-typecheck-module-from-interface(%t/C.swiftinterface) -module-name C
// RUN: %FileCheck %t/C.swift --implicit-check-not '$Reparenting' < %t/C.swiftinterface

// REQUIRES: swift_feature_Reparenting

// Declarations that mention a reparentable protocol from another module don't
// need a '$Reparenting' guard. Only the module that declares the protocol
// guards it, and the declarations in that module that mention it.

//--- A.swift
// CHECK: #if compiler(>=5.3) && $Reparenting
// CHECK-NEXT: @reparentable public protocol Root {
@reparentable
public protocol Root {
  associatedtype Element
}

// CHECK: #if compiler(>=5.3) && $Reparenting
// CHECK-NEXT: public func useRoot<T>(_: T) where T : A::Root
public func useRoot<T: Root>(_: T) {}

//--- B.swift
import A

// CHECK: public struct Conforming : A::Root {
public struct Conforming: Root {
  public typealias Element = Int
}

// CHECK: public func makeConforming() -> B::Conforming
public func makeConforming() -> Conforming { Conforming() }

// CHECK: public protocol Refined : A::Root {
public protocol Refined: Root {}

// CHECK: public func generic<T>(_: T) where T : A::Root
public func generic<T: Root>(_: T) {}

// CHECK: public func existential(_: any A::Root)
public func existential(_: any Root) {}

//--- C.swift
// The standard library's reparentable array literal root protocol.

// CHECK: public func takesAnyArrayLiteral<T>(_: T.Type) where T : Swift::ExpressibleByAnyArrayLiteral
@available(SwiftStdlib 6.6, *)
public func takesAnyArrayLiteral<T: ExpressibleByAnyArrayLiteral>(_: T.Type) {}

// CHECK: public protocol MyArrayLiteral : Swift::ExpressibleByAnyArrayLiteral {
@available(SwiftStdlib 6.6, *)
public protocol MyArrayLiteral: ExpressibleByAnyArrayLiteral {}

// CHECK: public func usesMyArrayLiteral<T>(_: T.Type) where T : C::MyArrayLiteral
@available(SwiftStdlib 6.6, *)
public func usesMyArrayLiteral<T: MyArrayLiteral>(_: T.Type) {}
