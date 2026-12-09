// In the module graph, a declaration's fingerprint must change when something
// that it uses, but doesn't spell out, changes in another declaration: a name
// that a new type shadows, an inferred property type, an implied or inherited
// conformance, an inherited initializer, an inferred type witness or generic
// requirement, an inherited constraint, the overload that an inlinable body
// calls, inferred isolation, a property wrapper's projected value, or implicit
// Sendable. A client in another module reads the declaration already
// resolved, so it doesn't record those declarations. Typealiases are in
// typealias-change-changes-user-fingerprint.swift.
// XFAIL: *

// DEFINE: %{args} = -emit-module -module-name A -parse-as-library \
// DEFINE:   -experimental-skip-non-inlinable-function-bodies-without-types

// RUN: %empty-directory(%t)
// RUN: split-file %s %t

// RUN: %target-swift-frontend %{args} -o %t/shadow-before.swiftmodule %t/shadow-before.swift
// RUN: %target-swift-frontend %{args} -o %t/shadow-after.swiftmodule %t/shadow-after.swift
// RUN: %swift-dependency-tool --to-yaml --input-filename=%t/shadow-before.swiftmodule --output-filename=%t/shadow-before.yaml
// RUN: %swift-dependency-tool --to-yaml --input-filename=%t/shadow-after.swiftmodule --output-filename=%t/shadow-after.yaml
// RUN: cat %t/shadow-after.yaml %t/shadow-before.yaml | %FileCheck --check-prefix=CHANGED -DTYPE=1A12UsesShadowedV %s

// RUN: %target-swift-frontend %{args} -o %t/inferred-before.swiftmodule %t/inferred-before.swift
// RUN: %target-swift-frontend %{args} -o %t/inferred-after.swiftmodule %t/inferred-after.swift
// RUN: %swift-dependency-tool --to-yaml --input-filename=%t/inferred-before.swiftmodule --output-filename=%t/inferred-before.yaml
// RUN: %swift-dependency-tool --to-yaml --input-filename=%t/inferred-after.swiftmodule --output-filename=%t/inferred-after.yaml
// RUN: cat %t/inferred-after.yaml %t/inferred-before.yaml | %FileCheck --check-prefix=CHANGED -DTYPE=1A12UsesInferredV %s

// RUN: %target-swift-frontend %{args} -o %t/implied-before.swiftmodule %t/implied-before.swift
// RUN: %target-swift-frontend %{args} -o %t/implied-after.swiftmodule %t/implied-after.swift
// RUN: %swift-dependency-tool --to-yaml --input-filename=%t/implied-before.swiftmodule --output-filename=%t/implied-before.yaml
// RUN: %swift-dependency-tool --to-yaml --input-filename=%t/implied-after.swiftmodule --output-filename=%t/implied-after.yaml
// RUN: cat %t/implied-after.yaml %t/implied-before.yaml | %FileCheck --check-prefix=CHANGED -DTYPE=1A11UsesImpliedV %s

// RUN: %target-swift-frontend %{args} -o %t/inherited-conformance-before.swiftmodule %t/inherited-conformance-before.swift
// RUN: %target-swift-frontend %{args} -o %t/inherited-conformance-after.swiftmodule %t/inherited-conformance-after.swift
// RUN: %swift-dependency-tool --to-yaml --input-filename=%t/inherited-conformance-before.swiftmodule --output-filename=%t/inherited-conformance-before.yaml
// RUN: %swift-dependency-tool --to-yaml --input-filename=%t/inherited-conformance-after.swiftmodule --output-filename=%t/inherited-conformance-after.yaml
// RUN: cat %t/inherited-conformance-after.yaml %t/inherited-conformance-before.yaml | %FileCheck --check-prefix=CHANGED -DTYPE=1A3SubC %s

// RUN: %target-swift-frontend %{args} -o %t/inherited-initializer-before.swiftmodule %t/inherited-initializer-before.swift
// RUN: %target-swift-frontend %{args} -o %t/inherited-initializer-after.swiftmodule %t/inherited-initializer-after.swift
// RUN: %swift-dependency-tool --to-yaml --input-filename=%t/inherited-initializer-before.swiftmodule --output-filename=%t/inherited-initializer-before.yaml
// RUN: %swift-dependency-tool --to-yaml --input-filename=%t/inherited-initializer-after.swiftmodule --output-filename=%t/inherited-initializer-after.yaml
// RUN: cat %t/inherited-initializer-after.yaml %t/inherited-initializer-before.yaml | %FileCheck --check-prefix=CHANGED -DTYPE=1A3SubC %s

// RUN: %target-swift-frontend %{args} -o %t/type-witness-before.swiftmodule %t/type-witness-before.swift
// RUN: %target-swift-frontend %{args} -o %t/type-witness-after.swiftmodule %t/type-witness-after.swift
// RUN: %swift-dependency-tool --to-yaml --input-filename=%t/type-witness-before.swiftmodule --output-filename=%t/type-witness-before.yaml
// RUN: %swift-dependency-tool --to-yaml --input-filename=%t/type-witness-after.swiftmodule --output-filename=%t/type-witness-after.yaml
// RUN: cat %t/type-witness-after.yaml %t/type-witness-before.yaml | %FileCheck --check-prefix=CHANGED -DTYPE=1A11UsesWitnessV %s

// RUN: %target-swift-frontend %{args} -o %t/generic-before.swiftmodule %t/generic-before.swift
// RUN: %target-swift-frontend %{args} -o %t/generic-after.swiftmodule %t/generic-after.swift
// RUN: %swift-dependency-tool --to-yaml --input-filename=%t/generic-before.swiftmodule --output-filename=%t/generic-before.yaml
// RUN: %swift-dependency-tool --to-yaml --input-filename=%t/generic-after.swiftmodule --output-filename=%t/generic-after.yaml
// RUN: cat %t/generic-after.yaml %t/generic-before.yaml | %FileCheck --check-prefix=CHANGED-VALUE -DNAME=usesBox %s

// RUN: %target-swift-frontend %{args} -o %t/bound-before.swiftmodule %t/bound-before.swift
// RUN: %target-swift-frontend %{args} -o %t/bound-after.swiftmodule %t/bound-after.swift
// RUN: %swift-dependency-tool --to-yaml --input-filename=%t/bound-before.swiftmodule --output-filename=%t/bound-before.yaml
// RUN: %swift-dependency-tool --to-yaml --input-filename=%t/bound-after.swiftmodule --output-filename=%t/bound-after.yaml
// RUN: cat %t/bound-after.yaml %t/bound-before.yaml | %FileCheck --check-prefix=CHANGED -DTYPE=1A9UsesBoundP %s

// RUN: %target-swift-frontend %{args} -o %t/overload-before.swiftmodule %t/overload-before.swift
// RUN: %target-swift-frontend %{args} -o %t/overload-after.swiftmodule %t/overload-after.swift
// RUN: %swift-dependency-tool --to-yaml --input-filename=%t/overload-before.swiftmodule --output-filename=%t/overload-before.yaml
// RUN: %swift-dependency-tool --to-yaml --input-filename=%t/overload-after.swiftmodule --output-filename=%t/overload-after.yaml
// RUN: cat %t/overload-after.yaml %t/overload-before.yaml | %FileCheck --check-prefix=CHANGED-VALUE -DNAME=usesLog %s

// RUN: %target-swift-frontend %{args} -o %t/isolation-before.swiftmodule %t/isolation-before.swift
// RUN: %target-swift-frontend %{args} -o %t/isolation-after.swiftmodule %t/isolation-after.swift
// RUN: %swift-dependency-tool --to-yaml --input-filename=%t/isolation-before.swiftmodule --output-filename=%t/isolation-before.yaml
// RUN: %swift-dependency-tool --to-yaml --input-filename=%t/isolation-after.swiftmodule --output-filename=%t/isolation-after.yaml
// RUN: cat %t/isolation-after.yaml %t/isolation-before.yaml | %FileCheck --check-prefix=CHANGED -DTYPE=1A12UsesIsolatedV %s

// RUN: %target-swift-frontend %{args} -o %t/projected-before.swiftmodule %t/projected-before.swift
// RUN: %target-swift-frontend %{args} -o %t/projected-after.swiftmodule %t/projected-after.swift
// RUN: %swift-dependency-tool --to-yaml --input-filename=%t/projected-before.swiftmodule --output-filename=%t/projected-before.yaml
// RUN: %swift-dependency-tool --to-yaml --input-filename=%t/projected-after.swiftmodule --output-filename=%t/projected-after.yaml
// RUN: cat %t/projected-after.yaml %t/projected-before.yaml | %FileCheck --check-prefix=CHANGED -DTYPE=1A11UsesWrapperV %s

// RUN: %target-swift-frontend %{args} -o %t/sendable-before.swiftmodule %t/sendable-before.swift
// RUN: %target-swift-frontend %{args} -o %t/sendable-after.swiftmodule %t/sendable-after.swift
// RUN: %swift-dependency-tool --to-yaml --input-filename=%t/sendable-before.swiftmodule --output-filename=%t/sendable-before.yaml
// RUN: %swift-dependency-tool --to-yaml --input-filename=%t/sendable-after.swiftmodule --output-filename=%t/sendable-after.yaml
// RUN: cat %t/sendable-after.yaml %t/sendable-before.yaml | %FileCheck --check-prefix=CHANGED -DTYPE=1A12UsesSendableV %s

// The new graph comes first, so a `CHANGED` check also requires its fingerprint.

// CHANGED:      context: [[TYPE]]{{$}}
// CHANGED-NEXT: name: ''
// CHANGED-NEXT: fingerprint: [[FP:[0-9a-f]+]]
// CHANGED:      # Fine-grained v0
// CHANGED:      context: [[TYPE]]{{$}}
// CHANGED-NEXT: name: ''
// CHANGED-NOT:  [[FP]]
// CHANGED:      sequenceNumber:

// CHANGED-VALUE:      name: [[NAME]]{{$}}
// CHANGED-VALUE-NEXT: fingerprint: [[FP:[0-9a-f]+]]
// CHANGED-VALUE:      # Fine-grained v0
// CHANGED-VALUE:      name: [[NAME]]{{$}}
// CHANGED-VALUE-NOT:  [[FP]]
// CHANGED-VALUE:      sequenceNumber:

//--- shadow-before.swift
public struct UsesShadowed { public var text: Substring? = nil; public init() {} }

//--- shadow-after.swift
public struct Substring {}
public struct UsesShadowed { public var text: Substring? = nil; public init() {} }

//--- inferred-before.swift
public func makeItems() -> [Int] { [] }
public struct UsesInferred { public var items = makeItems(); public init() {} }

//--- inferred-after.swift
public func makeItems() -> ContiguousArray<Int> { [] }
public struct UsesInferred { public var items = makeItems(); public init() {} }

//--- implied-before.swift
public protocol Model: Hashable {}
public struct UsesImplied: Model { public init() {} }

//--- implied-after.swift
public protocol Model {}
public struct UsesImplied: Model { public init() {} }

//--- inherited-conformance-before.swift
public protocol Marker {}
open class Base { public init() {} }
open class Sub: Base {}

//--- inherited-conformance-after.swift
public protocol Marker {}
open class Base { public init() {} }
extension Base: Marker {}
open class Sub: Base {}

//--- inherited-initializer-before.swift
open class Base { public init() {} }
open class Sub: Base {}

//--- inherited-initializer-after.swift
open class Base { public init() {}; public init(value: Int) {} }
open class Sub: Base {}

//--- type-witness-before.swift
public protocol Maker { associatedtype Output; func make() -> Output }
extension Maker { public func make() -> Int { 0 } }
public struct UsesWitness: Maker { public init() {} }

//--- type-witness-after.swift
public protocol Maker { associatedtype Output; func make() -> Output }
extension Maker { public func make() -> String { "" } }
public struct UsesWitness: Maker { public init() {} }

//--- generic-before.swift
public struct Box<T> {}
public func usesBox<T>(_ box: Box<T>) {}

//--- generic-after.swift
public struct Box<T: Sendable> {}
public func usesBox<T>(_ box: Box<T>) {}

//--- bound-before.swift
public protocol Bound {}
public protocol UsesBound: Bound {}

//--- bound-after.swift
public protocol Bound: AnyObject {}
public protocol UsesBound: Bound {}

//--- overload-before.swift
public func log(_ value: Any) {}
@inlinable public func usesLog() { log(1) }

//--- overload-after.swift
public func log(_ value: Any) {}
@usableFromInline func log(_ value: Int) {}
@inlinable public func usesLog() { log(1) }

//--- isolation-before.swift
@MainActor public protocol Isolated {}
public struct UsesIsolated: Isolated { public init() {} }

//--- isolation-after.swift
public protocol Isolated {}
public struct UsesIsolated: Isolated { public init() {} }

//--- projected-before.swift
@propertyWrapper public struct Wrapper {
  public var wrappedValue: Int
  public init(wrappedValue: Int) { self.wrappedValue = wrappedValue }
}
public struct UsesWrapper { @Wrapper public var x: Int = 0; public init() {} }

//--- projected-after.swift
@propertyWrapper public struct Wrapper {
  public var wrappedValue: Int
  public var projectedValue: Int { wrappedValue }
  public init(wrappedValue: Int) { self.wrappedValue = wrappedValue }
}
public struct UsesWrapper { @Wrapper public var x: Int = 0; public init() {} }

//--- sendable-before.swift
public final class Ref {}
public struct Part { public var a = 0; public init() {} }
@frozen public struct UsesSendable { public var part = Part(); public init() {} }

//--- sendable-after.swift
public final class Ref {}
public struct Part { public var a = 0; public var ref: Ref? = nil; public init() {} }
@frozen public struct UsesSendable { public var part = Part(); public init() {} }
