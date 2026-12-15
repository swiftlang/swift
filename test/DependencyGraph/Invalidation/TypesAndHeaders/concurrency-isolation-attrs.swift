// Editing Swift 6 concurrency attrs (`sending` param, `@unchecked Sendable`
// removed, `@preconcurrency` protocol removed, `@MainActor` added to a protocol
// two hops from callers, and `nonisolated` removed on an `actor` method) must
// recompile clients. The first four rely on `Node 0` today; guards removing
// `Node 0` arcs to top-level functions and type/protocol headers.
// REQUIRES: concurrency

// RUN: %empty-directory(%t)
// RUN: split-file %s %t

// RUN: %emit-module-deps -swift-version 6 -module-name A \
// RUN:   -o %t/before-module/A.swiftmodule %t/Defs-before.swift %t/Conf.swift
// RUN: %emit-module-deps -swift-version 6 -module-name A \
// RUN:   -o %t/after-module/A.swiftmodule %t/Defs-after.swift %t/Conf.swift
// RUN: %compile-deps -swift-version 6 -module-name B -I %t/before-module \
// RUN:   -primary-file %t/client-Sending.swift \
// RUN:   -emit-reference-dependencies-path %t/client-Sending.swiftdeps
// RUN: %compile-deps -swift-version 6 -module-name B -I %t/before-module \
// RUN:   -primary-file %t/client-Unchecked.swift \
// RUN:   -emit-reference-dependencies-path %t/client-Unchecked.swiftdeps
// RUN: %compile-deps -swift-version 6 -module-name B -I %t/before-module \
// RUN:   -primary-file %t/client-Preconc.swift \
// RUN:   -emit-reference-dependencies-path %t/client-Preconc.swiftdeps
// RUN: %compile-deps -swift-version 6 -module-name B -I %t/before-module \
// RUN:   -primary-file %t/client-ProtoActor.swift \
// RUN:   -emit-reference-dependencies-path %t/client-ProtoActor.swiftdeps
// RUN: %compile-deps -swift-version 6 -module-name B -I %t/before-module \
// RUN:   -primary-file %t/client-Actor.swift \
// RUN:   -emit-reference-dependencies-path %t/client-Actor.swiftdeps
// RUN: %invalidated-files \
// RUN:   --edit %t/before-module/A.swiftmodule %t/after-module/A.swiftmodule \
// RUN:   --users %t/client-Sending.swiftdeps %t/client-Unchecked.swiftdeps \
// RUN:     %t/client-Preconc.swiftdeps %t/client-ProtoActor.swiftdeps \
// RUN:     %t/client-Actor.swiftdeps | %FileCheck --check-prefix=CROSS %s

// Ensure adding `sending` to `take` recompiles `client-Sending`.
// CROSS: {{^}}client-Sending: recompile
// Ensure removing `@unchecked Sendable` recompiles `client-Unchecked`.
// CROSS: {{^}}client-Unchecked: recompile
// Ensure removing `@preconcurrency` on `PreP` recompiles `client-Preconc`.
// CROSS: {{^}}client-Preconc: recompile
// Ensure adding `@MainActor` on `IsoP` recompiles two-hop `client-ProtoActor`.
// CROSS: {{^}}client-ProtoActor: recompile
// Ensure removing `nonisolated` on `MyActor.id` recompiles `client-Actor`.
// CROSS: {{^}}client-Actor: recompile

//--- Conf.swift
public struct IsoImpl: IsoP {
  public init() {}
  public func work() -> Int { 1 }
}
//--- Defs-before.swift
public final class Box { public init() {} }
public func take(_ b: Box) {}
public final class Holder: @unchecked Sendable { public var x = 1 }
@preconcurrency public protocol PreP: Sendable { func f() }
public protocol IsoP { func work() -> Int }
public actor MyActor {
  public nonisolated func id() -> Int { 1 }
}
//--- Defs-after.swift
public final class Box { public init() {} }
public func take(_ b: sending Box) {}
public final class Holder { public var x = 1 }
public protocol PreP: Sendable { func f() }
@MainActor public protocol IsoP { func work() -> Int }
public actor MyActor {
  public func id() -> Int { 1 }
}
//--- client-Sending.swift
import A
public func use(_ b: Box) { take(b) }
//--- client-Unchecked.swift
import A
func req<T: Sendable>(_ x: T) {}
public func use(_ h: Holder) { req(h) }
//--- client-Preconc.swift
import A
public class C: PreP { public var x = 0; public func f() {} }
//--- client-ProtoActor.swift
import A
public func use(_ s: IsoImpl) -> Int { s.work() }
//--- client-Actor.swift
import A
public func use(_ a: MyActor) -> Int { a.id() }
