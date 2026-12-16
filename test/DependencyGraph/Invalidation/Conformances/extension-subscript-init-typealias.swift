// Editing an extension's `typealias`, `init`, or `subscript` rotates its own
// `nominal(S@fp)` key, invalidating callers without `Node 0`. Each member sits
// in its own extension so none can mask the others when `Node 0` is removed.

// RUN: %empty-directory(%t)
// RUN: split-file %s %t

// RUN: %emit-module-deps -module-name A -o %t/before-module/A.swiftmodule \
// RUN:   %t/S.swift %t/Ext-before.swift %t/Caller.swift
// RUN: %emit-module-deps -module-name A -o %t/after-module/A.swiftmodule \
// RUN:   %t/S.swift %t/Ext-after.swift %t/Caller.swift
// RUN: %compile-deps -module-name B -I %t/before-module \
// RUN:   -primary-file %t/client-Alias.swift \
// RUN:   -emit-reference-dependencies-path %t/client-Alias.swiftdeps
// RUN: %compile-deps -module-name B -I %t/before-module \
// RUN:   -primary-file %t/client-Init.swift \
// RUN:   -emit-reference-dependencies-path %t/client-Init.swiftdeps
// RUN: %compile-deps -module-name B -I %t/before-module \
// RUN:   -primary-file %t/client-Sub.swift \
// RUN:   -emit-reference-dependencies-path %t/client-Sub.swiftdeps
// RUN: %invalidated-files \
// RUN:   --edit %t/before-module/A.swiftmodule %t/after-module/A.swiftmodule \
// RUN:   --users %t/client-Alias.swiftdeps %t/client-Init.swiftdeps \
// RUN:     %t/client-Sub.swiftdeps | %FileCheck --check-prefix=CROSS %s

// RUN: %compile-deps -module-name A -primary-file %t/Ext-before.swift \
// RUN:   %t/S.swift %t/Caller.swift \
// RUN:   -emit-reference-dependencies-path %t/Ext-before.swiftdeps
// RUN: %compile-deps -module-name A -primary-file %t/Ext-after.swift \
// RUN:   %t/S.swift %t/Caller.swift \
// RUN:   -emit-reference-dependencies-path %t/Ext-after.swiftdeps
// RUN: %compile-deps -module-name A -primary-file %t/Caller.swift \
// RUN:   %t/S.swift %t/Ext-before.swift \
// RUN:   -emit-reference-dependencies-path %t/Caller.swiftdeps
// RUN: %invalidated-files \
// RUN:   --edit %t/Ext-before.swiftdeps %t/Ext-after.swiftdeps \
// RUN:   --users %t/Caller.swiftdeps | %FileCheck --check-prefix=INTRA %s

// Ensure editing extension `typealias Elem` recompiles `client-Alias`.
// CROSS: {{^}}client-Alias: recompile
// Ensure editing extension `init` recompiles `client-Init`.
// CROSS: {{^}}client-Init: recompile
// Ensure editing extension `subscript` recompiles `client-Sub`.
// CROSS: {{^}}client-Sub: recompile
// Ensure editing extension init/subscript/typealias recompiles `Caller`.
// INTRA: {{^}}Caller: recompile

//--- S.swift
public struct S {
  public var v: Int
  public init(raw: Int) { self.v = raw }
}
//--- Ext-before.swift
extension S { public typealias Elem = Int }
extension S { public init(_ x: Int) { self.init(raw: x) } }
extension S { public subscript(_ i: Int) -> Int { v + i } }
//--- Ext-after.swift
extension S { public typealias Elem = Int8 }
extension S { public init(_ x: Int8) { self.init(raw: Int(x)) } }
extension S { public subscript(_ i: Int) -> Int8 { Int8(v + i) } }
//--- Caller.swift
public func call() -> Int { let s = S(1); let _: S.Elem = 0; return s[0] }
//--- client-Alias.swift
import A
public func use() -> Int { MemoryLayout<S.Elem>.size }
//--- client-Init.swift
import A
public func use() -> S { S(1) }
//--- client-Sub.swift
import A
public func use(_ s: S) -> Int { s[0] }
