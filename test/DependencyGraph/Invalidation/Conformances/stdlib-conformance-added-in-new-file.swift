// Adding `extension Int: MyP {}` in a new file when `Int` already has an
// extension in module `A` changes `pick(42)` from `pick(_: Any)` to
// `pick<T: MyP>`. Because `nominal(Si)` already exists in `A.swiftmodule` with
// a fingerprint that does not update when `A` adds a conformance, cross-module
// invalidation relies on `Node 0` today (guarding `Node 0` arc removal), while
// intra-module passes under `-emit-irgen` via `nominal(Si)`.

// RUN: %empty-directory(%t)
// RUN: split-file %s %t

// RUN: %emit-module-deps -module-name A -o %t/before-module/A.swiftmodule \
// RUN:   %t/Proto.swift
// RUN: %emit-module-deps -module-name A -o %t/after-module/A.swiftmodule \
// RUN:   %t/Proto.swift %t/Ext.swift
// RUN: %compile-deps -module-name B -I %t/before-module \
// RUN:   -primary-file %t/client-Use.swift \
// RUN:   -emit-reference-dependencies-path %t/client-Use.swiftdeps
// RUN: %invalidated-files \
// RUN:   --edit %t/before-module/A.swiftmodule %t/after-module/A.swiftmodule \
// RUN:   --users %t/client-Use.swiftdeps \
// RUN:   | %FileCheck --check-prefix=CROSS %s

// RUN: %compile-deps -module-name A -primary-file %t/Caller.swift \
// RUN:   %t/Proto.swift -emit-reference-dependencies-path %t/Caller.swiftdeps
// RUN: %compile-deps -module-name A -primary-file %t/Ext.swift \
// RUN:   %t/Proto.swift %t/Caller.swift \
// RUN:   -emit-reference-dependencies-path %t/Ext.swiftdeps
// RUN: %invalidated-files --edit - %t/Ext.swiftdeps \
// RUN:   --users %t/Caller.swiftdeps | %FileCheck --check-prefix=INTRA %s

// Ensure adding `extension Int: MyP` in module `A` recompiles `client-Use`.
// CROSS: {{^}}client-Use: recompile
// Ensure adding `extension Int: MyP` in a new file recompiles `Caller`.
// INTRA: {{^}}Caller: recompile

//--- Proto.swift
public protocol MyP {}
extension Int { public func existing() -> Int { self } }
//--- Ext.swift
extension Int: MyP {}
//--- Caller.swift
public func pick(_ x: Any) -> Int { 0 }
public func pick<T: MyP>(_ x: T) -> Int { 1 }
public func call() -> Int { pick(42) }
//--- client-Use.swift
import A
public func pick(_ x: Any) -> Int { 0 }
public func pick<T: MyP>(_ x: T) -> Int { 1 }
public func use() -> Int { pick(42) }
