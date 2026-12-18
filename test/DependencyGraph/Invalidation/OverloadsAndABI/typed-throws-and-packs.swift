// Editing typed throws (`throws(E1)` to `throws(E2)`) on a top-level function
// or method, or adding a constraint to a parameter pack (`each T: Equatable`),
// must recompile clients. Top-level functions rely on `Node 0` today; guards
// removing `Node 0` arcs to top-level functions.

// RUN: %empty-directory(%t)
// RUN: split-file %s %t

// RUN: %emit-module-deps -module-name A -o %t/before-module/A.swiftmodule \
// RUN:   %t/Defs-before.swift
// RUN: %emit-module-deps -module-name A -o %t/after-module/A.swiftmodule \
// RUN:   %t/Defs-after.swift
// RUN: %compile-deps -module-name B -I %t/before-module \
// RUN:   -primary-file %t/client-TopThrows.swift \
// RUN:   -emit-reference-dependencies-path %t/client-TopThrows.swiftdeps
// RUN: %compile-deps -module-name B -I %t/before-module \
// RUN:   -primary-file %t/client-MethThrows.swift \
// RUN:   -emit-reference-dependencies-path %t/client-MethThrows.swiftdeps
// RUN: %compile-deps -module-name B -I %t/before-module \
// RUN:   -primary-file %t/client-Pack.swift \
// RUN:   -emit-reference-dependencies-path %t/client-Pack.swiftdeps
// RUN: %invalidated-files \
// RUN:   --edit %t/before-module/A.swiftmodule %t/after-module/A.swiftmodule \
// RUN:   --users %t/client-TopThrows.swiftdeps %t/client-MethThrows.swiftdeps \
// RUN:     %t/client-Pack.swiftdeps | %FileCheck --check-prefix=CROSS %s

// Ensure top-level `throws(E1)` to `throws(E2)` recompiles `client-TopThrows`.
// CROSS: {{^}}client-TopThrows: recompile
// Ensure method `throws(E1)` to `throws(E2)` recompiles `client-MethThrows`.
// CROSS: {{^}}client-MethThrows: recompile
// Ensure adding a parameter-pack constraint recompiles `client-Pack`.
// CROSS: {{^}}client-Pack: recompile

//--- Defs-before.swift
public struct E1: Error {}
public struct E2: Error {}
public func work() throws(E1) -> Int { 1 }
public struct S { public func work() throws(E1) -> Int { 1 } }
public func pack<each T>(_ xs: repeat each T) -> Int { 1 }
//--- Defs-after.swift
public struct E1: Error {}
public struct E2: Error {}
public func work() throws(E2) -> Int { 1 }
public struct S { public func work() throws(E2) -> Int { 1 } }
public func pack<each T: Equatable>(_ xs: repeat each T) -> Int { 1 }
//--- client-TopThrows.swift
import A
public func use() -> Int { do { return try work() } catch { return 0 } }
//--- client-MethThrows.swift
import A
public func use(_ s: S) -> Int { do { return try s.work() } catch { return 0 } }
//--- client-Pack.swift
import A
public func use() -> Int { pack(1, "a") }
