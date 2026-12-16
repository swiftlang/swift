// Changing `Name` changes same-file `UsesAlias`'s size without changing
// `UsesAlias`'s tokens. Today only `Node 0` invalidates users; guards removing
// `Node 0` arcs to structs.

// RUN: %empty-directory(%t)
// RUN: split-file %s %t

// Cross-module:
// RUN: %emit-module-deps -module-name A -o %t/before/A.swiftmodule \
// RUN:   %t/before/Types.swift
// RUN: %emit-module-deps -module-name A -o %t/after/A.swiftmodule \
// RUN:   %t/after/Types.swift
// RUN: %compile-deps -module-name B -I %t/before \
// RUN:   -primary-file %t/client/Use.swift \
// RUN:   -emit-reference-dependencies-path %t/client-Use.swiftdeps
// RUN: %invalidated-files \
// RUN:   --edit %t/before/A.swiftmodule %t/after/A.swiftmodule \
// RUN:   --users %t/client-Use.swiftdeps | %FileCheck --check-prefix=CROSS %s

// Intra-module:
// RUN: %compile-deps -module-name A -primary-file %t/before/Types.swift \
// RUN:   %t/Third.swift \
// RUN:   -emit-reference-dependencies-path %t/Types-before.swiftdeps
// RUN: %compile-deps -module-name A -primary-file %t/after/Types.swift \
// RUN:   %t/Third.swift \
// RUN:   -emit-reference-dependencies-path %t/Types-after.swiftdeps
// RUN: %compile-deps -module-name A -primary-file %t/Third.swift \
// RUN:   %t/before/Types.swift \
// RUN:   -emit-reference-dependencies-path %t/Third.swiftdeps
// RUN: %invalidated-files \
// RUN:   --edit %t/Types-before.swiftdeps %t/Types-after.swiftdeps \
// RUN:   --users %t/Third.swiftdeps | %FileCheck --check-prefix=INTRA %s

// Ensure changing `Name` recompiles a cross-module user of `UsesAlias`.
// CROSS: {{^}}client-Use: recompile
// Ensure changing `Name` recompiles an intra-module user of `UsesAlias`.
// INTRA: {{^}}Third: recompile

//--- Third.swift
func third() -> Int { MemoryLayout<UsesAlias>.size }
//--- before/Types.swift
public typealias Name = Int
public struct UsesAlias { public var name: Name = 0 }
//--- after/Types.swift
public typealias Name = Int8
public struct UsesAlias { public var name: Name = 0 }
//--- client/Use.swift
import A
func f() -> Int { MemoryLayout<UsesAlias>.size }
