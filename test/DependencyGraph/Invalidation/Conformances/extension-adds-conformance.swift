// Adding a conformance in an empty extension changes overload resolution
// (`h(_: Any)` to `h<T: P>`). The extension key stays unchanged, so today only
// `Node 0` invalidates callers; guards removing `Node 0` arcs to extensions.

// RUN: %empty-directory(%t)
// RUN: split-file %s %t

// Cross-module:
// RUN: %emit-module-deps -module-name A -o %t/before/A.swiftmodule \
// RUN:   %t/Outer.swift %t/before/Ext.swift
// RUN: %emit-module-deps -module-name A -o %t/after/A.swiftmodule \
// RUN:   %t/Outer.swift %t/after/Ext.swift
// RUN: %compile-deps -module-name B -I %t/before \
// RUN:   -primary-file %t/client/Use.swift \
// RUN:   -emit-reference-dependencies-path %t/client-Use.swiftdeps
// RUN: %invalidated-files \
// RUN:   --edit %t/before/A.swiftmodule %t/after/A.swiftmodule \
// RUN:   --users %t/client-Use.swiftdeps | %FileCheck --check-prefix=CROSS %s

// Intra-module:
// RUN: %compile-deps -module-name A -primary-file %t/before/Ext.swift \
// RUN:   %t/Outer.swift %t/Third.swift \
// RUN:   -emit-reference-dependencies-path %t/Ext-before.swiftdeps
// RUN: %compile-deps -module-name A -primary-file %t/after/Ext.swift \
// RUN:   %t/Outer.swift %t/Third.swift \
// RUN:   -emit-reference-dependencies-path %t/Ext-after.swiftdeps
// RUN: %compile-deps -module-name A -primary-file %t/Third.swift \
// RUN:   %t/Outer.swift %t/before/Ext.swift \
// RUN:   -emit-reference-dependencies-path %t/Third.swiftdeps
// RUN: %invalidated-files \
// RUN:   --edit %t/Ext-before.swiftdeps %t/Ext-after.swiftdeps \
// RUN:   --users %t/Third.swiftdeps | %FileCheck --check-prefix=INTRA %s

// Ensure adding `: P` to `extension Outer` recompiles a cross-module caller.
// CROSS: {{^}}client-Use: recompile
// Ensure adding `: P` to `extension Outer` recompiles an intra-module caller.
// INTRA: {{^}}Third: recompile

//--- Outer.swift
public struct Outer { public init() {} }
public protocol P {}
//--- Third.swift
func h<T: P>(_ t: T) -> Int { 1 }
func h(_ a: Any) -> Int { 2 }
func third() -> Int { h(Outer()) }
//--- before/Ext.swift
extension Outer {}
//--- after/Ext.swift
extension Outer: P {}
//--- client/Use.swift
import A
func h<T: P>(_ t: T) -> Int { 1 }
func h(_ a: Any) -> Int { 2 }
func f() -> Int { h(Outer()) }
