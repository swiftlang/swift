// A plain caller that reads an opaque result (`some P`) without forwarding it
// reaches the underlying type through its runtime descriptor rather than naming
// it in IR, so changing the underlying type must skip recompiling callers.
// Contrast with
// KnownIssues/UnderCompilation/Semantic/opaque-result-forwarding.swift.

// RUN: %empty-directory(%t)
// RUN: split-file %s %t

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

// Ensure changing `rendered`'s underlying type skips plain cross-module users.
// CROSS: {{^}}client-Use: skip
// Ensure changing `rendered`'s underlying type skips plain intra-module users.
// INTRA: {{^}}Third: skip

//--- Outer.swift
public protocol P {}
public struct Impl1: P { public var a = 1 }
public struct Impl2: P { public var a = 1; public var b = 2 }
public struct Outer { public init() {} }
//--- before/Ext.swift
extension Outer { public var rendered: some P { Impl1() } }
//--- after/Ext.swift
extension Outer { public var rendered: some P { Impl2() } }
//--- Third.swift
func third() -> Int { MemoryLayout.size(ofValue: Outer().rendered) }
//--- client/Use.swift
import A
func use() -> Int { MemoryLayout.size(ofValue: Outer().rendered) }
