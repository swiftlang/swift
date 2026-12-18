// Changing an extension member's signature must recompile its users. The
// extension key embeds its body fingerprint (`USR@fp`), so the edit replaces
// the node and passes without needing `Node 0`.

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

// Ensure changing `Outer.bar()`'s signature recompiles a cross-module caller.
// CROSS: {{^}}client-Use: recompile
// Ensure changing `Outer.bar()`'s signature recompiles an intra-module caller.
// INTRA: {{^}}Third: recompile

//--- Outer.swift
public struct Outer {}
//--- Third.swift
func third(_ o: Outer) { _ = o.bar() }
//--- before/Ext.swift
extension Outer { public func bar() -> Int { 1 } }
//--- after/Ext.swift
extension Outer { public func bar() -> Int8 { 1 } }
//--- client/Use.swift
import A
func f(_ o: Outer) { _ = o.bar() }
