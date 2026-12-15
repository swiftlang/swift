// Changing `makeValue()`'s return type changes `gv`'s inferred type in another
// file. Across modules `gv`'s tokens stay unchanged, so today only `Node 0`
// invalidates `client-Use`; guards removing module `Node 0` arcs to globals.

// RUN: %empty-directory(%t)
// RUN: split-file %s %t

// Cross-module:
// RUN: %emit-module-deps -module-name A -o %t/before/A.swiftmodule \
// RUN:   %t/Globals.swift %t/before/Factory.swift
// RUN: %emit-module-deps -module-name A -o %t/after/A.swiftmodule \
// RUN:   %t/Globals.swift %t/after/Factory.swift
// RUN: %compile-deps -module-name B -I %t/before \
// RUN:   -primary-file %t/client/Use.swift \
// RUN:   -emit-reference-dependencies-path %t/client-Use.swiftdeps
// RUN: %invalidated-files \
// RUN:   --edit %t/before/A.swiftmodule %t/after/A.swiftmodule \
// RUN:   --users %t/client-Use.swiftdeps | %FileCheck --check-prefix=CROSS %s

// Intra-module:
// RUN: %compile-deps -module-name A -primary-file %t/before/Factory.swift \
// RUN:   %t/Globals.swift %t/Third.swift \
// RUN:   -emit-reference-dependencies-path %t/Factory-before.swiftdeps
// RUN: %compile-deps -module-name A -primary-file %t/after/Factory.swift \
// RUN:   %t/Globals.swift %t/Third.swift \
// RUN:   -emit-reference-dependencies-path %t/Factory-after.swiftdeps
// RUN: %compile-deps -module-name A -primary-file %t/Third.swift \
// RUN:   %t/Globals.swift %t/before/Factory.swift \
// RUN:   -emit-reference-dependencies-path %t/Third.swiftdeps
// RUN: %invalidated-files \
// RUN:   --edit %t/Factory-before.swiftdeps %t/Factory-after.swiftdeps \
// RUN:   --users %t/Third.swiftdeps | %FileCheck --check-prefix=INTRA %s

// Ensure changing `makeValue()`'s return type recompiles a client `gv` user.
// CROSS: {{^}}client-Use: recompile
// Ensure changing `makeValue()`'s return type recompiles an intra `gv` user.
// INTRA: {{^}}Third: recompile

//--- Globals.swift
public var gv = makeValue()
//--- Third.swift
func third() -> Int { MemoryLayout.size(ofValue: gv) }
//--- before/Factory.swift
public func makeValue() -> Int { 0 }
//--- after/Factory.swift
public func makeValue() -> Int8 { 0 }
//--- client/Use.swift
import A
func use() -> Int { MemoryLayout.size(ofValue: gv) }
