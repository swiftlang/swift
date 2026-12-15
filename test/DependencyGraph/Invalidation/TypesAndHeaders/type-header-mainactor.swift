// Adding `@MainActor` to a class header changes actor isolation and ABI. Today
// `@MainActor` sits outside `{ ... }` and relies on `Node 0`; guards removing
// `Node 0` arcs to classes.
// REQUIRES: concurrency

// RUN: %empty-directory(%t)
// RUN: split-file %s %t

// Cross-module:
// RUN: %emit-module-deps -module-name A -o %t/before/A.swiftmodule \
// RUN:   %t/before/C.swift
// RUN: %emit-module-deps -module-name A -o %t/after/A.swiftmodule \
// RUN:   %t/after/C.swift
// RUN: %compile-deps -module-name B -I %t/before \
// RUN:   -primary-file %t/client/Use.swift \
// RUN:   -emit-reference-dependencies-path %t/client-Use.swiftdeps
// RUN: %invalidated-files \
// RUN:   --edit %t/before/A.swiftmodule %t/after/A.swiftmodule \
// RUN:   --users %t/client-Use.swiftdeps | %FileCheck --check-prefix=CROSS %s

// Intra-module:
// RUN: %compile-deps -module-name A -primary-file %t/before/C.swift \
// RUN:   %t/Third.swift -emit-reference-dependencies-path %t/C-before.swiftdeps
// RUN: %compile-deps -module-name A -primary-file %t/after/C.swift \
// RUN:   %t/Third.swift -emit-reference-dependencies-path %t/C-after.swiftdeps
// RUN: %compile-deps -module-name A -primary-file %t/Third.swift \
// RUN:   %t/before/C.swift -emit-reference-dependencies-path %t/Third.swiftdeps
// RUN: %invalidated-files \
// RUN:   --edit %t/C-before.swiftdeps %t/C-after.swiftdeps \
// RUN:   --users %t/Third.swiftdeps | %FileCheck --check-prefix=INTRA %s

// Ensure adding `@MainActor` to `C` recompiles a cross-module method caller.
// CROSS: {{^}}client-Use: recompile
// Ensure adding `@MainActor` to `C` recompiles an intra-module method caller.
// INTRA: {{^}}Third: recompile

//--- Third.swift
func third(_ c: C) -> Int { c.m() }
//--- before/C.swift
public final class C { public func m() -> Int { 1 } }
//--- after/C.swift
@MainActor
public final class C { public func m() -> Int { 1 } }
//--- client/Use.swift
import A
func use(_ c: C) -> Int { c.m() }
