// Adding an overload of `foo` in another file changes overload resolution.
// Across modules both share one `topLevel(foo)` key, so today only `Node 0`
// invalidates `client-Use`; guards removing module `Node 0` arcs to overloads.

// RUN: %empty-directory(%t)
// RUN: split-file %s %t

// Cross-module:
// RUN: %emit-module-deps -module-name A -o %t/before/A.swiftmodule \
// RUN:   %t/F1.swift %t/before/F2.swift
// RUN: %emit-module-deps -module-name A -o %t/after/A.swiftmodule \
// RUN:   %t/F1.swift %t/after/F2.swift
// RUN: %compile-deps -module-name B -I %t/before \
// RUN:   -primary-file %t/client/Use.swift \
// RUN:   -emit-reference-dependencies-path %t/client-Use.swiftdeps
// RUN: %invalidated-files \
// RUN:   --edit %t/before/A.swiftmodule %t/after/A.swiftmodule \
// RUN:   --users %t/client-Use.swiftdeps | %FileCheck --check-prefix=CROSS %s

// Intra-module:
// RUN: %compile-deps -module-name A -primary-file %t/before/F2.swift \
// RUN:   %t/F1.swift %t/Third.swift \
// RUN:   -emit-reference-dependencies-path %t/F2-before.swiftdeps
// RUN: %compile-deps -module-name A -primary-file %t/after/F2.swift \
// RUN:   %t/F1.swift %t/Third.swift \
// RUN:   -emit-reference-dependencies-path %t/F2-after.swiftdeps
// RUN: %compile-deps -module-name A -primary-file %t/Third.swift \
// RUN:   %t/F1.swift %t/before/F2.swift \
// RUN:   -emit-reference-dependencies-path %t/Third.swiftdeps
// RUN: %invalidated-files \
// RUN:   --edit %t/F2-before.swiftdeps %t/F2-after.swiftdeps \
// RUN:   --users %t/Third.swiftdeps | %FileCheck --check-prefix=INTRA %s

// Ensure adding `foo(_: Int)` recompiles a cross-module `foo(123)` caller.
// CROSS: {{^}}client-Use: recompile
// Ensure adding `foo(_: Int)` recompiles an intra-module `foo(123)` caller.
// INTRA: {{^}}Third: recompile

//--- F1.swift
public func foo(_ a: Any) -> Int { 1 }
//--- Third.swift
func third() -> Int { foo(123) }
//--- before/F2.swift
public struct F2 {}
//--- after/F2.swift
public struct F2 {}
public func foo(_ a: Int) -> Int { 2 }
//--- client/Use.swift
import A
func f() -> Int { foo(123) }
