// Editing the branch types of an `if`-expression initializing an inferred
// `public let` changes its type. Today `topLevel(g)` has no fingerprint and
// relies on `Node 0`; guards removing `Node 0` arcs to top-level globals.

// RUN: %empty-directory(%t)
// RUN: split-file %s %t

// RUN: %emit-module-deps -module-name A -o %t/before-module/A.swiftmodule \
// RUN:   %t/G-before.swift %t/Caller.swift
// RUN: %emit-module-deps -module-name A -o %t/after-module/A.swiftmodule \
// RUN:   %t/G-after.swift %t/Caller.swift
// RUN: %compile-deps -module-name B -I %t/before-module \
// RUN:   -primary-file %t/client-Use.swift \
// RUN:   -emit-reference-dependencies-path %t/client-Use.swiftdeps
// RUN: %invalidated-files \
// RUN:   --edit %t/before-module/A.swiftmodule %t/after-module/A.swiftmodule \
// RUN:   --users %t/client-Use.swiftdeps \
// RUN:   | %FileCheck --check-prefix=CROSS %s

// RUN: %compile-deps -module-name A -primary-file %t/G-before.swift \
// RUN:   %t/Caller.swift \
// RUN:   -emit-reference-dependencies-path %t/G-before.swiftdeps
// RUN: %compile-deps -module-name A -primary-file %t/G-after.swift \
// RUN:   %t/Caller.swift -emit-reference-dependencies-path %t/G-after.swiftdeps
// RUN: %compile-deps -module-name A -primary-file %t/Caller.swift \
// RUN:   %t/G-before.swift \
// RUN:   -emit-reference-dependencies-path %t/Caller.swiftdeps
// RUN: %invalidated-files --edit %t/G-before.swiftdeps %t/G-after.swiftdeps \
// RUN:   --users %t/Caller.swiftdeps | %FileCheck --check-prefix=INTRA %s

// Ensure editing an `if`-expr inferred global recompiles cross-module callers.
// CROSS: {{^}}client-Use: recompile
// Ensure editing an `if`-expr inferred global recompiles intra-module callers.
// INTRA: {{^}}Caller: recompile

//--- G-before.swift
public let g = if true { 1 } else { 2 }
//--- G-after.swift
public let g = if true { "a" } else { "b" }
//--- Caller.swift
public func call() { _ = g }
//--- client-Use.swift
import A
public func use() { _ = g }
