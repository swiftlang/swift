// Adding `protocol P: Q {}` when `P` previously had no inherited protocols
// changes `pick(s)` (where `S: P`) from `pick(_: Any)` to `pick<T: Q>`.
// Today `client-Use` has no arc to `nominal(P)` and relies purely on `Node 0`,
// so this guards removing `Node 0` arcs to top-level decls and protocols.

// RUN: %empty-directory(%t)
// RUN: split-file %s %t

// RUN: %emit-module-deps -module-name A -o %t/before-module/A.swiftmodule \
// RUN:   %t/Q.swift %t/P-before.swift %t/Caller.swift
// RUN: %emit-module-deps -module-name A -o %t/after-module/A.swiftmodule \
// RUN:   %t/Q.swift %t/P-after.swift %t/Caller.swift
// RUN: %compile-deps -module-name B -I %t/before-module \
// RUN:   -primary-file %t/client-Use.swift \
// RUN:   -emit-reference-dependencies-path %t/client-Use.swiftdeps
// RUN: %invalidated-files \
// RUN:   --edit %t/before-module/A.swiftmodule %t/after-module/A.swiftmodule \
// RUN:   --users %t/client-Use.swiftdeps \
// RUN:   | %FileCheck --check-prefix=CROSS %s

// RUN: %compile-deps -module-name A -primary-file %t/P-before.swift \
// RUN:   %t/Q.swift %t/Caller.swift \
// RUN:   -emit-reference-dependencies-path %t/P-before.swiftdeps
// RUN: %compile-deps -module-name A -primary-file %t/P-after.swift \
// RUN:   %t/Q.swift %t/Caller.swift \
// RUN:   -emit-reference-dependencies-path %t/P-after.swiftdeps
// RUN: %compile-deps -module-name A -primary-file %t/Caller.swift \
// RUN:   %t/Q.swift %t/P-before.swift \
// RUN:   -emit-reference-dependencies-path %t/Caller.swiftdeps
// RUN: %invalidated-files \
// RUN:   --edit %t/P-before.swiftdeps %t/P-after.swiftdeps \
// RUN:   --users %t/Caller.swiftdeps | %FileCheck --check-prefix=INTRA %s

// Ensure `protocol P: Q` recompiles cross-module callers of `pick(s)`.
// CROSS: {{^}}client-Use: recompile
// Ensure `protocol P: Q` recompiles intra-module callers of `pick(s)`.
// INTRA: {{^}}Caller: recompile

//--- Q.swift
public protocol Q {}
public struct S: P {}
//--- P-before.swift
public protocol P {}
//--- P-after.swift
public protocol P: Q {}
//--- Caller.swift
public func pick(_ x: Any) -> Int { 0 }
public func pick<T: Q>(_ x: T) -> Int { 1 }
public func call(_ s: S) -> Int { pick(s) }
//--- client-Use.swift
import A
public func pick(_ x: Any) -> Int { 0 }
public func pick<T: Q>(_ x: T) -> Int { 1 }
public func use(_ s: S) -> Int { pick(s) }
