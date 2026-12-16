// Adding a more specific operator overload `+++ (S, S)` in a new file changes
// `x +++ x` from `+++ (Any, Any)`. Today `topLevel(+++)` already exists with
// no fingerprint, so cross-module invalidation relies on `Node 0`; guards
// removing `Node 0` arcs to operators and overloaded top-level functions.

// RUN: %empty-directory(%t)
// RUN: split-file %s %t

// RUN: %emit-module-deps -module-name A -o %t/before-module/A.swiftmodule \
// RUN:   %t/S.swift %t/Caller.swift
// RUN: %emit-module-deps -module-name A -o %t/after-module/A.swiftmodule \
// RUN:   %t/S.swift %t/Op.swift %t/Caller.swift
// RUN: %compile-deps -module-name B -I %t/before-module \
// RUN:   -primary-file %t/client-Use.swift \
// RUN:   -emit-reference-dependencies-path %t/client-Use.swiftdeps
// RUN: %invalidated-files \
// RUN:   --edit %t/before-module/A.swiftmodule %t/after-module/A.swiftmodule \
// RUN:   --users %t/client-Use.swiftdeps \
// RUN:   | %FileCheck --check-prefix=CROSS %s

// RUN: %compile-deps -module-name A -primary-file %t/Caller.swift \
// RUN:   %t/S.swift -emit-reference-dependencies-path %t/Caller.swiftdeps
// RUN: %compile-deps -module-name A -primary-file %t/Op.swift \
// RUN:   %t/S.swift %t/Caller.swift \
// RUN:   -emit-reference-dependencies-path %t/Op.swiftdeps
// RUN: %invalidated-files --edit - %t/Op.swiftdeps \
// RUN:   --users %t/Caller.swiftdeps | %FileCheck --check-prefix=INTRA %s

// Ensure adding `+++ (S, S)` in a new file recompiles cross-module callers.
// CROSS: {{^}}client-Use: recompile
// Ensure adding `+++ (S, S)` in a new file recompiles intra-module callers.
// INTRA: {{^}}Caller: recompile

//--- S.swift
public struct S { public var v: Int }
infix operator +++: AdditionPrecedence
public func +++ (a: Any, b: Any) -> Int { 0 }
//--- Op.swift
public func +++ (a: S, b: S) -> Int { a.v + b.v }
//--- Caller.swift
public func call(_ x: S) -> Int { x +++ x }
//--- client-Use.swift
import A
public func use(_ x: S) -> Int { x +++ x }
