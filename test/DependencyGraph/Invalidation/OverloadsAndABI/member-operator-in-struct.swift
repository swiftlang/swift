// Editing a member operator `static func +++` inside `struct S` changes `S`'s
// body fingerprint. Passes without `Node 0` via `nominal(S)` / `topLevel(S)`;
// guards member operator invalidation when `Node 0` arcs are removed.

// RUN: %empty-directory(%t)
// RUN: split-file %s %t

// RUN: %emit-module-deps -module-name A -o %t/before-module/A.swiftmodule \
// RUN:   %t/S-before.swift %t/Caller.swift
// RUN: %emit-module-deps -module-name A -o %t/after-module/A.swiftmodule \
// RUN:   %t/S-after.swift %t/Caller.swift
// RUN: %compile-deps -module-name B -I %t/before-module \
// RUN:   -primary-file %t/client-Use.swift \
// RUN:   -emit-reference-dependencies-path %t/client-Use.swiftdeps
// RUN: %invalidated-files \
// RUN:   --edit %t/before-module/A.swiftmodule %t/after-module/A.swiftmodule \
// RUN:   --users %t/client-Use.swiftdeps \
// RUN:   | %FileCheck --check-prefix=CROSS %s

// RUN: %compile-deps -module-name A -primary-file %t/S-before.swift \
// RUN:   %t/Caller.swift \
// RUN:   -emit-reference-dependencies-path %t/S-before.swiftdeps
// RUN: %compile-deps -module-name A -primary-file %t/S-after.swift \
// RUN:   %t/Caller.swift \
// RUN:   -emit-reference-dependencies-path %t/S-after.swiftdeps
// RUN: %compile-deps -module-name A -primary-file %t/Caller.swift \
// RUN:   %t/S-before.swift \
// RUN:   -emit-reference-dependencies-path %t/Caller.swiftdeps
// RUN: %invalidated-files \
// RUN:   --edit %t/S-before.swiftdeps %t/S-after.swiftdeps \
// RUN:   --users %t/Caller.swiftdeps | %FileCheck --check-prefix=INTRA %s

// Ensure editing `static func +++` in `S` recompiles cross-module callers.
// CROSS: {{^}}client-Use: recompile
// Ensure editing `static func +++` in `S` recompiles intra-module callers.
// INTRA: {{^}}Caller: recompile

//--- S-before.swift
infix operator +++: AdditionPrecedence
public struct S {
  public var v: Int
  public static func +++ (a: S, b: S) -> Int { a.v + b.v }
}
//--- S-after.swift
infix operator +++: AdditionPrecedence
public struct S {
  public var v: Int
  public static func +++ (a: S, b: S) -> Int8 { Int8(a.v + b.v) }
}
//--- Caller.swift
public func call(_ x: S) -> Int { x +++ x }
//--- client-Use.swift
import A
public func use(_ x: S) -> Int { x +++ x }
