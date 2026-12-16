// Changing a conditional conformance `where` clause (`T: Q` to `T: P`) alters
// `pick(Box<X>())` overload resolution. Today `where` sits outside `{ ... }`
// and relies on `Node 0`; guards removing `Node 0` arcs to extensions.

// RUN: %empty-directory(%t)
// RUN: split-file %s %t

// Cross-module:
// RUN: %emit-module-deps -module-name A -o %t/before/A.swiftmodule \
// RUN:   %t/Proto.swift %t/before/Cond.swift
// RUN: %emit-module-deps -module-name A -o %t/after/A.swiftmodule \
// RUN:   %t/Proto.swift %t/after/Cond.swift
// RUN: %compile-deps -module-name B -I %t/before \
// RUN:   -primary-file %t/client/Use.swift \
// RUN:   -emit-reference-dependencies-path %t/client-Use.swiftdeps
// RUN: %invalidated-files \
// RUN:   --edit %t/before/A.swiftmodule %t/after/A.swiftmodule \
// RUN:   --users %t/client-Use.swiftdeps | %FileCheck --check-prefix=CROSS %s

// Intra-module:
// RUN: %compile-deps -module-name A -primary-file %t/before/Cond.swift \
// RUN:   %t/Proto.swift %t/Third.swift \
// RUN:   -emit-reference-dependencies-path %t/Cond-before.swiftdeps
// RUN: %compile-deps -module-name A -primary-file %t/after/Cond.swift \
// RUN:   %t/Proto.swift %t/Third.swift \
// RUN:   -emit-reference-dependencies-path %t/Cond-after.swiftdeps
// RUN: %compile-deps -module-name A -primary-file %t/Third.swift \
// RUN:   %t/Proto.swift %t/before/Cond.swift \
// RUN:   -emit-reference-dependencies-path %t/Third.swiftdeps
// RUN: %invalidated-files \
// RUN:   --edit %t/Cond-before.swiftdeps %t/Cond-after.swiftdeps \
// RUN:   --users %t/Third.swiftdeps | %FileCheck --check-prefix=INTRA %s

// Ensure changing `Box: R`'s `where` clause recompiles a cross-module caller.
// CROSS: {{^}}client-Use: recompile
// Ensure changing `Box: R`'s `where` clause recompiles an intra-module caller.
// INTRA: {{^}}Third: recompile

//--- Proto.swift
public protocol P {}
public protocol Q {}
public protocol R {}
public struct X: P {}
public struct Box<T> {}
//--- Third.swift
func pick<U>(_ x: U) -> Int { 1 }
func pick<U: R>(_ x: U) -> Int { 2 }
func third(_ b: Box<X>) -> Int { pick(b) }
//--- before/Cond.swift
extension Box: R where T: Q {}
//--- after/Cond.swift
extension Box: R where T: P {}
//--- client/Use.swift
import A
func pick<U>(_ x: U) -> Int { 1 }
func pick<U: R>(_ x: U) -> Int { 2 }
func use(_ b: Box<X>) -> Int { pick(b) }
