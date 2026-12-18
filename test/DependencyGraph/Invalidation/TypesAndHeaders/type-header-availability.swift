// Adding `@available` to a type header changes availability checking for users.
// Today `@available` sits outside `{ ... }` and relies on `Node 0`; guards
// removing `Node 0` arcs to nominals.

// RUN: %empty-directory(%t)
// RUN: split-file %s %t

// Cross-module:
// RUN: %emit-module-deps -module-name A -o %t/before/A.swiftmodule \
// RUN:   %t/before/S.swift
// RUN: %emit-module-deps -module-name A -o %t/after/A.swiftmodule \
// RUN:   %t/after/S.swift
// RUN: %compile-deps -module-name B -I %t/before \
// RUN:   -primary-file %t/client/Use.swift \
// RUN:   -emit-reference-dependencies-path %t/client-Use.swiftdeps
// RUN: %invalidated-files \
// RUN:   --edit %t/before/A.swiftmodule %t/after/A.swiftmodule \
// RUN:   --users %t/client-Use.swiftdeps | %FileCheck --check-prefix=CROSS %s

// Intra-module:
// RUN: %compile-deps -module-name A -primary-file %t/before/S.swift \
// RUN:   %t/Third.swift -emit-reference-dependencies-path %t/S-before.swiftdeps
// RUN: %compile-deps -module-name A -primary-file %t/after/S.swift \
// RUN:   %t/Third.swift -emit-reference-dependencies-path %t/S-after.swiftdeps
// RUN: %compile-deps -module-name A -primary-file %t/Third.swift \
// RUN:   %t/before/S.swift -emit-reference-dependencies-path %t/Third.swiftdeps
// RUN: %invalidated-files \
// RUN:   --edit %t/S-before.swiftdeps %t/S-after.swiftdeps \
// RUN:   --users %t/Third.swiftdeps | %FileCheck --check-prefix=INTRA %s

// Ensure adding `@available` to `S` recompiles a cross-module user.
// CROSS: {{^}}client-Use: recompile
// Ensure adding `@available` to `S` recompiles an intra-module user.
// INTRA: {{^}}Third: recompile

//--- Third.swift
func third() -> Int { MemoryLayout<S>.size }
//--- before/S.swift
public struct S { public var a = 0 }
//--- after/S.swift
@available(*, deprecated)
public struct S { public var a = 0 }
//--- client/Use.swift
import A
func use() -> Int { MemoryLayout<S>.size }
