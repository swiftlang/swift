// Editing non-inlinable function bodies (top-level, type, and extension
// methods) must not recompile other files. Guards baseline body precision.

// RUN: %empty-directory(%t)
// RUN: split-file %s %t

// Cross-module:
// RUN: %emit-module-deps -module-name A -o %t/before/A.swiftmodule \
// RUN:   %t/before/Defs.swift
// RUN: %emit-module-deps -module-name A -o %t/after/A.swiftmodule \
// RUN:   %t/after/Defs.swift
// RUN: %compile-deps -module-name B -I %t/before \
// RUN:   -primary-file %t/client/Use.swift \
// RUN:   -emit-reference-dependencies-path %t/client-Use.swiftdeps
// RUN: %invalidated-files \
// RUN:   --edit %t/before/A.swiftmodule %t/after/A.swiftmodule \
// RUN:   --users %t/client-Use.swiftdeps | %FileCheck --check-prefix=CROSS %s

// Intra-module:
// RUN: %compile-deps -module-name A -primary-file %t/before/Defs.swift \
// RUN:   %t/Use.swift \
// RUN:   -emit-reference-dependencies-path %t/Defs-before.swiftdeps
// RUN: %compile-deps -module-name A -primary-file %t/after/Defs.swift \
// RUN:   %t/Use.swift \
// RUN:   -emit-reference-dependencies-path %t/Defs-after.swiftdeps
// RUN: %compile-deps -module-name A -primary-file %t/Use.swift \
// RUN:   %t/before/Defs.swift \
// RUN:   -emit-reference-dependencies-path %t/Use.swiftdeps
// RUN: %invalidated-files \
// RUN:   --edit %t/Defs-before.swiftdeps %t/Defs-after.swiftdeps \
// RUN:   --users %t/Use.swiftdeps | %FileCheck --check-prefix=INTRA %s

// Ensure editing non-inlinable function bodies skips a cross-module caller.
// CROSS: {{^}}client-Use: skip
// Ensure editing non-inlinable function bodies skips an intra-module caller.
// INTRA: {{^}}Use: skip

//--- Use.swift
func use(_ s: S) -> Int { top() + s.m() + s.e() }
//--- before/Defs.swift
public func top() -> Int { 1 }
public struct S { public func m() -> Int { 1 } }
extension S { public func e() -> Int { 1 } }
//--- after/Defs.swift
public func top() -> Int { 2 }
public struct S { public func m() -> Int { 2 } }
extension S { public func e() -> Int { 2 } }
//--- client/Use.swift
import A
func use(_ s: S) -> Int { top() + s.m() + s.e() }
