// Editing `Unrelated`'s body must not recompile files using only `Used`, even
// in the same file. Guards baseline per-type body precision.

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

// Ensure editing `Unrelated`'s body skips a cross-module user of `Used`.
// CROSS: {{^}}client-Use: skip
// Ensure editing `Unrelated`'s body skips an intra-module user of `Used`.
// INTRA: {{^}}Use: skip

//--- Use.swift
func use(_ s: Used) -> Int { s.x }
//--- before/Defs.swift
public struct Used { public var x = 1 }
public struct Unrelated { public var a = 1 }
//--- after/Defs.swift
public struct Used { public var x = 1 }
public struct Unrelated { public var a = 1; public var b = 2 }
//--- client/Use.swift
import A
func use(_ s: Used) -> Int { s.x }
