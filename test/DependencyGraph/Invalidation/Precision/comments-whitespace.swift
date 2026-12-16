// Adding comments and whitespace at file scope or inside a type body must not
// recompile any other file. Guards baseline comment/whitespace precision.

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

// Ensure adding comments and whitespace skips a cross-module user of `S`.
// CROSS: {{^}}client-Use: skip
// Ensure adding comments and whitespace skips an intra-module user of `S`.
// INTRA: {{^}}Use: skip

//--- Use.swift
func use(_ s: S) -> Int { s.x }
//--- before/Defs.swift
public struct S { public var x = 1 }
//--- after/Defs.swift
// File-scope comment.

public struct S {
  // Body comment.
  public var x = 1
}
//--- client/Use.swift
import A
func use(_ s: S) -> Int { s.x }
