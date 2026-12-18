// Adding a default argument to `pick(_: Int, _: Int)` changes `pick(1)` from
// `pick(_: Any)` to it. Today only `Node 0` invalidates callers; guards
// removing `Node 0` arcs to top-level functions.

// RUN: %empty-directory(%t)
// RUN: split-file %s %t

// Cross-module:
// RUN: %emit-module-deps -module-name A -o %t/before/A.swiftmodule \
// RUN:   %t/Other.swift %t/before/Edited.swift
// RUN: %emit-module-deps -module-name A -o %t/after/A.swiftmodule \
// RUN:   %t/Other.swift %t/after/Edited.swift
// RUN: %compile-deps -module-name B -I %t/before \
// RUN:   -primary-file %t/client/Use.swift \
// RUN:   -emit-reference-dependencies-path %t/client-Use.swiftdeps
// RUN: %invalidated-files \
// RUN:   --edit %t/before/A.swiftmodule %t/after/A.swiftmodule \
// RUN:   --users %t/client-Use.swiftdeps | %FileCheck --check-prefix=CROSS %s

// Intra-module:
// RUN: %compile-deps -module-name A -primary-file %t/before/Edited.swift \
// RUN:   %t/Other.swift %t/Third.swift \
// RUN:   -emit-reference-dependencies-path %t/Edited-before.swiftdeps
// RUN: %compile-deps -module-name A -primary-file %t/after/Edited.swift \
// RUN:   %t/Other.swift %t/Third.swift \
// RUN:   -emit-reference-dependencies-path %t/Edited-after.swiftdeps
// RUN: %compile-deps -module-name A -primary-file %t/Third.swift \
// RUN:   %t/Other.swift %t/before/Edited.swift \
// RUN:   -emit-reference-dependencies-path %t/Third.swiftdeps
// RUN: %invalidated-files \
// RUN:   --edit %t/Edited-before.swiftdeps %t/Edited-after.swiftdeps \
// RUN:   --users %t/Third.swiftdeps | %FileCheck --check-prefix=INTRA %s

// Ensure adding a default arg to `pick` recompiles a cross-module caller.
// CROSS: {{^}}client-Use: recompile
// Ensure adding a default arg to `pick` recompiles an intra-module caller.
// INTRA: {{^}}Third: recompile

//--- Other.swift
public func pick(_ x: Any) -> Int { 1 }
//--- Third.swift
func third() -> Int { pick(1) }
//--- before/Edited.swift
public func pick(_ x: Int, _ y: Int) -> Int { 2 }
//--- after/Edited.swift
public func pick(_ x: Int, _ y: Int = 0) -> Int { 2 }
//--- client/Use.swift
import A
func use() -> Int { pick(1) }
