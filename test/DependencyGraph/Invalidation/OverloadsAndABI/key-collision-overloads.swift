// Two files define overloads named `collide`, sharing one `topLevel(collide)`
// key in the module graph. Today only `Node 0` invalidates callers when one
// overload changes; guards removing `Node 0` arcs to overloaded functions.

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

// Ensure editing one `collide` overload recompiles a cross-module caller.
// CROSS: {{^}}client-Use: recompile
// Ensure editing one `collide` overload recompiles an intra-module caller.
// INTRA: {{^}}Third: recompile

//--- Other.swift
public func collide(_ x: String) -> String { x }
//--- Third.swift
func third() -> Int { MemoryLayout.size(ofValue: collide(1)) }
//--- before/Edited.swift
public func collide(_ x: Int) -> Int { x }
//--- after/Edited.swift
public func collide(_ x: Int) -> Int8 { Int8(x) }
//--- client/Use.swift
import A
func use() -> Int { MemoryLayout.size(ofValue: collide(1)) }
