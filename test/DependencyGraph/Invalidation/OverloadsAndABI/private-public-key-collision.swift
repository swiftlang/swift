// `private func helper(_: String)` and `public func helper(_: Int)` share one
// `topLevel(helper)` key in the module graph. Today only `Node 0` invalidates
// callers; guards removing `Node 0` arcs when overloads collide on a key.

// RUN: %empty-directory(%t)
// RUN: split-file %s %t

// Cross-module:
// RUN: %emit-module-deps -module-name A -o %t/before/A.swiftmodule \
// RUN:   %t/Other.swift %t/before/Pub.swift
// RUN: %emit-module-deps -module-name A -o %t/after/A.swiftmodule \
// RUN:   %t/Other.swift %t/after/Pub.swift
// RUN: %compile-deps -module-name B -I %t/before \
// RUN:   -primary-file %t/client/Use.swift \
// RUN:   -emit-reference-dependencies-path %t/client-Use.swiftdeps
// RUN: %invalidated-files \
// RUN:   --edit %t/before/A.swiftmodule %t/after/A.swiftmodule \
// RUN:   --users %t/client-Use.swiftdeps | %FileCheck --check-prefix=CROSS %s

// Intra-module:
// RUN: %compile-deps -module-name A -primary-file %t/before/Pub.swift \
// RUN:   %t/Other.swift %t/Third.swift \
// RUN:   -emit-reference-dependencies-path %t/Pub-before.swiftdeps
// RUN: %compile-deps -module-name A -primary-file %t/after/Pub.swift \
// RUN:   %t/Other.swift %t/Third.swift \
// RUN:   -emit-reference-dependencies-path %t/Pub-after.swiftdeps
// RUN: %compile-deps -module-name A -primary-file %t/Third.swift \
// RUN:   %t/Other.swift %t/before/Pub.swift \
// RUN:   -emit-reference-dependencies-path %t/Third.swiftdeps
// RUN: %invalidated-files \
// RUN:   --edit %t/Pub-before.swiftdeps %t/Pub-after.swiftdeps \
// RUN:   --users %t/Third.swiftdeps | %FileCheck --check-prefix=INTRA %s

// Ensure editing `public func helper` recompiles a cross-module caller.
// CROSS: {{^}}client-Use: recompile
// Ensure editing `public func helper` recompiles an intra-module caller.
// INTRA: {{^}}Third: recompile

//--- Other.swift
private func helper(_ x: String) -> String { x }
//--- Third.swift
func third() -> Int { MemoryLayout.size(ofValue: helper(1)) }
//--- before/Pub.swift
public func helper(_ x: Int) -> Int { x }
//--- after/Pub.swift
public func helper(_ x: Int) -> Int8 { Int8(x) }
//--- client/Use.swift
import A
func use() -> Int { MemoryLayout.size(ofValue: helper(1)) }
