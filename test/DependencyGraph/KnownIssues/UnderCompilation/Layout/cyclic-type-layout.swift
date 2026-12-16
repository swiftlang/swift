// `Node` stores `Settings` inline and a reference to class `Link` (which
// stores `Node`), forming a cycle `Node -> Link -> Node`. Adding a private
// stored property to `Settings` grows `Node`, so two-hop users must recompile
// without cycling during layout traversal. Today both skip (rdar://178535430).
// XFAIL: *

// RUN: %empty-directory(%t)
// RUN: split-file %s %t

// Cross-module:
// RUN: %emit-module-deps -module-name A -o %t/before/A.swiftmodule \
// RUN:   %t/Graph.swift %t/before/Stored.swift
// RUN: %emit-module-deps -module-name A -o %t/after/A.swiftmodule \
// RUN:   %t/Graph.swift %t/after/Stored.swift
// RUN: %compile-deps -module-name B -I %t/before \
// RUN:   -primary-file %t/client/Use.swift \
// RUN:   -emit-reference-dependencies-path %t/client-Use.swiftdeps
// RUN: %invalidated-files \
// RUN:   --edit %t/before/A.swiftmodule %t/after/A.swiftmodule \
// RUN:   --users %t/client-Use.swiftdeps | %FileCheck --check-prefix=CROSS %s

// Intra-module (two waves: `Graph` recompiles in wave 1):
// RUN: %compile-deps -module-name A -primary-file %t/before/Stored.swift \
// RUN:   %t/Graph.swift %t/Third.swift \
// RUN:   -emit-reference-dependencies-path %t/Stored-before.swiftdeps
// RUN: %compile-deps -module-name A -primary-file %t/after/Stored.swift \
// RUN:   %t/Graph.swift %t/Third.swift \
// RUN:   -emit-reference-dependencies-path %t/Stored-after.swiftdeps
// RUN: %compile-deps -module-name A -primary-file %t/Third.swift \
// RUN:   %t/Graph.swift %t/before/Stored.swift \
// RUN:   -emit-reference-dependencies-path %t/Third.swiftdeps
// RUN: %compile-deps -module-name A -primary-file %t/Graph.swift \
// RUN:   %t/Third.swift %t/before/Stored.swift \
// RUN:   -emit-reference-dependencies-path %t/Graph.swiftdeps
// RUN: %compile-deps -module-name A -primary-file %t/Graph.swift \
// RUN:   %t/Third.swift %t/after/Stored.swift \
// RUN:   -emit-reference-dependencies-path %t/Graph-after.swiftdeps
// RUN: %invalidated-files \
// RUN:   --edit %t/Stored-before.swiftdeps %t/Stored-after.swiftdeps \
// RUN:   --candidate %t/Graph.swiftdeps %t/Graph-after.swiftdeps \
// RUN:   --users %t/Third.swiftdeps | %FileCheck --check-prefix=INTRA %s

// Ensure growing `Settings` recompiles a cross-module user of cyclic `Node`.
// CROSS: {{^}}client-Use: recompile
// Ensure growing `Settings` recompiles an intra-module user of cyclic `Node`.
// INTRA: {{^}}Third: recompile

//--- Graph.swift
public final class Link { public var node: Node? }
public struct Node { public var settings: Settings; public var next: Link? }
//--- Third.swift
func third() -> Int { MemoryLayout<Node>.size }
//--- before/Stored.swift
public struct Settings { public var a = 0 }
//--- after/Stored.swift
public struct Settings { public var a = 0; private var b = 0 }
//--- client/Use.swift
import A
func use() -> Int { MemoryLayout<Node>.size }
