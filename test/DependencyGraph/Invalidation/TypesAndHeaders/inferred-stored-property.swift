// Changing `makeValue()`'s return type changes `UsesInferred`'s size via its
// inferred field `x`. Today only `Node 0` invalidates `client-Use` because
// `UsesInferred`'s tokens stay unchanged; guards removing module `Node 0` arcs.
// Contrast with the two-hop XFAIL test in KnownIssues/UnderCompilation/
// Semantic/inferred-stored-property-two-hops.swift.

// RUN: %empty-directory(%t)
// RUN: split-file %s %t

// Cross-module:
// RUN: %emit-module-deps -module-name A -o %t/before/A.swiftmodule \
// RUN:   %t/Types.swift %t/before/Factory.swift
// RUN: %emit-module-deps -module-name A -o %t/after/A.swiftmodule \
// RUN:   %t/Types.swift %t/after/Factory.swift
// RUN: %compile-deps -module-name B -I %t/before \
// RUN:   -primary-file %t/client/Use.swift \
// RUN:   -emit-reference-dependencies-path %t/client-Use.swiftdeps
// RUN: %invalidated-files \
// RUN:   --edit %t/before/A.swiftmodule %t/after/A.swiftmodule \
// RUN:   --users %t/client-Use.swiftdeps | %FileCheck --check-prefix=CROSS %s

// Intra-module:
// RUN: %compile-deps -module-name A -primary-file %t/before/Factory.swift \
// RUN:   %t/Types.swift \
// RUN:   -emit-reference-dependencies-path %t/Factory-before.swiftdeps
// RUN: %compile-deps -module-name A -primary-file %t/after/Factory.swift \
// RUN:   %t/Types.swift \
// RUN:   -emit-reference-dependencies-path %t/Factory-after.swiftdeps
// RUN: %compile-deps -module-name A -primary-file %t/Types.swift \
// RUN:   %t/before/Factory.swift \
// RUN:   -emit-reference-dependencies-path %t/Types.swiftdeps
// RUN: %invalidated-files \
// RUN:   --edit %t/Factory-before.swiftdeps %t/Factory-after.swiftdeps \
// RUN:   --users %t/Types.swiftdeps | %FileCheck --check-prefix=INTRA %s

// Ensure changing `makeValue()`'s return type recompiles a client type user.
// CROSS: {{^}}client-Use: recompile
// Ensure changing `makeValue()`'s return type recompiles `Types.swift`.
// INTRA: {{^}}Types: recompile

//--- Types.swift
public struct UsesInferred { public var x = makeValue() }
//--- before/Factory.swift
public func makeValue() -> Int { 0 }
//--- after/Factory.swift
public func makeValue() -> Int8 { 0 }
//--- client/Use.swift
import A
func use() -> Int { MemoryLayout<UsesInferred>.size }
