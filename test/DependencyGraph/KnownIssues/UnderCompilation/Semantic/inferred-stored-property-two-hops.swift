// `Third` uses only `UsesInferred`, whose stored property `x` infers its type
// from `makeValue()`. Changing `makeValue()`'s return type changes
// `UsesInferred`'s size, so `Third` must recompile. Today `Types`'s tokens and
// fingerprints stay unchanged in wave 1, so no wave 2 reaches `Third`
// (rdar://195095593).
// Contrast with Invalidation/TypesAndHeaders/inferred-stored-property.swift.
// XFAIL: *

// RUN: %empty-directory(%t)
// RUN: split-file %s %t

// Intra-module (two waves: `Types` recompiles in wave 1):
// RUN: %compile-deps -module-name A -primary-file %t/before/Factory.swift \
// RUN:   %t/Types.swift %t/Third.swift \
// RUN:   -emit-reference-dependencies-path %t/Factory-before.swiftdeps
// RUN: %compile-deps -module-name A -primary-file %t/after/Factory.swift \
// RUN:   %t/Types.swift %t/Third.swift \
// RUN:   -emit-reference-dependencies-path %t/Factory-after.swiftdeps
// RUN: %compile-deps -module-name A -primary-file %t/Third.swift \
// RUN:   %t/Types.swift %t/before/Factory.swift \
// RUN:   -emit-reference-dependencies-path %t/Third.swiftdeps
// RUN: %compile-deps -module-name A -primary-file %t/Types.swift \
// RUN:   %t/Third.swift %t/before/Factory.swift \
// RUN:   -emit-reference-dependencies-path %t/Types.swiftdeps
// RUN: %compile-deps -module-name A -primary-file %t/Types.swift \
// RUN:   %t/Third.swift %t/after/Factory.swift \
// RUN:   -emit-reference-dependencies-path %t/Types-after.swiftdeps
// RUN: %invalidated-files \
// RUN:   --edit %t/Factory-before.swiftdeps %t/Factory-after.swiftdeps \
// RUN:   --candidate %t/Types.swiftdeps %t/Types-after.swiftdeps \
// RUN:   --users %t/Third.swiftdeps | %FileCheck --check-prefix=INTRA %s

// Ensure changing `makeValue()`'s type recompiles two-hop user `Third.swift`.
// INTRA: {{^}}Third: recompile

//--- Types.swift
public struct UsesInferred { public var x = makeValue() }
//--- Third.swift
func third() -> Int { MemoryLayout<UsesInferred>.size }
//--- before/Factory.swift
public func makeValue() -> Int { 0 }
//--- after/Factory.swift
public func makeValue() -> Int8 { 0 }
