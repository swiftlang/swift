// `Third` uses only `UsesAlias`, whose stored property has type `Name`.
// Changing `Name` changes `UsesAlias`'s size, so `Third` must recompile. Today
// `Types`'s fingerprints stay unchanged in wave 1, so wave 2 skips `Third`
// (rdar://195095593).
// XFAIL: *

// RUN: %empty-directory(%t)
// RUN: split-file %s %t

// Intra-module (two waves: `Types` recompiles in wave 1):
// RUN: %compile-deps -module-name A -primary-file %t/before/Aliases.swift \
// RUN:   %t/Types.swift %t/Third.swift \
// RUN:   -emit-reference-dependencies-path %t/Aliases-before.swiftdeps
// RUN: %compile-deps -module-name A -primary-file %t/after/Aliases.swift \
// RUN:   %t/Types.swift %t/Third.swift \
// RUN:   -emit-reference-dependencies-path %t/Aliases-after.swiftdeps
// RUN: %compile-deps -module-name A -primary-file %t/Third.swift \
// RUN:   %t/Types.swift %t/before/Aliases.swift \
// RUN:   -emit-reference-dependencies-path %t/Third.swiftdeps
// RUN: %compile-deps -module-name A -primary-file %t/Types.swift \
// RUN:   %t/Third.swift %t/before/Aliases.swift \
// RUN:   -emit-reference-dependencies-path %t/Types.swiftdeps
// RUN: %compile-deps -module-name A -primary-file %t/Types.swift \
// RUN:   %t/Third.swift %t/after/Aliases.swift \
// RUN:   -emit-reference-dependencies-path %t/Types-after.swiftdeps
// RUN: %invalidated-files \
// RUN:   --edit %t/Aliases-before.swiftdeps %t/Aliases-after.swiftdeps \
// RUN:   --candidate %t/Types.swiftdeps %t/Types-after.swiftdeps \
// RUN:   --users %t/Third.swiftdeps | %FileCheck --check-prefix=INTRA %s

// Ensure changing `Name` recompiles two-hop `UsesAlias` user `Third.swift`.
// INTRA: {{^}}Third: recompile

//--- Types.swift
public struct UsesAlias { public var name: Name = 0 }
//--- Third.swift
func third() -> Int { MemoryLayout<UsesAlias>.size }
//--- before/Aliases.swift
public typealias Name = Int
//--- after/Aliases.swift
public typealias Name = Int8
