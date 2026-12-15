// `Container` stores `Settings`. Changing `@_alignment(8)` to
// `@_alignment(16)` on `Settings` changes `MemoryLayout<Container>.alignment`,
// so intra-module two-hop users must recompile. Today `Third` skips
// (rdar://178535430), and cross-module callers rely solely on `Node 0`.
// XFAIL: *

// RUN: %empty-directory(%t)
// RUN: split-file %s %t

// RUN: %compile-deps -module-name A -primary-file %t/Settings-before.swift \
// RUN:   %t/Container.swift %t/Third.swift \
// RUN:   -emit-reference-dependencies-path %t/Settings-before.swiftdeps
// RUN: %compile-deps -module-name A -primary-file %t/Settings-after.swift \
// RUN:   %t/Container.swift %t/Third.swift \
// RUN:   -emit-reference-dependencies-path %t/Settings-after.swiftdeps
// RUN: %compile-deps -module-name A -primary-file %t/Container.swift \
// RUN:   %t/Settings-before.swift %t/Third.swift \
// RUN:   -emit-reference-dependencies-path %t/Container-before.swiftdeps
// RUN: %compile-deps -module-name A -primary-file %t/Container.swift \
// RUN:   %t/Settings-after.swift %t/Third.swift \
// RUN:   -emit-reference-dependencies-path %t/Container-after.swiftdeps
// RUN: %compile-deps -module-name A -primary-file %t/Third.swift \
// RUN:   %t/Settings-before.swift %t/Container.swift \
// RUN:   -emit-reference-dependencies-path %t/Third.swiftdeps
// RUN: %invalidated-files \
// RUN:   --edit %t/Settings-before.swiftdeps %t/Settings-after.swiftdeps \
// RUN:   --candidate %t/Container-before.swiftdeps \
// RUN:     %t/Container-after.swiftdeps \
// RUN:   --users %t/Third.swiftdeps | %FileCheck --check-prefix=INTRA %s

// Ensure changing `@_alignment` on `Settings` recompiles two-hop `Third`.
// INTRA: {{^}}Third: recompile

//--- Settings-before.swift
@_alignment(8) public struct Settings { public var a: Int = 1 }
//--- Settings-after.swift
@_alignment(16) public struct Settings { public var a: Int = 1 }
//--- Container.swift
public struct Container { public var s = Settings() }
//--- Third.swift
public func alignOf() -> Int { MemoryLayout<Container>.alignment }
