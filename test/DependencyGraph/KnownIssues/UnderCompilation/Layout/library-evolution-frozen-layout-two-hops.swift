// Under `-enable-library-evolution`, adding a private stored property to
// `@frozen` `Settings` still changes the layout of `@frozen` `StoresSettings`,
// so two-hop users must recompile. Today both skip (rdar://178535430).
// Contrast with
// Invalidation/Precision/library-evolution-resilient-layout.swift.
// XFAIL: *

// RUN: %empty-directory(%t)
// RUN: split-file %s %t

// Cross-module:
// RUN: %emit-module-deps -module-name A -enable-library-evolution \
// RUN:   -o %t/before/A.swiftmodule %t/Container.swift %t/before/Stored.swift
// RUN: %emit-module-deps -module-name A -enable-library-evolution \
// RUN:   -o %t/after/A.swiftmodule %t/Container.swift %t/after/Stored.swift
// RUN: %compile-deps -module-name B -I %t/before \
// RUN:   -primary-file %t/client/Use.swift \
// RUN:   -emit-reference-dependencies-path %t/client-Use.swiftdeps
// RUN: %invalidated-files \
// RUN:   --edit %t/before/A.swiftmodule %t/after/A.swiftmodule \
// RUN:   --users %t/client-Use.swiftdeps | %FileCheck --check-prefix=CROSS %s

// Intra-module (two waves: `Container` recompiles in wave 1):
// RUN: %compile-deps -module-name A -enable-library-evolution \
// RUN:   -primary-file %t/before/Stored.swift %t/Container.swift \
// RUN:   %t/Third.swift \
// RUN:   -emit-reference-dependencies-path %t/Stored-before.swiftdeps
// RUN: %compile-deps -module-name A -enable-library-evolution \
// RUN:   -primary-file %t/after/Stored.swift %t/Container.swift \
// RUN:   %t/Third.swift \
// RUN:   -emit-reference-dependencies-path %t/Stored-after.swiftdeps
// RUN: %compile-deps -module-name A -enable-library-evolution \
// RUN:   -primary-file %t/Third.swift %t/Container.swift \
// RUN:   %t/before/Stored.swift \
// RUN:   -emit-reference-dependencies-path %t/Third.swiftdeps
// RUN: %compile-deps -module-name A -enable-library-evolution \
// RUN:   -primary-file %t/Container.swift %t/Third.swift \
// RUN:   %t/before/Stored.swift \
// RUN:   -emit-reference-dependencies-path %t/Container.swiftdeps
// RUN: %compile-deps -module-name A -enable-library-evolution \
// RUN:   -primary-file %t/Container.swift %t/Third.swift \
// RUN:   %t/after/Stored.swift \
// RUN:   -emit-reference-dependencies-path %t/Container-after.swiftdeps
// RUN: %invalidated-files \
// RUN:   --edit %t/Stored-before.swiftdeps %t/Stored-after.swiftdeps \
// RUN:   --candidate %t/Container.swiftdeps %t/Container-after.swiftdeps \
// RUN:   --users %t/Third.swiftdeps | %FileCheck --check-prefix=INTRA %s

// Ensure growing `@frozen Settings` recompiles a client `@frozen` host user.
// CROSS: {{^}}client-Use: recompile
// Ensure growing `@frozen Settings` recompiles an intra `@frozen` host user.
// INTRA: {{^}}Third: recompile

//--- Container.swift
@frozen public struct StoresSettings { public var settings: Settings }
//--- Third.swift
func third() -> Int { MemoryLayout<StoresSettings>.size }
//--- before/Stored.swift
@frozen public struct Settings { public var a = 0 }
//--- after/Stored.swift
@frozen public struct Settings { public var a = 0; private var b = 0 }
//--- client/Use.swift
import A
func use() -> Int { MemoryLayout<StoresSettings>.size }
