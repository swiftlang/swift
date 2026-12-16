// `Third` and `client-Use` use only `StoresSettings`, which stores `Settings`.
// Adding a private stored property to `Settings` changes `StoresSettings`'s
// size, so both must recompile. Today `Containers`'s fingerprints do not change
// on wave 1 and `A.swiftmodule` records no layout link, so both skip.
// rdar://178535430.
// XFAIL: *

// RUN: %empty-directory(%t)
// RUN: split-file %s %t

// Cross-module:
// RUN: %emit-module-deps -module-name A -o %t/before/A.swiftmodule \
// RUN:   %t/Containers.swift %t/before/Stored.swift
// RUN: %emit-module-deps -module-name A -o %t/after/A.swiftmodule \
// RUN:   %t/Containers.swift %t/after/Stored.swift
// RUN: %compile-deps -module-name B -I %t/before \
// RUN:   -primary-file %t/client/Use.swift \
// RUN:   -emit-reference-dependencies-path %t/client-Use.swiftdeps
// RUN: %invalidated-files \
// RUN:   --edit %t/before/A.swiftmodule %t/after/A.swiftmodule \
// RUN:   --users %t/client-Use.swiftdeps | %FileCheck --check-prefix=CROSS %s

// Intra-module (two waves: `Containers` recompiles in wave 1):
// RUN: %compile-deps -module-name A -primary-file %t/before/Stored.swift \
// RUN:   %t/Containers.swift %t/Third.swift \
// RUN:   -emit-reference-dependencies-path %t/Stored-before.swiftdeps
// RUN: %compile-deps -module-name A -primary-file %t/after/Stored.swift \
// RUN:   %t/Containers.swift %t/Third.swift \
// RUN:   -emit-reference-dependencies-path %t/Stored-after.swiftdeps
// RUN: %compile-deps -module-name A -primary-file %t/Third.swift \
// RUN:   %t/Containers.swift %t/before/Stored.swift \
// RUN:   -emit-reference-dependencies-path %t/Third.swiftdeps
// RUN: %compile-deps -module-name A -primary-file %t/Containers.swift \
// RUN:   %t/Third.swift %t/before/Stored.swift \
// RUN:   -emit-reference-dependencies-path %t/Containers.swiftdeps
// RUN: %compile-deps -module-name A -primary-file %t/Containers.swift \
// RUN:   %t/Third.swift %t/after/Stored.swift \
// RUN:   -emit-reference-dependencies-path %t/Containers-after.swiftdeps
// RUN: %invalidated-files \
// RUN:   --edit %t/Stored-before.swiftdeps %t/Stored-after.swiftdeps \
// RUN:   --candidate %t/Containers.swiftdeps %t/Containers-after.swiftdeps \
// RUN:   --users %t/Third.swiftdeps | %FileCheck --check-prefix=INTRA %s

// Ensure growing `Settings` recompiles a client user of `StoresSettings`.
// CROSS: {{^}}client-Use: recompile
// Ensure growing `Settings` recompiles an intra user of `StoresSettings`.
// INTRA: {{^}}Third: recompile

//--- Containers.swift
public struct StoresSettings { public var settings: Settings }
//--- Third.swift
func third() -> Int { MemoryLayout<StoresSettings>.size }
//--- before/Stored.swift
public struct Settings { public var a = 0 }
//--- after/Stored.swift
public struct Settings { public var a = 0; private var b = 0 }
//--- client/Use.swift
import A
func f() -> Int { MemoryLayout<StoresSettings>.size }
