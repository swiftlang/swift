// Enum `Holder` stores `Settings` in an associated-value payload. Adding a
// private stored property to `Settings` changes `Holder`'s size, so two-hop
// users must recompile. Today both skip (rdar://178535430).
// XFAIL: *

// RUN: %empty-directory(%t)
// RUN: split-file %s %t

// Cross-module:
// RUN: %emit-module-deps -module-name A -o %t/before/A.swiftmodule \
// RUN:   %t/Holder.swift %t/before/Stored.swift
// RUN: %emit-module-deps -module-name A -o %t/after/A.swiftmodule \
// RUN:   %t/Holder.swift %t/after/Stored.swift
// RUN: %compile-deps -module-name B -I %t/before \
// RUN:   -primary-file %t/client/Use.swift \
// RUN:   -emit-reference-dependencies-path %t/client-Use.swiftdeps
// RUN: %invalidated-files \
// RUN:   --edit %t/before/A.swiftmodule %t/after/A.swiftmodule \
// RUN:   --users %t/client-Use.swiftdeps | %FileCheck --check-prefix=CROSS %s

// Intra-module (two waves: `Holder` recompiles in wave 1):
// RUN: %compile-deps -module-name A -primary-file %t/before/Stored.swift \
// RUN:   %t/Holder.swift %t/Third.swift \
// RUN:   -emit-reference-dependencies-path %t/Stored-before.swiftdeps
// RUN: %compile-deps -module-name A -primary-file %t/after/Stored.swift \
// RUN:   %t/Holder.swift %t/Third.swift \
// RUN:   -emit-reference-dependencies-path %t/Stored-after.swiftdeps
// RUN: %compile-deps -module-name A -primary-file %t/Third.swift \
// RUN:   %t/Holder.swift %t/before/Stored.swift \
// RUN:   -emit-reference-dependencies-path %t/Third.swiftdeps
// RUN: %compile-deps -module-name A -primary-file %t/Holder.swift \
// RUN:   %t/Third.swift %t/before/Stored.swift \
// RUN:   -emit-reference-dependencies-path %t/Holder.swiftdeps
// RUN: %compile-deps -module-name A -primary-file %t/Holder.swift \
// RUN:   %t/Third.swift %t/after/Stored.swift \
// RUN:   -emit-reference-dependencies-path %t/Holder-after.swiftdeps
// RUN: %invalidated-files \
// RUN:   --edit %t/Stored-before.swiftdeps %t/Stored-after.swiftdeps \
// RUN:   --candidate %t/Holder.swiftdeps %t/Holder-after.swiftdeps \
// RUN:   --users %t/Third.swiftdeps | %FileCheck --check-prefix=INTRA %s

// Ensure growing `Settings` recompiles a cross-module user of enum `Holder`.
// CROSS: {{^}}client-Use: recompile
// Ensure growing `Settings` recompiles an intra-module user of enum `Holder`.
// INTRA: {{^}}Third: recompile

//--- Holder.swift
public enum Holder { case one(Settings), none }
//--- Third.swift
func third() -> Int { MemoryLayout<Holder>.size }
//--- before/Stored.swift
public struct Settings { public var a = 0 }
//--- after/Stored.swift
public struct Settings { public var a = 0; private var b = 0 }
//--- client/Use.swift
import A
func use() -> Int { MemoryLayout<Holder>.size }
