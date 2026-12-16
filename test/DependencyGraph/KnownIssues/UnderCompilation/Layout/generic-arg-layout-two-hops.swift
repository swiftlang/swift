// `Container` stores `Box<Settings>`, where `Settings` is a generic type
// argument. Adding a private stored property to `Settings` changes
// `Container`'s size, so two-hop users must recompile. Today both skip
// (rdar://178535430).
// XFAIL: *

// RUN: %empty-directory(%t)
// RUN: split-file %s %t

// Cross-module:
// RUN: %emit-module-deps -module-name A -o %t/before/A.swiftmodule \
// RUN:   %t/Box.swift %t/Container.swift %t/before/Stored.swift
// RUN: %emit-module-deps -module-name A -o %t/after/A.swiftmodule \
// RUN:   %t/Box.swift %t/Container.swift %t/after/Stored.swift
// RUN: %compile-deps -module-name B -I %t/before \
// RUN:   -primary-file %t/client/Use.swift \
// RUN:   -emit-reference-dependencies-path %t/client-Use.swiftdeps
// RUN: %invalidated-files \
// RUN:   --edit %t/before/A.swiftmodule %t/after/A.swiftmodule \
// RUN:   --users %t/client-Use.swiftdeps | %FileCheck --check-prefix=CROSS %s

// Intra-module (two waves: `Container` recompiles in wave 1):
// RUN: %compile-deps -module-name A -primary-file %t/before/Stored.swift \
// RUN:   %t/Box.swift %t/Container.swift %t/Third.swift \
// RUN:   -emit-reference-dependencies-path %t/Stored-before.swiftdeps
// RUN: %compile-deps -module-name A -primary-file %t/after/Stored.swift \
// RUN:   %t/Box.swift %t/Container.swift %t/Third.swift \
// RUN:   -emit-reference-dependencies-path %t/Stored-after.swiftdeps
// RUN: %compile-deps -module-name A -primary-file %t/Third.swift \
// RUN:   %t/Box.swift %t/Container.swift %t/before/Stored.swift \
// RUN:   -emit-reference-dependencies-path %t/Third.swiftdeps
// RUN: %compile-deps -module-name A -primary-file %t/Container.swift \
// RUN:   %t/Box.swift %t/Third.swift %t/before/Stored.swift \
// RUN:   -emit-reference-dependencies-path %t/Container.swiftdeps
// RUN: %compile-deps -module-name A -primary-file %t/Container.swift \
// RUN:   %t/Box.swift %t/Third.swift %t/after/Stored.swift \
// RUN:   -emit-reference-dependencies-path %t/Container-after.swiftdeps
// RUN: %invalidated-files \
// RUN:   --edit %t/Stored-before.swiftdeps %t/Stored-after.swiftdeps \
// RUN:   --candidate %t/Container.swiftdeps %t/Container-after.swiftdeps \
// RUN:   --users %t/Third.swiftdeps | %FileCheck --check-prefix=INTRA %s

// Ensure growing `Settings` recompiles a client user of `Box<Settings>` host.
// CROSS: {{^}}client-Use: recompile
// Ensure growing `Settings` recompiles an intra user of `Box<Settings>` host.
// INTRA: {{^}}Third: recompile

//--- Box.swift
public struct Box<T> { public var value: T }
//--- Container.swift
public struct Container { public var b: Box<Settings> }
//--- Third.swift
func third() -> Int { MemoryLayout<Container>.size }
//--- before/Stored.swift
public struct Settings { public var a = 0 }
//--- after/Stored.swift
public struct Settings { public var a = 0; private var b = 0 }
//--- client/Use.swift
import A
func use() -> Int { MemoryLayout<Container>.size }
