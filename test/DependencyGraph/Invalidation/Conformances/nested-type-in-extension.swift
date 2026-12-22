// Changing a nested type in an extension from an enum to a struct must
// recompile its users. Both the extension key (`USR@fp`) and the nested type
// node change, so this passes without needing `Node 0`.

// RUN: %empty-directory(%t)
// RUN: split-file %s %t

// Cross-module:
// RUN: %emit-module-deps -module-name A -o %t/before/A.swiftmodule \
// RUN:   %t/Outer.swift %t/before/Bg.swift
// RUN: %emit-module-deps -module-name A -o %t/after/A.swiftmodule \
// RUN:   %t/Outer.swift %t/after/Bg.swift
// RUN: %compile-deps -module-name B -I %t/before \
// RUN:   -primary-file %t/client/Use.swift \
// RUN:   -emit-reference-dependencies-path %t/client-Use.swiftdeps
// RUN: %invalidated-files \
// RUN:   --edit %t/before/A.swiftmodule %t/after/A.swiftmodule \
// RUN:   --users %t/client-Use.swiftdeps | %FileCheck --check-prefix=CROSS %s

// Intra-module:
// RUN: %compile-deps -module-name A -primary-file %t/before/Bg.swift \
// RUN:   %t/Outer.swift %t/Third.swift \
// RUN:   -emit-reference-dependencies-path %t/Bg-before.swiftdeps
// RUN: %compile-deps -module-name A -primary-file %t/after/Bg.swift \
// RUN:   %t/Outer.swift %t/Third.swift \
// RUN:   -emit-reference-dependencies-path %t/Bg-after.swiftdeps
// RUN: %compile-deps -module-name A -primary-file %t/Third.swift \
// RUN:   %t/Outer.swift %t/before/Bg.swift \
// RUN:   -emit-reference-dependencies-path %t/Third.swiftdeps
// RUN: %invalidated-files \
// RUN:   --edit %t/Bg-before.swiftdeps %t/Bg-after.swiftdeps \
// RUN:   --users %t/Third.swiftdeps | %FileCheck --check-prefix=INTRA %s

// Ensure changing `Outer.Background` recompiles a cross-module user.
// CROSS: {{^}}client-Use: recompile
// Ensure changing `Outer.Background` recompiles an intra-module user.
// INTRA: {{^}}Third: recompile

//--- Outer.swift
public struct Outer {}
//--- Third.swift
func third() -> Int { MemoryLayout<Outer.Background>.size }
//--- before/Bg.swift
extension Outer { public enum Background { case color(Int), none } }
//--- after/Bg.swift
extension Outer { public struct Background { public var color: Int } }
//--- client/Use.swift
import A
func f() -> Int { MemoryLayout<Outer.Background>.size }
