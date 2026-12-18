// Making `Mode` `indirect` changes same-file `StoresMode`'s size without
// changing `StoresMode`'s tokens. Today only `Node 0` invalidates users;
// guards removing `Node 0` arcs to structs.

// RUN: %empty-directory(%t)
// RUN: split-file %s %t

// Cross-module:
// RUN: %emit-module-deps -module-name A -o %t/before/A.swiftmodule \
// RUN:   %t/before/Mode.swift
// RUN: %emit-module-deps -module-name A -o %t/after/A.swiftmodule \
// RUN:   %t/after/Mode.swift
// RUN: %compile-deps -module-name B -I %t/before \
// RUN:   -primary-file %t/client/Use.swift \
// RUN:   -emit-reference-dependencies-path %t/client-Use.swiftdeps
// RUN: %invalidated-files \
// RUN:   --edit %t/before/A.swiftmodule %t/after/A.swiftmodule \
// RUN:   --users %t/client-Use.swiftdeps | %FileCheck --check-prefix=CROSS %s

// Intra-module:
// RUN: %compile-deps -module-name A -primary-file %t/before/Mode.swift \
// RUN:   %t/Third.swift \
// RUN:   -emit-reference-dependencies-path %t/Mode-before.swiftdeps
// RUN: %compile-deps -module-name A -primary-file %t/after/Mode.swift \
// RUN:   %t/Third.swift \
// RUN:   -emit-reference-dependencies-path %t/Mode-after.swiftdeps
// RUN: %compile-deps -module-name A -primary-file %t/Third.swift \
// RUN:   %t/before/Mode.swift \
// RUN:   -emit-reference-dependencies-path %t/Third.swiftdeps
// RUN: %invalidated-files \
// RUN:   --edit %t/Mode-before.swiftdeps %t/Mode-after.swiftdeps \
// RUN:   --users %t/Third.swiftdeps | %FileCheck --check-prefix=INTRA %s

// Ensure making `Mode` `indirect` recompiles a client user of `StoresMode`.
// CROSS: {{^}}client-Use: recompile
// Ensure making `Mode` `indirect` recompiles an intra user of `StoresMode`.
// INTRA: {{^}}Third: recompile

//--- Third.swift
func third() -> Int { MemoryLayout<StoresMode>.size }
//--- before/Mode.swift
public enum Mode { case a(Int), b }
public struct StoresMode { public var m: Mode = .b }
//--- after/Mode.swift
public indirect enum Mode { case a(Int), b }
public struct StoresMode { public var m: Mode = .b }
//--- client/Use.swift
import A
func f() -> Int { MemoryLayout<StoresMode>.size }
