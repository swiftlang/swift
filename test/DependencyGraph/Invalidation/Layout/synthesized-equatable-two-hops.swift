// `Container: Equatable` stores `Settings: Equatable`. Adding a private stored
// property to `Settings` changes `Container`'s layout and synthesized `==`.
// Passes under `-emit-irgen` because SIL type lowering evaluates `Container`'s
// stored-field conformances (`LookupConformanceRequest`), recording
// `nominal(Settings)` directly; guards two-hop invalidation without `Node 0`.

// RUN: %empty-directory(%t)
// RUN: split-file %s %t

// RUN: %emit-module-deps -module-name A -o %t/before-module/A.swiftmodule \
// RUN:   %t/Settings-before.swift %t/Container.swift %t/Third.swift
// RUN: %emit-module-deps -module-name A -o %t/after-module/A.swiftmodule \
// RUN:   %t/Settings-after.swift %t/Container.swift %t/Third.swift
// RUN: %compile-deps -module-name B -I %t/before-module \
// RUN:   -primary-file %t/client-Use.swift \
// RUN:   -emit-reference-dependencies-path %t/client-Use.swiftdeps
// RUN: %invalidated-files \
// RUN:   --edit %t/before-module/A.swiftmodule %t/after-module/A.swiftmodule \
// RUN:   --users %t/client-Use.swiftdeps \
// RUN:   | %FileCheck --check-prefix=CROSS %s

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

// Ensure growing `Settings` recompiles a cross-module `Container ==` caller.
// CROSS: {{^}}client-Use: recompile
// Ensure growing `Settings` recompiles an intra-module `Container ==` caller.
// INTRA: {{^}}Third: recompile

//--- Settings-before.swift
public struct Settings: Equatable { public var a: Int = 1 }
//--- Settings-after.swift
public struct Settings: Equatable {
  public var a: Int = 1
  private var b: Int = 2
}
//--- Container.swift
public struct Container: Equatable { public var s = Settings() }
//--- Third.swift
public func same(_ x: Container, _ y: Container) -> Bool { x == y }
//--- client-Use.swift
import A
public func use(_ x: Container, _ y: Container) -> Bool { x == y }
