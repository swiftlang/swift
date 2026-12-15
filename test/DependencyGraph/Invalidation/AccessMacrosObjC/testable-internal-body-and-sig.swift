// Under `-enable-testing`, editing an `internal func` body must skip
// `@testable import A` clients, while editing an `internal func` signature or
// adding an `internal` conformance must recompile them. Guards `@testable`
// precision and removing `Node 0` arcs to internal top-level declarations.

// RUN: %empty-directory(%t)
// RUN: split-file %s %t

// RUN: %emit-module-deps -enable-testing -module-name A \
// RUN:   -o %t/before-body/A.swiftmodule %t/Body-before.swift
// RUN: %emit-module-deps -enable-testing -module-name A \
// RUN:   -o %t/after-body/A.swiftmodule %t/Body-after.swift
// RUN: %compile-deps -module-name B -I %t/before-body \
// RUN:   -primary-file %t/client-Body.swift \
// RUN:   -emit-reference-dependencies-path %t/client-Body.swiftdeps
// RUN: %invalidated-files \
// RUN:   --edit %t/before-body/A.swiftmodule %t/after-body/A.swiftmodule \
// RUN:   --users %t/client-Body.swiftdeps | %FileCheck --check-prefix=BODY %s

// RUN: %emit-module-deps -enable-testing -module-name A \
// RUN:   -o %t/before-sig/A.swiftmodule %t/Sig-before.swift
// RUN: %emit-module-deps -enable-testing -module-name A \
// RUN:   -o %t/after-sig/A.swiftmodule %t/Sig-after.swift %t/Ext.swift
// RUN: %compile-deps -module-name B -I %t/before-sig \
// RUN:   -primary-file %t/client-Sig.swift \
// RUN:   -emit-reference-dependencies-path %t/client-Sig.swiftdeps
// RUN: %compile-deps -module-name B -I %t/before-sig \
// RUN:   -primary-file %t/client-Conf.swift \
// RUN:   -emit-reference-dependencies-path %t/client-Conf.swiftdeps
// RUN: %invalidated-files \
// RUN:   --edit %t/before-sig/A.swiftmodule %t/after-sig/A.swiftmodule \
// RUN:   --users %t/client-Sig.swiftdeps %t/client-Conf.swiftdeps \
// RUN:   | %FileCheck --check-prefix=SIG %s

// Ensure editing an `internal func` body skips `@testable` clients.
// BODY: {{^}}client-Body: skip
// Ensure editing an `internal func` signature recompiles `@testable` clients.
// SIG: {{^}}client-Sig: recompile
// Ensure adding an `internal` conformance recompiles `@testable` clients.
// SIG: {{^}}client-Conf: recompile

//--- Body-before.swift
func bodyOnly() -> Int { 1 }
//--- Body-after.swift
func bodyOnly() -> Int { 99 }
//--- Sig-before.swift
func sigFn() -> Int { 1 }
protocol IP {}
struct S {}
//--- Sig-after.swift
func sigFn() -> Int8 { 1 }
protocol IP {}
struct S {}
//--- Ext.swift
extension S: IP {}
//--- client-Body.swift
@testable import A
func use() -> Int { bodyOnly() }
//--- client-Sig.swift
@testable import A
func use() -> Int { sigFn() }
//--- client-Conf.swift
@testable import A
func pick(_ x: Any) -> Int { 0 }
func pick<T: IP>(_ x: T) -> Int { 1 }
func use(_ s: S) -> Int { pick(s) }
