// Editing the initializer closure of a top-level `private` global with an
// explicit type must not recompile any other file or change `A.swiftmodule`.
// Today the parser hashes the closure tokens into `Node 0`, causing a
// cross-module rebuild cascade.
// rdar://183343273.
// XFAIL: *

// RUN: %empty-directory(%t)
// RUN: split-file %s %t

// Cross-module:
// RUN: %emit-module-deps -module-name A -o %t/before/A.swiftmodule \
// RUN:   %t/before/Defaults.swift
// RUN: %emit-module-deps -module-name A -o %t/after/A.swiftmodule \
// RUN:   %t/after/Defaults.swift
// RUN: %compile-deps -module-name B -I %t/before \
// RUN:   -primary-file %t/client/Use.swift \
// RUN:   -emit-reference-dependencies-path %t/client-Use.swiftdeps
// RUN: %invalidated-files \
// RUN:   --edit %t/before/A.swiftmodule %t/after/A.swiftmodule \
// RUN:   --users %t/client-Use.swiftdeps | %FileCheck --check-prefix=CROSS %s
// RUN: cmp %t/before/A.swiftmodule %t/after/A.swiftmodule

// Intra-module:
// RUN: %compile-deps -module-name A -primary-file %t/before/Defaults.swift \
// RUN:   %t/UsesFlag.swift \
// RUN:   -emit-reference-dependencies-path %t/Defaults-before.swiftdeps
// RUN: %compile-deps -module-name A -primary-file %t/after/Defaults.swift \
// RUN:   %t/UsesFlag.swift \
// RUN:   -emit-reference-dependencies-path %t/Defaults-after.swiftdeps
// RUN: %compile-deps -module-name A -primary-file %t/UsesFlag.swift \
// RUN:   %t/before/Defaults.swift \
// RUN:   -emit-reference-dependencies-path %t/UsesFlag.swiftdeps
// RUN: %invalidated-files \
// RUN:   --edit %t/Defaults-before.swiftdeps %t/Defaults-after.swiftdeps \
// RUN:   --users %t/UsesFlag.swiftdeps | %FileCheck --check-prefix=INTRA %s

// Ensure editing `private let flag`'s closure skips a cross-module client.
// CROSS: {{^}}client-Use: skip
// Ensure editing `private let flag`'s closure skips an intra-module caller.
// INTRA: {{^}}UsesFlag: skip

//--- UsesFlag.swift
func g() -> Bool { useFlag() }
//--- before/Defaults.swift
private let flag: Bool = { return true }()
public func useFlag() -> Bool { flag }
//--- after/Defaults.swift
private let flag: Bool = { return false }()
public func useFlag() -> Bool { flag }
//--- client/Use.swift
import A
func f() -> Bool { useFlag() }
