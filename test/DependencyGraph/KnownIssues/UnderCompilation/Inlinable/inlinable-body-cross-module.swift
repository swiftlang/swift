// Editing an `@inlinable` top-level function's body must recompile clients
// that may have inlined it. Today the parser skips function bodies for every
// fingerprint, so nothing in `A.swiftmodule` changes and `client-Use` skips
// (rdar://195094736).
// XFAIL: *

// RUN: %empty-directory(%t)
// RUN: split-file %s %t

// RUN: %emit-module-deps -module-name A -o %t/before/A.swiftmodule \
// RUN:   %t/before/G.swift
// RUN: %emit-module-deps -module-name A -o %t/after/A.swiftmodule \
// RUN:   %t/after/G.swift
// RUN: %compile-deps -module-name B -I %t/before \
// RUN:   -primary-file %t/client/Use.swift \
// RUN:   -emit-reference-dependencies-path %t/client-Use.swiftdeps
// RUN: %invalidated-files \
// RUN:   --edit %t/before/A.swiftmodule %t/after/A.swiftmodule \
// RUN:   --users %t/client-Use.swiftdeps | %FileCheck --check-prefix=CROSS %s

// Ensure editing `@inlinable func g()`'s body recompiles a client caller.
// CROSS: {{^}}client-Use: recompile

//--- before/G.swift
@inlinable public func g() -> Int { 1 }
//--- after/G.swift
@inlinable public func g() -> Int { 2 }
//--- client/Use.swift
import A
func f() -> Int { g() }
