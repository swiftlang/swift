// Changing a global variable's type must recompile its users. Today `gv` has
// no fingerprint and relies on `Node 0`; guards removing `Node 0` arcs to vars.

// RUN: %empty-directory(%t)
// RUN: split-file %s %t

// Cross-module:
// RUN: %emit-module-deps -module-name A -o %t/before/A.swiftmodule \
// RUN:   %t/before/V.swift
// RUN: %emit-module-deps -module-name A -o %t/after/A.swiftmodule \
// RUN:   %t/after/V.swift
// RUN: %compile-deps -module-name B -I %t/before \
// RUN:   -primary-file %t/client/Use.swift \
// RUN:   -emit-reference-dependencies-path %t/client-Use.swiftdeps
// RUN: %invalidated-files \
// RUN:   --edit %t/before/A.swiftmodule %t/after/A.swiftmodule \
// RUN:   --users %t/client-Use.swiftdeps | %FileCheck --check-prefix=CROSS %s

// Intra-module:
// RUN: %compile-deps -module-name A -primary-file %t/before/V.swift \
// RUN:   %t/Third.swift -emit-reference-dependencies-path %t/V-before.swiftdeps
// RUN: %compile-deps -module-name A -primary-file %t/after/V.swift \
// RUN:   %t/Third.swift -emit-reference-dependencies-path %t/V-after.swiftdeps
// RUN: %compile-deps -module-name A -primary-file %t/Third.swift \
// RUN:   %t/before/V.swift -emit-reference-dependencies-path %t/Third.swiftdeps
// RUN: %invalidated-files \
// RUN:   --edit %t/V-before.swiftdeps %t/V-after.swiftdeps \
// RUN:   --users %t/Third.swiftdeps | %FileCheck --check-prefix=INTRA %s

// Ensure changing `gv`'s type recompiles a cross-module reader.
// CROSS: {{^}}client-Use: recompile
// Ensure changing `gv`'s type recompiles an intra-module reader.
// INTRA: {{^}}Third: recompile

//--- Third.swift
func third() { _ = gv }
//--- before/V.swift
public var gv: Int = 0
//--- after/V.swift
public var gv: Int8 = 0
//--- client/Use.swift
import A
func f() { _ = gv }
