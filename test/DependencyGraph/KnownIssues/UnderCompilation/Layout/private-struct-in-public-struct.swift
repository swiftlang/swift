// Public `Outer` stores same-file `private struct Secret`. Adding a field to
// `Secret` grows `Outer`, so users must recompile. Because the edit is inside
// `Secret`'s body, neither `Node 0` nor `Outer`'s fingerprint changes, so both
// skip today (rdar://178535430).
// XFAIL: *

// RUN: %empty-directory(%t)
// RUN: split-file %s %t

// Cross-module:
// RUN: %emit-module-deps -module-name A -o %t/before/A.swiftmodule \
// RUN:   %t/before/Outer.swift
// RUN: %emit-module-deps -module-name A -o %t/after/A.swiftmodule \
// RUN:   %t/after/Outer.swift
// RUN: %compile-deps -module-name B -I %t/before \
// RUN:   -primary-file %t/client/Use.swift \
// RUN:   -emit-reference-dependencies-path %t/client-Use.swiftdeps
// RUN: %invalidated-files \
// RUN:   --edit %t/before/A.swiftmodule %t/after/A.swiftmodule \
// RUN:   --users %t/client-Use.swiftdeps | %FileCheck --check-prefix=CROSS %s

// Intra-module:
// RUN: %compile-deps -module-name A -primary-file %t/before/Outer.swift \
// RUN:   %t/Third.swift \
// RUN:   -emit-reference-dependencies-path %t/Outer-before.swiftdeps
// RUN: %compile-deps -module-name A -primary-file %t/after/Outer.swift \
// RUN:   %t/Third.swift \
// RUN:   -emit-reference-dependencies-path %t/Outer-after.swiftdeps
// RUN: %compile-deps -module-name A -primary-file %t/Third.swift \
// RUN:   %t/before/Outer.swift \
// RUN:   -emit-reference-dependencies-path %t/Third.swiftdeps
// RUN: %invalidated-files \
// RUN:   --edit %t/Outer-before.swiftdeps %t/Outer-after.swiftdeps \
// RUN:   --users %t/Third.swiftdeps | %FileCheck --check-prefix=INTRA %s

// Ensure growing `private struct Secret` recompiles a client user of `Outer`.
// CROSS: {{^}}client-Use: recompile
// Ensure growing `private struct Secret` recompiles an intra user of `Outer`.
// INTRA: {{^}}Third: recompile

//--- Third.swift
func third() -> Int { MemoryLayout<Outer>.size }
//--- before/Outer.swift
private struct Secret { var a = 0 }
public struct Outer { private var s = Secret() }
//--- after/Outer.swift
private struct Secret { var a = 0; var b = 0 }
public struct Outer { private var s = Secret() }
//--- client/Use.swift
import A
func use() -> Int { MemoryLayout<Outer>.size }
