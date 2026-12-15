// Changing a protocol's `associatedtype` default (`Int` to `Int8`) changes the
// resolved associated type of conforming structs, so users of `Impl.Elem` must
// recompile. `nominal(P)`'s body fingerprint changes, so this passes without
// needing `Node 0`.

// RUN: %empty-directory(%t)
// RUN: split-file %s %t

// Cross-module:
// RUN: %emit-module-deps -module-name A -o %t/before/A.swiftmodule \
// RUN:   %t/Conformer.swift %t/before/Proto.swift
// RUN: %emit-module-deps -module-name A -o %t/after/A.swiftmodule \
// RUN:   %t/Conformer.swift %t/after/Proto.swift
// RUN: %compile-deps -module-name B -I %t/before \
// RUN:   -primary-file %t/client/Use.swift \
// RUN:   -emit-reference-dependencies-path %t/client-Use.swiftdeps
// RUN: %invalidated-files \
// RUN:   --edit %t/before/A.swiftmodule %t/after/A.swiftmodule \
// RUN:   --users %t/client-Use.swiftdeps | %FileCheck --check-prefix=CROSS %s

// Intra-module:
// RUN: %compile-deps -module-name A -primary-file %t/before/Proto.swift \
// RUN:   %t/Conformer.swift %t/Third.swift \
// RUN:   -emit-reference-dependencies-path %t/Proto-before.swiftdeps
// RUN: %compile-deps -module-name A -primary-file %t/after/Proto.swift \
// RUN:   %t/Conformer.swift %t/Third.swift \
// RUN:   -emit-reference-dependencies-path %t/Proto-after.swiftdeps
// RUN: %compile-deps -module-name A -primary-file %t/Third.swift \
// RUN:   %t/Conformer.swift %t/before/Proto.swift \
// RUN:   -emit-reference-dependencies-path %t/Third.swiftdeps
// RUN: %invalidated-files \
// RUN:   --edit %t/Proto-before.swiftdeps %t/Proto-after.swiftdeps \
// RUN:   --users %t/Third.swiftdeps | %FileCheck --check-prefix=INTRA %s

// Ensure changing `P.Elem`'s default recompiles a cross-module `Impl` user.
// CROSS: {{^}}client-Use: recompile
// Ensure changing `P.Elem`'s default recompiles an intra-module `Impl` user.
// INTRA: {{^}}Third: recompile

//--- Conformer.swift
public struct Impl: P {}
//--- Third.swift
func third() -> Int { MemoryLayout<Impl.Elem>.size }
//--- before/Proto.swift
public protocol P { associatedtype Elem = Int }
//--- after/Proto.swift
public protocol P { associatedtype Elem = Int8 }
//--- client/Use.swift
import A
func use() -> Int { MemoryLayout<Impl.Elem>.size }
