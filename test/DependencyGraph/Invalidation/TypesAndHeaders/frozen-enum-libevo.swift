// Removing `@frozen` from a `public enum` under `-enable-library-evolution`
// changes switch exhaustivity and resilient ABI. Today `@frozen` sits in the
// header and relies on `Node 0`; guards removing `Node 0` arcs to enums.

// RUN: %empty-directory(%t)
// RUN: split-file %s %t

// RUN: %emit-module-deps -enable-library-evolution -module-name A \
// RUN:   -o %t/before-module/A.swiftmodule %t/E-before.swift
// RUN: %emit-module-deps -enable-library-evolution -module-name A \
// RUN:   -o %t/after-module/A.swiftmodule %t/E-after.swift
// RUN: %compile-deps -enable-library-evolution -module-name B \
// RUN:   -I %t/before-module -primary-file %t/client-Use.swift \
// RUN:   -emit-reference-dependencies-path %t/client-Use.swiftdeps
// RUN: %invalidated-files \
// RUN:   --edit %t/before-module/A.swiftmodule %t/after-module/A.swiftmodule \
// RUN:   --users %t/client-Use.swiftdeps \
// RUN:   | %FileCheck --check-prefix=CROSS %s

// Ensure removing `@frozen` on `Mode` recompiles cross-module switch callers.
// CROSS: {{^}}client-Use: recompile

//--- E-before.swift
@frozen public enum Mode { case a, b }
//--- E-after.swift
public enum Mode { case a, b }
//--- client-Use.swift
import A
public func use(_ m: Mode) -> Int { switch m { case .a: 1; case .b: 2 } }
