// Changing an enum's raw type (`enum E: Int` to `enum E: Int8`) edits only
// the type header outside `{ ... }`. Today this relies on `Node 0`; guards
// removing `Node 0` arcs to enums without header fingerprints.

// RUN: %empty-directory(%t)
// RUN: split-file %s %t

// RUN: %emit-module-deps -module-name A -o %t/before-module/A.swiftmodule \
// RUN:   %t/E-before.swift
// RUN: %emit-module-deps -module-name A -o %t/after-module/A.swiftmodule \
// RUN:   %t/E-after.swift
// RUN: %compile-deps -module-name B -I %t/before-module \
// RUN:   -primary-file %t/client-Use.swift \
// RUN:   -emit-reference-dependencies-path %t/client-Use.swiftdeps
// RUN: %invalidated-files \
// RUN:   --edit %t/before-module/A.swiftmodule %t/after-module/A.swiftmodule \
// RUN:   --users %t/client-Use.swiftdeps \
// RUN:   | %FileCheck --check-prefix=CROSS %s

// Ensure changing `enum E`'s raw type recompiles cross-module callers.
// CROSS: {{^}}client-Use: recompile

//--- E-before.swift
public enum E: Int { case a = 1, b = 2 }
//--- E-after.swift
public enum E: Int8 { case a = 1, b = 2 }
//--- client-Use.swift
import A
public func use(_ e: E) -> Int { e.rawValue }
