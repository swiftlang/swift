// Changing `Name` changes `f() -> Name`'s resolved signature. A cross-module
// client depends only on `topLevel(f)`, so today only `Node 0` invalidates it;
// guards removing module `Node 0` arcs to functions.

// RUN: %empty-directory(%t)
// RUN: split-file %s %t

// Cross-module:
// RUN: %emit-module-deps -module-name A -o %t/before/A.swiftmodule \
// RUN:   %t/F.swift %t/before/Aliases.swift
// RUN: %emit-module-deps -module-name A -o %t/after/A.swiftmodule \
// RUN:   %t/F.swift %t/after/Aliases.swift
// RUN: %compile-deps -module-name B -I %t/before \
// RUN:   -primary-file %t/client/Use.swift \
// RUN:   -emit-reference-dependencies-path %t/client-Use.swiftdeps
// RUN: %invalidated-files \
// RUN:   --edit %t/before/A.swiftmodule %t/after/A.swiftmodule \
// RUN:   --users %t/client-Use.swiftdeps | %FileCheck --check-prefix=CROSS %s

// Intra-module:
// RUN: %compile-deps -module-name A -primary-file %t/before/Aliases.swift \
// RUN:   %t/F.swift %t/Third.swift \
// RUN:   -emit-reference-dependencies-path %t/Aliases-before.swiftdeps
// RUN: %compile-deps -module-name A -primary-file %t/after/Aliases.swift \
// RUN:   %t/F.swift %t/Third.swift \
// RUN:   -emit-reference-dependencies-path %t/Aliases-after.swiftdeps
// RUN: %compile-deps -module-name A -primary-file %t/Third.swift \
// RUN:   %t/F.swift %t/before/Aliases.swift \
// RUN:   -emit-reference-dependencies-path %t/Third.swiftdeps
// RUN: %invalidated-files \
// RUN:   --edit %t/Aliases-before.swiftdeps %t/Aliases-after.swiftdeps \
// RUN:   --users %t/Third.swiftdeps | %FileCheck --check-prefix=INTRA %s

// Ensure changing `Name` recompiles a cross-module caller of `f() -> Name`.
// CROSS: {{^}}client-Use: recompile
// Ensure changing `Name` recompiles an intra-module caller of `f() -> Name`.
// INTRA: {{^}}Third: recompile

//--- F.swift
public func f() -> Name { 0 }
//--- Third.swift
func third() { _ = f() }
//--- before/Aliases.swift
public typealias Name = Int
//--- after/Aliases.swift
public typealias Name = Int8
//--- client/Use.swift
import A
func g() { _ = f() }
