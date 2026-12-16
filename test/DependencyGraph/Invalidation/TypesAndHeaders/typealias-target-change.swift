// Changing `Name` changes `UsesAlias`'s size. Across modules `client-Use` sees
// only `UsesAlias`, so today only `Node 0` invalidates it; guards removing
// module `Node 0` arcs to structs.

// RUN: %empty-directory(%t)
// RUN: split-file %s %t

// Cross-module:
// RUN: %emit-module-deps -module-name A -o %t/before/A.swiftmodule \
// RUN:   %t/Types.swift %t/before/Aliases.swift
// RUN: %emit-module-deps -module-name A -o %t/after/A.swiftmodule \
// RUN:   %t/Types.swift %t/after/Aliases.swift
// RUN: %compile-deps -module-name B -I %t/before \
// RUN:   -primary-file %t/client/Use.swift \
// RUN:   -emit-reference-dependencies-path %t/client-Use.swiftdeps
// RUN: %invalidated-files \
// RUN:   --edit %t/before/A.swiftmodule %t/after/A.swiftmodule \
// RUN:   --users %t/client-Use.swiftdeps | %FileCheck --check-prefix=CROSS %s

// Intra-module:
// RUN: %compile-deps -module-name A -primary-file %t/before/Aliases.swift \
// RUN:   %t/Types.swift \
// RUN:   -emit-reference-dependencies-path %t/Aliases-before.swiftdeps
// RUN: %compile-deps -module-name A -primary-file %t/after/Aliases.swift \
// RUN:   %t/Types.swift \
// RUN:   -emit-reference-dependencies-path %t/Aliases-after.swiftdeps
// RUN: %compile-deps -module-name A -primary-file %t/Types.swift \
// RUN:   %t/before/Aliases.swift \
// RUN:   -emit-reference-dependencies-path %t/Types.swiftdeps
// RUN: %invalidated-files \
// RUN:   --edit %t/Aliases-before.swiftdeps %t/Aliases-after.swiftdeps \
// RUN:   --users %t/Types.swiftdeps | %FileCheck --check-prefix=INTRA %s

// Ensure changing `Name` recompiles a cross-module user of `UsesAlias`.
// CROSS: {{^}}client-Use: recompile
// Ensure changing `Name` recompiles `Types.swift` defining `UsesAlias`.
// INTRA: {{^}}Types: recompile

//--- Types.swift
public struct UsesAlias { public var name: Name = 0 }
//--- before/Aliases.swift
public typealias Name = Int
//--- after/Aliases.swift
public typealias Name = Int8
//--- client/Use.swift
import A
func f() -> Int { MemoryLayout<UsesAlias>.size }
