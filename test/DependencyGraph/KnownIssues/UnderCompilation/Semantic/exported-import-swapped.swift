// Swapping `@_exported import L1` to `@_exported import L2` in module `A`
// changes `1.swapTag` from `Int` to `String`, so cross-module callers importing
// `A` must recompile. Today `client-Use` skips (rdar://116185811).
// XFAIL: *

// RUN: %empty-directory(%t)
// RUN: split-file %s %t

// RUN: %emit-module-deps -module-name L1 -o %t/libs/L1.swiftmodule %t/L1.swift
// RUN: %emit-module-deps -module-name L2 -o %t/libs/L2.swiftmodule %t/L2.swift
// RUN: %emit-module-deps -module-name A -I %t/libs \
// RUN:   -o %t/before-module/A.swiftmodule %t/Reexp-before.swift
// RUN: %emit-module-deps -module-name A -I %t/libs \
// RUN:   -o %t/after-module/A.swiftmodule %t/Reexp-after.swift
// RUN: %compile-deps -module-name B -I %t/libs -I %t/before-module \
// RUN:   -primary-file %t/client-Use.swift \
// RUN:   -emit-reference-dependencies-path %t/client-Use.swiftdeps
// RUN: %invalidated-files \
// RUN:   --edit %t/before-module/A.swiftmodule %t/after-module/A.swiftmodule \
// RUN:   --users %t/client-Use.swiftdeps \
// RUN:   | %FileCheck --check-prefix=CROSS %s

// Ensure swapping `@_exported import` recompiles cross-module callers.
// CROSS: {{^}}client-Use: recompile

//--- L1.swift
extension Int { public var swapTag: Int { 1 } }
//--- L2.swift
extension Int { public var swapTag: String { "two" } }
//--- Reexp-before.swift
@_exported import L1
//--- Reexp-after.swift
@_exported import L2
//--- client-Use.swift
import A
public func use() -> Int { 1.swapTag }
