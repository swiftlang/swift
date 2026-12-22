// In a 3-module `@_exported import` chain (Lib <- Mid <- App), adding a
// private stored property to `Lib.Settings` invalidates `AppDirect` directly
// via `Settings`'s body fingerprint, without rebuilding `Mid` or needing
// `Node 0`.
// Contrast with
// KnownIssues/UnderCompilation/Layout/reexported-layout-three-modules.swift.
// rdar://178535430.

// RUN: %empty-directory(%t)
// RUN: split-file %s %t
// RUN: %empty-directory(%t/mid)

// RUN: %emit-module-deps -module-name Lib -o %t/before/Lib.swiftmodule \
// RUN:   %t/before/Lib.swift
// RUN: %emit-module-deps -module-name Lib -o %t/after/Lib.swiftmodule \
// RUN:   %t/after/Lib.swift
// RUN: %emit-module-deps -module-name Mid -I %t/before \
// RUN:   -o %t/mid/Mid.swiftmodule %t/Mid.swift
// RUN: %compile-deps -module-name App -I %t/before -I %t/mid \
// RUN:   -primary-file %t/app/AppDirect.swift \
// RUN:   -emit-reference-dependencies-path %t/AppDirect.swiftdeps
// RUN: %invalidated-files \
// RUN:   --edit %t/before/Lib.swiftmodule %t/after/Lib.swiftmodule \
// RUN:   --users %t/AppDirect.swiftdeps | %FileCheck --check-prefix=CROSS %s

// Ensure growing `Lib.Settings` recompiles an `App` direct user via `Mid`.
// CROSS: {{^}}AppDirect: recompile

//--- before/Lib.swift
public struct Settings { public var a = 0 }
//--- after/Lib.swift
public struct Settings { public var a = 0; private var b = 0 }
//--- Mid.swift
@_exported import Lib
//--- app/AppDirect.swift
import Mid
func use() -> Int { MemoryLayout<Settings>.size }
