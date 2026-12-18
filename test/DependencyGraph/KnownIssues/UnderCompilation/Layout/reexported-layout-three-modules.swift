// In a 3-module `@_exported import` chain (Lib <- Mid <- App), `Mid` defines
// `StoresSettings` containing `Lib.Settings`. Adding a private stored property
// to `Settings` grows `StoresSettings`, so `AppContainer` must recompile. Even
// after re-emitting `Mid`, `Mid`'s tokens are unchanged and `AppContainer`
// skips today.
// Contrast with Invalidation/Layout/reexported-direct-user.swift.
// rdar://178535430.
// XFAIL: *

// RUN: %empty-directory(%t)
// RUN: split-file %s %t
// RUN: %empty-directory(%t/mid-before)
// RUN: %empty-directory(%t/mid-after)

// RUN: %emit-module-deps -module-name Lib -o %t/before/Lib.swiftmodule \
// RUN:   %t/before/Lib.swift
// RUN: %emit-module-deps -module-name Lib -o %t/after/Lib.swiftmodule \
// RUN:   %t/after/Lib.swift
// RUN: %emit-module-deps -module-name Mid -I %t/before \
// RUN:   -o %t/mid-before/Mid.swiftmodule %t/Mid.swift
// RUN: %emit-module-deps -module-name Mid -I %t/after \
// RUN:   -o %t/mid-after/Mid.swiftmodule %t/Mid.swift
// RUN: %compile-deps -module-name App -I %t/before -I %t/mid-before \
// RUN:   -primary-file %t/app/AppContainer.swift \
// RUN:   -emit-reference-dependencies-path %t/AppContainer.swiftdeps
// RUN: %invalidated-files \
// RUN:   --edit %t/before/Lib.swiftmodule %t/after/Lib.swiftmodule \
// RUN:   --edit %t/mid-before/Mid.swiftmodule %t/mid-after/Mid.swiftmodule \
// RUN:   --users %t/AppContainer.swiftdeps | %FileCheck --check-prefix=CROSS %s

// Ensure growing `Lib.Settings` recompiles `App` using `Mid.StoresSettings`.
// CROSS: {{^}}AppContainer: recompile

//--- before/Lib.swift
public struct Settings { public var a = 0 }
//--- after/Lib.swift
public struct Settings { public var a = 0; private var b = 0 }
//--- Mid.swift
@_exported import Lib
public struct StoresSettings { public var settings: Settings }
//--- app/AppContainer.swift
import Mid
func use() -> Int { MemoryLayout<StoresSettings>.size }
