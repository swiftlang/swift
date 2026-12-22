// Removing `@_exported` from `import Base` in module `Mid` makes `BaseT` no
// longer visible to `App` (which only imports `Mid`), so `App` must recompile.
// Today `App` depends only on `topLevel(BaseT)` and skips even with `Node 0`.
// XFAIL: *

// RUN: %empty-directory(%t)
// RUN: split-file %s %t

// RUN: %emit-module-deps -module-name Base -o %t/base/Base.swiftmodule \
// RUN:   %t/Base.swift
// RUN: %emit-module-deps -module-name Mid -I %t/base \
// RUN:   -o %t/before-module/Mid.swiftmodule %t/Mid-before.swift
// RUN: %emit-module-deps -module-name Mid -I %t/base \
// RUN:   -o %t/after-module/Mid.swiftmodule %t/Mid-after.swift
// RUN: %compile-deps -module-name App -I %t/base -I %t/before-module \
// RUN:   -primary-file %t/client-Use.swift \
// RUN:   -emit-reference-dependencies-path %t/client-Use.swiftdeps
// RUN: %invalidated-files \
// RUN:   --edit %t/before-module/Mid.swiftmodule \
// RUN:     %t/after-module/Mid.swiftmodule \
// RUN:   --users %t/client-Use.swiftdeps \
// RUN:   | %FileCheck --check-prefix=CROSS %s

// Ensure removing `@_exported import Base` recompiles `App` using `BaseT`.
// CROSS: {{^}}client-Use: recompile

//--- Base.swift
public struct BaseT { public var v: Int = 1; public init() {} }
//--- Mid-before.swift
@_exported import Base
public struct MidT { public var x: Int = 1 }
//--- Mid-after.swift
import Base
public struct MidT { public var x: Int = 1 }
//--- client-Use.swift
import Mid
public func use() -> BaseT { BaseT() }
