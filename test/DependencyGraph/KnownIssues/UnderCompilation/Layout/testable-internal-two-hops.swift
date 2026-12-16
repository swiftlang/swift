// Under `-enable-testing`, `internal struct Container` stores `internal struct
// Settings`. Adding a private stored property to `Settings` changes
// `MemoryLayout<Container>.size`, so `@testable import A` clients must
// recompile. Today `client-Use` skips (rdar://178535430).
// XFAIL: *

// RUN: %empty-directory(%t)
// RUN: split-file %s %t

// RUN: %emit-module-deps -enable-testing -module-name A \
// RUN:   -o %t/before-module/A.swiftmodule %t/Settings-before.swift \
// RUN:   %t/Container.swift
// RUN: %emit-module-deps -enable-testing -module-name A \
// RUN:   -o %t/after-module/A.swiftmodule %t/Settings-after.swift \
// RUN:   %t/Container.swift
// RUN: %compile-deps -module-name B -I %t/before-module \
// RUN:   -primary-file %t/client-Use.swift \
// RUN:   -emit-reference-dependencies-path %t/client-Use.swiftdeps
// RUN: %invalidated-files \
// RUN:   --edit %t/before-module/A.swiftmodule %t/after-module/A.swiftmodule \
// RUN:   --users %t/client-Use.swiftdeps \
// RUN:   | %FileCheck --check-prefix=CROSS %s

// Ensure growing internal `Settings` recompiles `@testable` `Container` users.
// CROSS: {{^}}client-Use: recompile

//--- Settings-before.swift
struct Settings { var a: Int = 1 }
//--- Settings-after.swift
struct Settings { var a: Int = 1; private var b: Int = 2 }
//--- Container.swift
struct Container { var s = Settings() }
//--- client-Use.swift
@testable import A
func use() -> Int { MemoryLayout<Container>.size }
