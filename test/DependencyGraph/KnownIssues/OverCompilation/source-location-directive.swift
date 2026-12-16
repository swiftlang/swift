// Shifting a `#sourceLocation(file:line:)` line number at file scope does not
// change any declaration's interface, so unrelated clients should skip. Today
// `CurrentTokenHash` hashes `#sourceLocation` tokens and cascades via `Node 0`
// (rdar://188355949).
// XFAIL: *

// RUN: %empty-directory(%t)
// RUN: split-file %s %t

// RUN: %emit-module-deps -module-name A -o %t/before-module/A.swiftmodule \
// RUN:   %t/S-before.swift
// RUN: %emit-module-deps -module-name A -o %t/after-module/A.swiftmodule \
// RUN:   %t/S-after.swift
// RUN: %compile-deps -module-name B -I %t/before-module \
// RUN:   -primary-file %t/client-Use.swift \
// RUN:   -emit-reference-dependencies-path %t/client-Use.swiftdeps
// RUN: %invalidated-files \
// RUN:   --edit %t/before-module/A.swiftmodule %t/after-module/A.swiftmodule \
// RUN:   --users %t/client-Use.swiftdeps \
// RUN:   | %FileCheck --check-prefix=CROSS %s

// Ensure shifting `#sourceLocation` line numbers skips cross-module clients.
// CROSS: {{^}}client-Use: skip

//--- S-before.swift
#sourceLocation(file: "gen.swift", line: 10)
public struct S { public var a: Int = 1 }
#sourceLocation()
//--- S-after.swift
#sourceLocation(file: "gen.swift", line: 99)
public struct S { public var a: Int = 1 }
#sourceLocation()
//--- client-Use.swift
import A
public func use(_ s: S) -> Int { s.a }
