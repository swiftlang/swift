// Editing a `@_transparent` function's body changes the body mandatory-inlined
// into cross-module callers even at `-Onone`, so `client-Use` must recompile.
// Today `parseAbstractFunctionBody` skips the body and `client-Use` skips
// (rdar://195094736).
// XFAIL: *

// RUN: %empty-directory(%t)
// RUN: split-file %s %t

// RUN: %emit-module-deps -module-name A -o %t/before-module/A.swiftmodule \
// RUN:   %t/F-before.swift
// RUN: %emit-module-deps -module-name A -o %t/after-module/A.swiftmodule \
// RUN:   %t/F-after.swift
// RUN: %compile-deps -module-name B -I %t/before-module \
// RUN:   -primary-file %t/client-Use.swift \
// RUN:   -emit-reference-dependencies-path %t/client-Use.swiftdeps
// RUN: %invalidated-files \
// RUN:   --edit %t/before-module/A.swiftmodule %t/after-module/A.swiftmodule \
// RUN:   --users %t/client-Use.swiftdeps \
// RUN:   | %FileCheck --check-prefix=CROSS %s

// Ensure editing a `@_transparent` body recompiles cross-module callers.
// CROSS: {{^}}client-Use: recompile

//--- F-before.swift
@_transparent public func tf() -> Int { 1 }
//--- F-after.swift
@_transparent public func tf() -> Int { 2 }
//--- client-Use.swift
import A
public func use() -> Int { tf() }
