// Editing a `@backDeployed` function's body changes the fallback body emitted
// into callers targeting older OS versions, so callers must recompile. Today
// `parseAbstractFunctionBody` skips the body (rdar://195094736).
// REQUIRES: OS=macosx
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

// Ensure editing a `@backDeployed` body recompiles cross-module callers.
// CROSS: {{^}}client-Use: recompile

//--- F-before.swift
@backDeployed(before: macOS 99.0)
public func bd() -> Int { 1 }
//--- F-after.swift
@backDeployed(before: macOS 99.0)
public func bd() -> Int { 2 }
//--- client-Use.swift
import A
public func use() -> Int { bd() }
