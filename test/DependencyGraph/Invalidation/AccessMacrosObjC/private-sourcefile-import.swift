// With `-enable-private-imports`, editing a `private` function's signature
// must recompile a downstream `@_private(sourceFile:)` client. Today only
// `Node 0` invalidates it; this guards against excluding `private` decls when
// `-enable-private-imports` is set.

// RUN: %empty-directory(%t)
// RUN: split-file %s %t

// RUN: %emit-module-deps -module-name A -enable-private-imports \
// RUN:   -o %t/before/A.swiftmodule %t/before/Secret.swift
// RUN: %emit-module-deps -module-name A -enable-private-imports \
// RUN:   -o %t/after/A.swiftmodule %t/after/Secret.swift
// RUN: %compile-deps -module-name B -I %t/before \
// RUN:   -primary-file %t/client/Use.swift \
// RUN:   -emit-reference-dependencies-path %t/client-Use.swiftdeps
// RUN: %invalidated-files \
// RUN:   --edit %t/before/A.swiftmodule %t/after/A.swiftmodule \
// RUN:   --users %t/client-Use.swiftdeps | %FileCheck --check-prefix=CROSS %s

// Ensure editing `private func hidden()` recompiles a `@_private` client.
// CROSS: {{^}}client-Use: recompile

//--- before/Secret.swift
private func hidden() -> Int { 1 }
//--- after/Secret.swift
private func hidden() -> Int8 { 1 }
//--- client/Use.swift
@_private(sourceFile: "Secret.swift") import A
func use() -> Int { MemoryLayout.size(ofValue: hidden()) }
