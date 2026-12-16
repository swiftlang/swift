// Adding a more specific `@usableFromInline` overload changes what
// `@inlinable run()` calls without changing `run()`'s tokens. Today only
// `Node 0` invalidates `client-Use`; guards removing `Node 0` arcs to funcs.

// RUN: %empty-directory(%t)
// RUN: split-file %s %t

// RUN: %emit-module-deps -module-name A -o %t/before/A.swiftmodule \
// RUN:   %t/Inl.swift %t/before/Helper.swift
// RUN: %emit-module-deps -module-name A -o %t/after/A.swiftmodule \
// RUN:   %t/Inl.swift %t/after/Helper.swift
// RUN: %compile-deps -module-name B -I %t/before \
// RUN:   -primary-file %t/client/Use.swift \
// RUN:   -emit-reference-dependencies-path %t/client-Use.swiftdeps
// RUN: %invalidated-files \
// RUN:   --edit %t/before/A.swiftmodule %t/after/A.swiftmodule \
// RUN:   --users %t/client-Use.swiftdeps | %FileCheck --check-prefix=CROSS %s

// Ensure adding a `helper` overload recompiles clients calling `run()`.
// CROSS: {{^}}client-Use: recompile

//--- Inl.swift
@inlinable public func run() -> Int { helper(1) }
//--- before/Helper.swift
@usableFromInline func helper(_ x: Any) -> Int { 1 }
//--- after/Helper.swift
@usableFromInline func helper(_ x: Any) -> Int { 1 }
@usableFromInline func helper(_ x: Int) -> Int { 2 }
//--- client/Use.swift
import A
func use() -> Int { run() }
