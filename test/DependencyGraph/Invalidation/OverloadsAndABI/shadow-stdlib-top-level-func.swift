// Adding `public func min` in a new file shadows `Swift.min`. Passes without
// `Node 0` because `UnqualifiedLookupRequest` records `topLevel(min)` and the
// new file introduces `topLevel(min)` as a new provides node.

// RUN: %empty-directory(%t)
// RUN: split-file %s %t

// RUN: %emit-module-deps -module-name A -o %t/before-module/A.swiftmodule \
// RUN:   %t/Base.swift %t/Caller.swift
// RUN: %emit-module-deps -module-name A -o %t/after-module/A.swiftmodule \
// RUN:   %t/Base.swift %t/Shadow.swift %t/Caller.swift
// RUN: %compile-deps -module-name B -I %t/before-module \
// RUN:   -primary-file %t/client-Use.swift \
// RUN:   -emit-reference-dependencies-path %t/client-Use.swiftdeps
// RUN: %invalidated-files \
// RUN:   --edit %t/before-module/A.swiftmodule %t/after-module/A.swiftmodule \
// RUN:   --users %t/client-Use.swiftdeps \
// RUN:   | %FileCheck --check-prefix=CROSS %s

// RUN: %compile-deps -module-name A -primary-file %t/Caller.swift \
// RUN:   %t/Base.swift -emit-reference-dependencies-path %t/Caller.swiftdeps
// RUN: %compile-deps -module-name A -primary-file %t/Shadow.swift \
// RUN:   %t/Base.swift %t/Caller.swift \
// RUN:   -emit-reference-dependencies-path %t/Shadow.swiftdeps
// RUN: %invalidated-files --edit - %t/Shadow.swiftdeps \
// RUN:   --users %t/Caller.swiftdeps | %FileCheck --check-prefix=INTRA %s

// Ensure shadowing `Swift.min` in module `A` recompiles cross-module callers.
// CROSS: {{^}}client-Use: recompile
// Ensure shadowing `Swift.min` in a new file recompiles intra-module callers.
// INTRA: {{^}}Caller: recompile

//--- Base.swift
public func anchor() -> Int { 1 }
//--- Shadow.swift
public func min(_ a: Int, _ b: Int) -> Int { a + b }
//--- Caller.swift
public func call() -> Int { min(1, 2) }
//--- client-Use.swift
import A
public func use() -> Int { min(1, 2) }
