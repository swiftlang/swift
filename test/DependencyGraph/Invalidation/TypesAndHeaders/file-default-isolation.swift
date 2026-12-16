// Adding `default @MainActor` at file scope changes the actor isolation of
// every declaration in the file without modifying any declaration's own header
// or body. Today this relies purely on `Node 0`; guards removing `Node 0` arcs
// without folding `FileDefaultDecl` into declaration fingerprints.
// REQUIRES: concurrency

// RUN: %empty-directory(%t)
// RUN: split-file %s %t

// RUN: %emit-module-deps -swift-version 6 \
// RUN:   -module-name A -o %t/before-module/A.swiftmodule %t/S-before.swift
// RUN: %emit-module-deps -swift-version 6 \
// RUN:   -module-name A -o %t/after-module/A.swiftmodule %t/S-after.swift
// RUN: %compile-deps -swift-version 6 \
// RUN:   -module-name B -I %t/before-module -primary-file %t/client-Use.swift \
// RUN:   -emit-reference-dependencies-path %t/client-Use.swiftdeps
// RUN: %invalidated-files \
// RUN:   --edit %t/before-module/A.swiftmodule %t/after-module/A.swiftmodule \
// RUN:   --users %t/client-Use.swiftdeps \
// RUN:   | %FileCheck --check-prefix=CROSS %s

// Ensure adding `default @MainActor` recompiles cross-module callers of `S`.
// CROSS: {{^}}client-Use: recompile

//--- S-before.swift
public struct S { public func m() -> Int { 1 } }
//--- S-after.swift
default @MainActor
public struct S { public func m() -> Int { 1 } }
//--- client-Use.swift
import A
public func use(_ s: S) -> Int { s.m() }
