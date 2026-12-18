// Changing the underlying concrete type returned by a top-level `some P`
// function or a struct `some P` computed property must recompile intra-module
// forwarding callers (which embed the underlying type in their opaque
// descriptor under `-enable-batch-mode`). Today both bodies are skipped
// (rdar://193673603).
// XFAIL: *

// RUN: %empty-directory(%t)
// RUN: split-file %s %t

// RUN: %compile-deps -module-name A -primary-file %t/Top-before.swift \
// RUN:   %t/Proto.swift %t/Struct-before.swift %t/CallerTop.swift \
// RUN:   %t/CallerStruct.swift \
// RUN:   -emit-reference-dependencies-path %t/Top-before.swiftdeps
// RUN: %compile-deps -module-name A -primary-file %t/Top-after.swift \
// RUN:   %t/Proto.swift %t/Struct-before.swift %t/CallerTop.swift \
// RUN:   %t/CallerStruct.swift \
// RUN:   -emit-reference-dependencies-path %t/Top-after.swiftdeps
// RUN: %compile-deps -module-name A -primary-file %t/Struct-before.swift \
// RUN:   %t/Proto.swift %t/Top-before.swift %t/CallerTop.swift \
// RUN:   %t/CallerStruct.swift \
// RUN:   -emit-reference-dependencies-path %t/Struct-before.swiftdeps
// RUN: %compile-deps -module-name A -primary-file %t/Struct-after.swift \
// RUN:   %t/Proto.swift %t/Top-before.swift %t/CallerTop.swift \
// RUN:   %t/CallerStruct.swift \
// RUN:   -emit-reference-dependencies-path %t/Struct-after.swiftdeps
// RUN: %compile-deps -module-name A -primary-file %t/CallerTop.swift \
// RUN:   %t/Proto.swift %t/Top-before.swift %t/Struct-before.swift \
// RUN:   %t/CallerStruct.swift \
// RUN:   -emit-reference-dependencies-path %t/CallerTop.swiftdeps
// RUN: %compile-deps -module-name A -primary-file %t/CallerStruct.swift \
// RUN:   %t/Proto.swift %t/Top-before.swift %t/Struct-before.swift \
// RUN:   %t/CallerTop.swift \
// RUN:   -emit-reference-dependencies-path %t/CallerStruct.swiftdeps
// RUN: %invalidated-files \
// RUN:   --edit %t/Top-before.swiftdeps %t/Top-after.swiftdeps \
// RUN:   --users %t/CallerTop.swiftdeps | %FileCheck --check-prefix=TOP %s
// RUN: %invalidated-files \
// RUN:   --edit %t/Struct-before.swiftdeps %t/Struct-after.swiftdeps \
// RUN:   --users %t/CallerStruct.swiftdeps \
// RUN:   | %FileCheck --check-prefix=STRUCT %s

// Ensure top-level `some P` underlying-type change recompiles `CallerTop`.
// TOP: {{^}}CallerTop: recompile
// Ensure struct `some P` underlying-type change recompiles `CallerStruct`.
// STRUCT: {{^}}CallerStruct: recompile

//--- Proto.swift
public protocol P {}
public struct I1: P { public var a = 1 }
public struct I2: P { public var a = 1; public var b = 2 }
//--- Top-before.swift
public func make() -> some P { I1() }
//--- Top-after.swift
public func make() -> some P { I2() }
//--- Struct-before.swift
public struct Host { public var body: some P { I1() } }
//--- Struct-after.swift
public struct Host { public var body: some P { I2() } }
//--- CallerTop.swift
public func fwdTop() -> some P { make() }
//--- CallerStruct.swift
public func fwdStruct() -> some P { Host().body }
