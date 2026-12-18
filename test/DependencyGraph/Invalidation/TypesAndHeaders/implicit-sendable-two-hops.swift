// Under `-swift-version 6`, adding a non-`Sendable` private field to internal
// `Settings` causes `Container` to lose implicit `Sendable`. Passes without
// `Node 0` because `Sendable` checking walks `Settings` and records
// `nominal(Settings)` directly in `Caller`.
// REQUIRES: concurrency

// RUN: %empty-directory(%t)
// RUN: split-file %s %t

// RUN: %compile-deps -swift-version 6 -module-name A \
// RUN:   -primary-file %t/Settings-before.swift %t/Container.swift \
// RUN:   %t/Caller.swift \
// RUN:   -emit-reference-dependencies-path %t/Settings-before.swiftdeps
// RUN: %compile-deps -swift-version 6 -module-name A \
// RUN:   -primary-file %t/Settings-after.swift %t/Container.swift \
// RUN:   %t/Caller.swift \
// RUN:   -emit-reference-dependencies-path %t/Settings-after.swiftdeps
// RUN: %compile-deps -swift-version 6 -module-name A \
// RUN:   -primary-file %t/Caller.swift %t/Settings-before.swift \
// RUN:   %t/Container.swift \
// RUN:   -emit-reference-dependencies-path %t/Caller.swiftdeps
// RUN: %invalidated-files \
// RUN:   --edit %t/Settings-before.swiftdeps %t/Settings-after.swiftdeps \
// RUN:   --users %t/Caller.swiftdeps | %FileCheck --check-prefix=INTRA %s

// Ensure losing implicit `Sendable` two hops away recompiles `Caller`.
// INTRA: {{^}}Caller: recompile

//--- Settings-before.swift
final class Box {}
struct Settings { var a: Int = 1 }
//--- Settings-after.swift
final class Box {}
struct Settings { var a: Int = 1; private var box = Box() }
//--- Container.swift
struct Container { var s = Settings() }
//--- Caller.swift
func takeSendable<T: Sendable>(_ x: T) {}
func call(_ c: Container) { takeSendable(c) }
