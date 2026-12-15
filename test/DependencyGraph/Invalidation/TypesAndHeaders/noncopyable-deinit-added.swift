// Adding `deinit {}` to a `~Copyable` struct changes its value-witness ABI.
// Passes without `Node 0` because `deinit` lives inside `nominal(NC)`'s body
// fingerprint.

// RUN: %empty-directory(%t)
// RUN: split-file %s %t

// RUN: %emit-module-deps -module-name A -o %t/before-module/A.swiftmodule \
// RUN:   %t/NC-before.swift %t/Caller.swift
// RUN: %emit-module-deps -module-name A -o %t/after-module/A.swiftmodule \
// RUN:   %t/NC-after.swift %t/Caller.swift
// RUN: %compile-deps -module-name B -I %t/before-module \
// RUN:   -primary-file %t/client-Use.swift \
// RUN:   -emit-reference-dependencies-path %t/client-Use.swiftdeps
// RUN: %invalidated-files \
// RUN:   --edit %t/before-module/A.swiftmodule %t/after-module/A.swiftmodule \
// RUN:   --users %t/client-Use.swiftdeps \
// RUN:   | %FileCheck --check-prefix=CROSS %s

// RUN: %compile-deps -module-name A -primary-file %t/NC-before.swift \
// RUN:   %t/Caller.swift \
// RUN:   -emit-reference-dependencies-path %t/NC-before.swiftdeps
// RUN: %compile-deps -module-name A -primary-file %t/NC-after.swift \
// RUN:   %t/Caller.swift \
// RUN:   -emit-reference-dependencies-path %t/NC-after.swiftdeps
// RUN: %compile-deps -module-name A -primary-file %t/Caller.swift \
// RUN:   %t/NC-before.swift \
// RUN:   -emit-reference-dependencies-path %t/Caller.swiftdeps
// RUN: %invalidated-files \
// RUN:   --edit %t/NC-before.swiftdeps %t/NC-after.swiftdeps \
// RUN:   --users %t/Caller.swiftdeps | %FileCheck --check-prefix=INTRA %s

// Ensure adding `deinit` to `~Copyable` `NC` recompiles cross-module callers.
// CROSS: {{^}}client-Use: recompile
// Ensure adding `deinit` to `~Copyable` `NC` recompiles intra-module callers.
// INTRA: {{^}}Caller: recompile

//--- NC-before.swift
public struct NC: ~Copyable {
  public var x: Int
  public init(_ x: Int) { self.x = x }
}
//--- NC-after.swift
public struct NC: ~Copyable {
  public var x: Int
  public init(_ x: Int) { self.x = x }
  deinit {}
}
//--- Caller.swift
public func call() { let _ = NC(1) }
//--- client-Use.swift
import A
public func use() { let _ = NC(1) }
