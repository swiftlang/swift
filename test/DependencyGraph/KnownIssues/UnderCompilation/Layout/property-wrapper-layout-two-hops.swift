// `Host` wraps a property with `@MyBox` (synthesizing `_x: MyBox<Int>`).
// Adding a private stored property to `MyBox` grows `Host`, so two-hop users
// must recompile. Today both skip (rdar://178535430).
// XFAIL: *

// RUN: %empty-directory(%t)
// RUN: split-file %s %t

// Cross-module:
// RUN: %emit-module-deps -module-name A -o %t/before/A.swiftmodule \
// RUN:   %t/Host.swift %t/before/Box.swift
// RUN: %emit-module-deps -module-name A -o %t/after/A.swiftmodule \
// RUN:   %t/Host.swift %t/after/Box.swift
// RUN: %compile-deps -module-name B -I %t/before \
// RUN:   -primary-file %t/client/Use.swift \
// RUN:   -emit-reference-dependencies-path %t/client-Use.swiftdeps
// RUN: %invalidated-files \
// RUN:   --edit %t/before/A.swiftmodule %t/after/A.swiftmodule \
// RUN:   --users %t/client-Use.swiftdeps | %FileCheck --check-prefix=CROSS %s

// Intra-module (two waves: `Host` recompiles in wave 1):
// RUN: %compile-deps -module-name A -primary-file %t/before/Box.swift \
// RUN:   %t/Host.swift %t/Third.swift \
// RUN:   -emit-reference-dependencies-path %t/Box-before.swiftdeps
// RUN: %compile-deps -module-name A -primary-file %t/after/Box.swift \
// RUN:   %t/Host.swift %t/Third.swift \
// RUN:   -emit-reference-dependencies-path %t/Box-after.swiftdeps
// RUN: %compile-deps -module-name A -primary-file %t/Third.swift \
// RUN:   %t/Host.swift %t/before/Box.swift \
// RUN:   -emit-reference-dependencies-path %t/Third.swiftdeps
// RUN: %compile-deps -module-name A -primary-file %t/Host.swift \
// RUN:   %t/Third.swift %t/before/Box.swift \
// RUN:   -emit-reference-dependencies-path %t/Host.swiftdeps
// RUN: %compile-deps -module-name A -primary-file %t/Host.swift \
// RUN:   %t/Third.swift %t/after/Box.swift \
// RUN:   -emit-reference-dependencies-path %t/Host-after.swiftdeps
// RUN: %invalidated-files \
// RUN:   --edit %t/Box-before.swiftdeps %t/Box-after.swiftdeps \
// RUN:   --candidate %t/Host.swiftdeps %t/Host-after.swiftdeps \
// RUN:   --users %t/Third.swiftdeps | %FileCheck --check-prefix=INTRA %s

// Ensure growing `@propertyWrapper MyBox` recompiles a client `Host` user.
// CROSS: {{^}}client-Use: recompile
// Ensure growing `@propertyWrapper MyBox` recompiles an intra `Host` user.
// INTRA: {{^}}Third: recompile

//--- Host.swift
public struct Host { @MyBox public var x = 0 }
//--- Third.swift
func third() -> Int { MemoryLayout<Host>.size }
//--- before/Box.swift
@propertyWrapper
public struct MyBox<Value> {
  public var wrappedValue: Value
  public init(wrappedValue: Value) { self.wrappedValue = wrappedValue }
}
//--- after/Box.swift
@propertyWrapper
public struct MyBox<Value> {
  public var wrappedValue: Value
  private var pad = 0
  public init(wrappedValue: Value) { self.wrappedValue = wrappedValue }
}
//--- client/Use.swift
import A
func use() -> Int { MemoryLayout<Host>.size }
