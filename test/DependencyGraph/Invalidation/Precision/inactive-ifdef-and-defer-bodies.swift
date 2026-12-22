// Baseline precision guard: editing an inactive `#if false` block (at file
// scope or inside a struct body), flipping `#if` inside a non-inlinable
// function, editing a `defer` body or non-inlinable getter, or editing a
// `private extension Int` body must not invalidate callers.

// RUN: %empty-directory(%t)
// RUN: split-file %s %t

// RUN: %emit-module-deps -module-name A -o %t/before-module/A.swiftmodule \
// RUN:   %t/Lib-before.swift %t/Caller.swift
// RUN: %emit-module-deps -module-name A -o %t/after-module/A.swiftmodule \
// RUN:   %t/Lib-after.swift %t/Caller.swift
// RUN: %compile-deps -module-name B -I %t/before-module \
// RUN:   -primary-file %t/client-Use.swift \
// RUN:   -emit-reference-dependencies-path %t/client-Use.swiftdeps
// RUN: %invalidated-files \
// RUN:   --edit %t/before-module/A.swiftmodule %t/after-module/A.swiftmodule \
// RUN:   --users %t/client-Use.swiftdeps \
// RUN:   | %FileCheck --check-prefix=CROSS %s

// RUN: %compile-deps -module-name A -primary-file %t/Lib-before.swift \
// RUN:   %t/Caller.swift \
// RUN:   -emit-reference-dependencies-path %t/Lib-before.swiftdeps
// RUN: %compile-deps -module-name A -primary-file %t/Lib-after.swift \
// RUN:   %t/Caller.swift \
// RUN:   -emit-reference-dependencies-path %t/Lib-after.swiftdeps
// RUN: %compile-deps -module-name A -primary-file %t/Caller.swift \
// RUN:   %t/Lib-before.swift \
// RUN:   -emit-reference-dependencies-path %t/Caller.swiftdeps
// RUN: %invalidated-files \
// RUN:   --edit %t/Lib-before.swiftdeps %t/Lib-after.swiftdeps \
// RUN:   --users %t/Caller.swiftdeps | %FileCheck --check-prefix=INTRA %s

// Ensure inactive `#if` / `defer` / getter / private-ext edits skip clients.
// CROSS: {{^}}client-Use: skip
// Ensure inactive `#if` / `defer` / getter / private-ext edits skip `Caller`.
// INTRA: {{^}}Caller: skip

//--- Lib-before.swift
#if false
public func deadTop() -> Int { 1 }
#endif
private extension Int { func h() -> Int { 1 } }
public struct S {
  public var a: Int = 1
  public var prop: Int { return 1 }
#if false
  public var deadField: Int = 1
#endif
}
public func f() -> Int {
  defer { _ = 1 }
#if true
  return 1
#endif
}
//--- Lib-after.swift
#if false
public func deadTop2() -> String { "changed" }
#endif
private extension Int { func h() -> Int { 1 }; func h2() -> Int { 2 } }
public struct S {
  public var a: Int = 1
  public var prop: Int { return 99 }
#if false
  public var deadField2: String = "changed"
#endif
}
public func f() -> Int {
  defer { _ = 999 }
#if false
  return 1
#else
  return 2
#endif
}
//--- Caller.swift
public func call(_ s: S) -> Int { s.a + s.prop + f() }
//--- client-Use.swift
import A
public func use(_ s: S) -> Int { s.a + s.prop + f() }
