// Flipping an `#if` condition inside a struct body changes its active members.
// Passes without `Node 0` because `parseDeclList` hashes active `#if` tokens
// into `nominal(S)`'s body fingerprint.

// RUN: %empty-directory(%t)
// RUN: split-file %s %t

// RUN: %emit-module-deps -module-name A -o %t/before-module/A.swiftmodule \
// RUN:   %t/S-before.swift %t/Caller.swift
// RUN: %emit-module-deps -module-name A -o %t/after-module/A.swiftmodule \
// RUN:   %t/S-after.swift %t/Caller.swift
// RUN: %compile-deps -module-name B -I %t/before-module \
// RUN:   -primary-file %t/client-Use.swift \
// RUN:   -emit-reference-dependencies-path %t/client-Use.swiftdeps
// RUN: %invalidated-files \
// RUN:   --edit %t/before-module/A.swiftmodule %t/after-module/A.swiftmodule \
// RUN:   --users %t/client-Use.swiftdeps \
// RUN:   | %FileCheck --check-prefix=CROSS %s

// RUN: %compile-deps -module-name A -primary-file %t/S-before.swift \
// RUN:   %t/Caller.swift \
// RUN:   -emit-reference-dependencies-path %t/S-before.swiftdeps
// RUN: %compile-deps -module-name A -primary-file %t/S-after.swift \
// RUN:   %t/Caller.swift -emit-reference-dependencies-path %t/S-after.swiftdeps
// RUN: %compile-deps -module-name A -primary-file %t/Caller.swift \
// RUN:   %t/S-before.swift \
// RUN:   -emit-reference-dependencies-path %t/Caller.swiftdeps
// RUN: %invalidated-files --edit %t/S-before.swiftdeps %t/S-after.swiftdeps \
// RUN:   --users %t/Caller.swiftdeps | %FileCheck --check-prefix=INTRA %s

// Ensure flipping `#if` inside `S`'s body recompiles cross-module callers.
// CROSS: {{^}}client-Use: recompile
// Ensure flipping `#if` inside `S`'s body recompiles intra-module callers.
// INTRA: {{^}}Caller: recompile

//--- S-before.swift
public struct S {
  public var a: Int = 1
#if false
  public var b: Int = 2
#endif
}
//--- S-after.swift
public struct S {
  public var a: Int = 1
#if true
  public var b: Int = 2
#endif
}
//--- Caller.swift
public func call(_ s: S) -> Int { s.a }
//--- client-Use.swift
import A
public func use(_ s: S) -> Int { s.a }
