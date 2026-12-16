// `Outer` declares nested `public struct Inner` and stores `var inner: Inner`.
// Adding a field to `Inner` grows `Outer`, so callers of `Outer` must
// recompile. Today `parseMemberDeclList` hashes `Inner {}` as empty in
// `Outer`'s body fingerprint, so both skip (rdar://178535430).
// XFAIL: *

// RUN: %empty-directory(%t)
// RUN: split-file %s %t

// RUN: %emit-module-deps -module-name A -o %t/before-module/A.swiftmodule \
// RUN:   %t/Outer-before.swift %t/Caller.swift
// RUN: %emit-module-deps -module-name A -o %t/after-module/A.swiftmodule \
// RUN:   %t/Outer-after.swift %t/Caller.swift
// RUN: %compile-deps -module-name B -I %t/before-module \
// RUN:   -primary-file %t/client-Use.swift \
// RUN:   -emit-reference-dependencies-path %t/client-Use.swiftdeps
// RUN: %invalidated-files \
// RUN:   --edit %t/before-module/A.swiftmodule %t/after-module/A.swiftmodule \
// RUN:   --users %t/client-Use.swiftdeps \
// RUN:   | %FileCheck --check-prefix=CROSS %s

// RUN: %compile-deps -module-name A -primary-file %t/Outer-before.swift \
// RUN:   %t/Caller.swift \
// RUN:   -emit-reference-dependencies-path %t/Outer-before.swiftdeps
// RUN: %compile-deps -module-name A -primary-file %t/Outer-after.swift \
// RUN:   %t/Caller.swift \
// RUN:   -emit-reference-dependencies-path %t/Outer-after.swiftdeps
// RUN: %compile-deps -module-name A -primary-file %t/Caller.swift \
// RUN:   %t/Outer-before.swift \
// RUN:   -emit-reference-dependencies-path %t/Caller.swiftdeps
// RUN: %invalidated-files \
// RUN:   --edit %t/Outer-before.swiftdeps %t/Outer-after.swiftdeps \
// RUN:   --users %t/Caller.swiftdeps | %FileCheck --check-prefix=INTRA %s

// Ensure growing nested `Outer.Inner` recompiles cross-module `Outer` users.
// CROSS: {{^}}client-Use: recompile
// Ensure growing nested `Outer.Inner` recompiles intra-module `Outer` users.
// INTRA: {{^}}Caller: recompile

//--- Outer-before.swift
public struct Outer {
  public struct Inner { public var a: Int = 1 }
  public var inner = Inner()
}
//--- Outer-after.swift
public struct Outer {
  public struct Inner { public var a: Int = 1; private var b: Int = 2 }
  public var inner = Inner()
}
//--- Caller.swift
public func call() -> Int { MemoryLayout<Outer>.size }
//--- client-Use.swift
import A
public func use() -> Int { MemoryLayout<Outer>.size }
