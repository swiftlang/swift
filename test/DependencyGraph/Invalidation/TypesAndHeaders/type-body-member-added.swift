// Adding a member to a type body can change overload resolution for users of
// its members, so they must recompile. The type's body fingerprint changes, so
// this passes without needing `Node 0`.

// RUN: %empty-directory(%t)
// RUN: split-file %s %t

// Cross-module:
// RUN: %emit-module-deps -module-name A -o %t/before/A.swiftmodule \
// RUN:   %t/before/Outer.swift
// RUN: %emit-module-deps -module-name A -o %t/after/A.swiftmodule \
// RUN:   %t/after/Outer.swift
// RUN: %compile-deps -module-name B -I %t/before \
// RUN:   -primary-file %t/client/Use.swift \
// RUN:   -emit-reference-dependencies-path %t/client-Use.swiftdeps
// RUN: %invalidated-files \
// RUN:   --edit %t/before/A.swiftmodule %t/after/A.swiftmodule \
// RUN:   --users %t/client-Use.swiftdeps | %FileCheck --check-prefix=CROSS %s

// Intra-module:
// RUN: %compile-deps -module-name A -primary-file %t/before/Outer.swift \
// RUN:   %t/Third.swift \
// RUN:   -emit-reference-dependencies-path %t/Outer-before.swiftdeps
// RUN: %compile-deps -module-name A -primary-file %t/after/Outer.swift \
// RUN:   %t/Third.swift \
// RUN:   -emit-reference-dependencies-path %t/Outer-after.swiftdeps
// RUN: %compile-deps -module-name A -primary-file %t/Third.swift \
// RUN:   %t/before/Outer.swift \
// RUN:   -emit-reference-dependencies-path %t/Third.swiftdeps
// RUN: %invalidated-files \
// RUN:   --edit %t/Outer-before.swiftdeps %t/Outer-after.swiftdeps \
// RUN:   --users %t/Third.swiftdeps | %FileCheck --check-prefix=INTRA %s

// Ensure adding `Outer.m(_: Int)` recompiles a client caller of `o.m(1)`.
// CROSS: {{^}}client-Use: recompile
// Ensure adding `Outer.m(_: Int)` recompiles an intra caller of `o.m(1)`.
// INTRA: {{^}}Third: recompile

//--- Third.swift
func third(_ o: Outer) -> Int { o.m(1) }
//--- before/Outer.swift
public struct Outer { public func m(_ x: Any) -> Int { 0 } }
//--- after/Outer.swift
public struct Outer {
  public func m(_ x: Any) -> Int { 0 }
  public func m(_ x: Int) -> Int { 1 }
}
//--- client/Use.swift
import A
func f(_ o: Outer) -> Int { o.m(1) }
