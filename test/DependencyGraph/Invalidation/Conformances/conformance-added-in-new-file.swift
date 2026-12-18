// Adding `extension Outer: P {}` in a new file changes `h(o)` from `h(_: Any)`
// to `h<T: P>`. Cross-module invalidation relies on `Node 0` today (guarding
// `Node 0` arc removal); intra-module passes under `-emit-irgen` because
// lowering `Outer` records `nominal(Outer)` in `Use`.

// RUN: %empty-directory(%t)
// RUN: split-file %s %t

// RUN: %emit-module-deps -module-name A -o %t/before-module/A.swiftmodule \
// RUN:   %t/Outer.swift
// RUN: %emit-module-deps -module-name A -o %t/after-module/A.swiftmodule \
// RUN:   %t/Outer.swift %t/Ext.swift
// RUN: %compile-deps -module-name B -I %t/before-module \
// RUN:   -primary-file %t/client-Use.swift \
// RUN:   -emit-reference-dependencies-path %t/client-Use.swiftdeps
// RUN: %invalidated-files \
// RUN:   --edit %t/before-module/A.swiftmodule %t/after-module/A.swiftmodule \
// RUN:   --users %t/client-Use.swiftdeps \
// RUN:   | %FileCheck --check-prefix=CROSS %s

// RUN: %compile-deps -module-name A -primary-file %t/Use.swift %t/Outer.swift \
// RUN:   -emit-reference-dependencies-path %t/Use.swiftdeps
// RUN: %compile-deps -module-name A -primary-file %t/Ext.swift \
// RUN:   %t/Outer.swift %t/Use.swift \
// RUN:   -emit-reference-dependencies-path %t/Ext.swiftdeps
// RUN: %invalidated-files --edit - %t/Ext.swiftdeps \
// RUN:   --users %t/Use.swiftdeps | %FileCheck --check-prefix=INTRA %s

// Ensure adding `extension Outer: P` in module `A` recompiles `client-Use`.
// CROSS: {{^}}client-Use: recompile
// Ensure adding `extension Outer: P` in a new file recompiles `Use`.
// INTRA: {{^}}Use: recompile

//--- Outer.swift
public protocol P {}
public struct Outer {}
//--- Ext.swift
extension Outer: P {}
//--- Use.swift
public func h(_ x: Any) -> Int { 0 }
public func h<T: P>(_ x: T) -> Int { 1 }
public func call(_ o: Outer) -> Int { h(o) }
//--- client-Use.swift
import A
public func h(_ x: Any) -> Int { 0 }
public func h<T: P>(_ x: T) -> Int { 1 }
public func use(_ o: Outer) -> Int { h(o) }
