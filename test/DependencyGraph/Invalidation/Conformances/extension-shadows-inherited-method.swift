// Adding `extension Sub { func foo(_: Int) }` in another file shadows
// `Base.foo(_: Any)`. Passes without `Node 0` via `member(Sub, foo)`; guards
// that `DirectLookupRequest` keeps recording the receiver's own `DeclContext`.

// RUN: %empty-directory(%t)
// RUN: split-file %s %t

// RUN: %emit-module-deps -module-name A -o %t/before-module/A.swiftmodule \
// RUN:   %t/Base.swift %t/Caller.swift
// RUN: %emit-module-deps -module-name A -o %t/after-module/A.swiftmodule \
// RUN:   %t/Base.swift %t/Ext.swift %t/Caller.swift
// RUN: %compile-deps -module-name B -I %t/before-module \
// RUN:   -primary-file %t/client-Use.swift \
// RUN:   -emit-reference-dependencies-path %t/client-Use.swiftdeps
// RUN: %invalidated-files \
// RUN:   --edit %t/before-module/A.swiftmodule %t/after-module/A.swiftmodule \
// RUN:   --users %t/client-Use.swiftdeps \
// RUN:   | %FileCheck --check-prefix=CROSS %s

// RUN: %compile-deps -module-name A -primary-file %t/Caller.swift \
// RUN:   %t/Base.swift -emit-reference-dependencies-path %t/Caller.swiftdeps
// RUN: %compile-deps -module-name A -primary-file %t/Ext.swift \
// RUN:   %t/Base.swift %t/Caller.swift \
// RUN:   -emit-reference-dependencies-path %t/Ext.swiftdeps
// RUN: %invalidated-files --edit - %t/Ext.swiftdeps \
// RUN:   --users %t/Caller.swiftdeps | %FileCheck --check-prefix=INTRA %s

// Ensure shadowing `Base.foo()` on `Sub` recompiles cross-module callers.
// CROSS: {{^}}client-Use: recompile
// Ensure shadowing `Base.foo()` on `Sub` recompiles intra-module callers.
// INTRA: {{^}}Caller: recompile

//--- Base.swift
open class Base { public func foo(_ x: Any) -> Int { 1 } }
public class Sub: Base {}
//--- Ext.swift
extension Sub { public func foo(_ x: Int) -> Int { 2 } }
//--- Caller.swift
public func call(_ s: Sub) -> Int { s.foo(1) }
//--- client-Use.swift
import A
public func use(_ s: Sub) -> Int { s.foo(1) }
