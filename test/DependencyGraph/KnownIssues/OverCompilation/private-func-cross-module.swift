// Adding a `private` function to module A must not recompile any client file
// using unrelated extension members, top-level decls, or type-body members.
// Today the edit rotates `Node 0` in `A.swiftmodule`, whose arcs to every decl
// invalidate every downstream client.
// rdar://188355949.
// XFAIL: *

// RUN: %empty-directory(%t)
// RUN: split-file %s %t

// RUN: %emit-module-deps -module-name A -o %t/before/A.swiftmodule \
// RUN:   %t/Outer.swift %t/Ext.swift %t/before/Util.swift
// RUN: %emit-module-deps -module-name A -o %t/after/A.swiftmodule \
// RUN:   %t/Outer.swift %t/Ext.swift %t/after/Util.swift
// RUN: %compile-deps -module-name B -I %t/before \
// RUN:   -primary-file %t/client/UseExt.swift \
// RUN:   -emit-reference-dependencies-path %t/client-UseExt.swiftdeps
// RUN: %compile-deps -module-name B -I %t/before \
// RUN:   -primary-file %t/client/UseTop.swift \
// RUN:   -emit-reference-dependencies-path %t/client-UseTop.swiftdeps
// RUN: %compile-deps -module-name B -I %t/before \
// RUN:   -primary-file %t/client/UseType.swift \
// RUN:   -emit-reference-dependencies-path %t/client-UseType.swiftdeps
// RUN: %invalidated-files \
// RUN:   --edit %t/before/A.swiftmodule %t/after/A.swiftmodule \
// RUN:   --users %t/client-UseExt.swiftdeps %t/client-UseTop.swiftdeps \
// RUN:   %t/client-UseType.swiftdeps | %FileCheck --check-prefix=CROSS %s

// Ensure adding a private function skips a client using an extension member.
// CROSS: {{^}}client-UseExt: skip
// Ensure adding a private function skips a client using top-level decls.
// CROSS: {{^}}client-UseTop: skip
// Ensure adding a private function skips a client using a type-body member.
// CROSS: {{^}}client-UseType: skip

//--- Outer.swift
public struct Outer { public func inBody() -> Int { 0 } }
public func top() -> Int { 0 }
public var gv = 0
//--- Ext.swift
extension Outer { public func bar() -> Int { 1 } }
//--- before/Util.swift
public struct Util {}
//--- after/Util.swift
public struct Util {}
private func helperAdded() {}
//--- client/UseExt.swift
import A
func f(_ o: Outer) -> Int { o.bar() }
//--- client/UseTop.swift
import A
func f() -> Int { top() + gv }
//--- client/UseType.swift
import A
func f(_ o: Outer) -> Int { o.inBody() }
