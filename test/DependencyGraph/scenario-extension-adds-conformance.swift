// Adding a conformance in an extension can change which overload a user of the
// extended type calls: here `h(Outer())` moves from `h(_: Any)` to `h<T: P>`.
// So the users must recompile. An empty extension's node has the same key with
// or without the conformance, so today only the extending file's source-file
// node invalidates them.

// RUN: %empty-directory(%t)
// RUN: split-file %s %t

// Module A before and after the edit, built like swift-driver's separate
// -emit-module job builds it. A.swiftmodule embeds the module dependency graph.
// The client files are compiled against the old module.
// RUN: %empty-directory(%t/before-module)
// RUN: %empty-directory(%t/after-module)
// RUN: %target-swift-frontend -emit-module -module-name A -parse-as-library \
// RUN:   -experimental-skip-non-inlinable-function-bodies-without-types \
// RUN:   -o %t/before-module/A.swiftmodule %t/Outer.swift %t/Third.swift \
// RUN:   %t/before/Ext.swift
// RUN: %target-swift-frontend -emit-module -module-name A -parse-as-library \
// RUN:   -experimental-skip-non-inlinable-function-bodies-without-types \
// RUN:   -o %t/after-module/A.swiftmodule %t/Outer.swift %t/Third.swift \
// RUN:   %t/after/Ext.swift
// RUN: %target-swift-frontend -typecheck -module-name B -I %t/before-module \
// RUN:   -primary-file %t/client/Use.swift \
// RUN:   -emit-reference-dependencies-path %t/client-Use.swiftdeps
// RUN: %{python} %S/Inputs/invalidated-files.py %swift-dependency-tool \
// RUN:   --edit %t/before-module/A.swiftmodule %t/after-module/A.swiftmodule \
// RUN:   --users %t/client-Use.swiftdeps | %FileCheck --check-prefix=CROSS %s

// The graph of each file in module A. The edited file is compiled before and
// after the edit. The other files are compiled against the old sources.
// RUN: %target-swift-frontend -typecheck -module-name A -parse-as-library \
// RUN:   -primary-file %t/before/Ext.swift %t/Outer.swift %t/Third.swift \
// RUN:   -emit-reference-dependencies-path %t/Ext-before.swiftdeps
// RUN: %target-swift-frontend -typecheck -module-name A -parse-as-library \
// RUN:   -primary-file %t/after/Ext.swift %t/Outer.swift %t/Third.swift \
// RUN:   -emit-reference-dependencies-path %t/Ext-after.swiftdeps
// RUN: %target-swift-frontend -typecheck -module-name A -parse-as-library \
// RUN:   -primary-file %t/Third.swift %t/Outer.swift %t/before/Ext.swift \
// RUN:   -emit-reference-dependencies-path %t/Third.swiftdeps
// RUN: %{python} %S/Inputs/invalidated-files.py %swift-dependency-tool \
// RUN:   --edit %t/Ext-before.swiftdeps %t/Ext-after.swiftdeps --users \
// RUN:   %t/Third.swiftdeps | %FileCheck --check-prefix=INTRA %s

// CROSS: {{^}}client-Use: recompile
// INTRA: {{^}}Third: recompile

//--- Outer.swift
public struct Outer { public init() {} }
public protocol P {}
public func h<T: P>(_ t: T) -> Int { 1 }
public func h(_ a: Any) -> Int { 2 }
//--- Third.swift
func third() -> Int { h(Outer()) }
//--- before/Ext.swift
extension Outer {}
//--- after/Ext.swift
extension Outer: P {}
//--- client/Use.swift
import A
func f() -> Int { h(Outer()) }
