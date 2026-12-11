// Changing the signature of a member of an extension must recompile its users.
// The extension's key embeds its body fingerprint (`USR@fingerprint`), so the
// edit replaces the extension's node, and every user of the old node
// recompiles. This doesn't depend on the source-file node.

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
//--- Third.swift
func third() { _ = Outer().bar() }
//--- before/Ext.swift
extension Outer { public func bar() -> Int { 1 } }
//--- after/Ext.swift
extension Outer { public func bar() -> Int8 { 1 } }
//--- client/Use.swift
import A
func f() { _ = Outer().bar() }
