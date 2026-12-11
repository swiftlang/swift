// Adding a private function to module `A` must not recompile any file of a
// client module. Today the edit changes the source-file node of `A`'s module
// graph, and that node has an arc to every declaration in `A`. So every client
// file that uses `A` recompiles, whatever it uses: a member of an extension,
// top-level declarations, or a member declared in a type body.
// rdar://188355949.
// XFAIL: *

// RUN: %empty-directory(%t)
// RUN: split-file %s %t

// Module A before and after the edit, built like swift-driver's separate
// -emit-module job builds it. A.swiftmodule embeds the module dependency graph.
// The client files are compiled against the old module.
// RUN: %empty-directory(%t/before-module)
// RUN: %empty-directory(%t/after-module)
// RUN: %target-swift-frontend -emit-module -module-name A -parse-as-library \
// RUN:   -experimental-skip-non-inlinable-function-bodies-without-types \
// RUN:   -o %t/before-module/A.swiftmodule %t/Outer.swift %t/Ext.swift \
// RUN:   %t/before/Util.swift
// RUN: %target-swift-frontend -emit-module -module-name A -parse-as-library \
// RUN:   -experimental-skip-non-inlinable-function-bodies-without-types \
// RUN:   -o %t/after-module/A.swiftmodule %t/Outer.swift %t/Ext.swift \
// RUN:   %t/after/Util.swift
// RUN: %target-swift-frontend -typecheck -module-name B -I %t/before-module \
// RUN:   -primary-file %t/client/UseExt.swift \
// RUN:   -emit-reference-dependencies-path %t/client-UseExt.swiftdeps
// RUN: %target-swift-frontend -typecheck -module-name B -I %t/before-module \
// RUN:   -primary-file %t/client/UseTop.swift \
// RUN:   -emit-reference-dependencies-path %t/client-UseTop.swiftdeps
// RUN: %target-swift-frontend -typecheck -module-name B -I %t/before-module \
// RUN:   -primary-file %t/client/UseType.swift \
// RUN:   -emit-reference-dependencies-path %t/client-UseType.swiftdeps
// RUN: %{python} %S/Inputs/invalidated-files.py %swift-dependency-tool \
// RUN:   --edit %t/before-module/A.swiftmodule %t/after-module/A.swiftmodule \
// RUN:   --users %t/client-UseExt.swiftdeps %t/client-UseTop.swiftdeps \
// RUN:   %t/client-UseType.swiftdeps | %FileCheck --check-prefix=CROSS %s

// CROSS: {{^}}client-UseExt: skip
// CROSS: {{^}}client-UseTop: skip
// CROSS: {{^}}client-UseType: skip

//--- Outer.swift
public struct Outer {
  public init() {}
  public func inBody() -> Int { 0 }
}
public func top() -> Int { 0 }
public var gv: Int = 0
//--- Ext.swift
extension Outer { public func bar() -> Int { 1 } }
//--- before/Util.swift
public struct Util { public init() {} }
//--- after/Util.swift
public struct Util { public init() {} }
private func helperAdded() {}
//--- client/UseExt.swift
import A
func f() -> Int { Outer().bar() }
//--- client/UseTop.swift
import A
func f() -> Int { top() + gv }
//--- client/UseType.swift
import A
func f() -> Int { Outer().inBody() }
