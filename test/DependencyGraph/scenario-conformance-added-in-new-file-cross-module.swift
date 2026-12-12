// Adding `extension Outer: P {}` in a new file changes which `h` a client calls
// for an `Outer`. So the client must recompile. Today only the source-file node
// of the module graph invalidates it.

// RUN: %empty-directory(%t)
// RUN: split-file %s %t

// Module A before and after the edit, built like swift-driver's separate
// -emit-module job builds it. A.swiftmodule embeds the module dependency graph.
// The client files are compiled against the old module.
// RUN: %empty-directory(%t/before-module)
// RUN: %empty-directory(%t/after-module)
// RUN: %target-swift-frontend -emit-module -module-name A -parse-as-library \
// RUN:   -experimental-skip-non-inlinable-function-bodies-without-types \
// RUN:   -o %t/before-module/A.swiftmodule %t/Outer.swift
// RUN: %target-swift-frontend -emit-module -module-name A -parse-as-library \
// RUN:   -experimental-skip-non-inlinable-function-bodies-without-types \
// RUN:   -o %t/after-module/A.swiftmodule %t/Outer.swift %t/after/Ext.swift
// RUN: %target-swift-frontend -typecheck -module-name B -I %t/before-module \
// RUN:   -primary-file %t/client/Use.swift \
// RUN:   -emit-reference-dependencies-path %t/client-Use.swiftdeps
// RUN: %{python} %S/Inputs/invalidated-files.py %swift-dependency-tool \
// RUN:   --edit %t/before-module/A.swiftmodule %t/after-module/A.swiftmodule \
// RUN:   --users %t/client-Use.swiftdeps | %FileCheck --check-prefix=CROSS %s

// CROSS: {{^}}client-Use: recompile

//--- Outer.swift
public struct Outer { public init() {} }
public protocol P {}
public func h<T: P>(_ t: T) -> Int { 1 }
public func h(_ a: Any) -> Int { 2 }
//--- after/Ext.swift
extension Outer: P {}
//--- client/Use.swift
import A
func k(_ o: Outer) -> Int { h(o) }
