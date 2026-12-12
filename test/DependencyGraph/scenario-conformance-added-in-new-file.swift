// Adding `extension Outer: P {}` in a new file changes which `h` `Third.swift`
// calls for an `Outer`: `h<T: P>` instead of `h(_: Any)`. So `Third.swift` must
// recompile. `Third.swift` never looks up a member of `Outer`, and a failed
// conformance lookup records no dependency. So `Third.swift` depends only on
// `topLevel(Outer)`, `topLevel(P)` and `topLevel(h)`, and the new file provides
// none of them. The source-file node doesn't help here.
// No radar yet.
// XFAIL: *

// RUN: %empty-directory(%t)
// RUN: split-file %s %t

// The graph of each file in module A. The new file is compiled with the new
// sources, and the other files against the old ones.
// RUN: %target-swift-frontend -typecheck -module-name A -parse-as-library \
// RUN:   -primary-file %t/after/Ext.swift %t/Outer.swift %t/Third.swift \
// RUN:   -emit-reference-dependencies-path %t/Ext-after.swiftdeps
// RUN: %target-swift-frontend -typecheck -module-name A -parse-as-library \
// RUN:   -primary-file %t/Third.swift %t/Outer.swift \
// RUN:   -emit-reference-dependencies-path %t/Third.swiftdeps
// RUN: %{python} %S/Inputs/invalidated-files.py %swift-dependency-tool \
// RUN:   --edit - %t/Ext-after.swiftdeps --users %t/Third.swiftdeps | \
// RUN:   %FileCheck --check-prefix=INTRA %s

// INTRA: {{^}}Third: recompile

//--- Outer.swift
public struct Outer { public init() {} }
public protocol P {}
public func h<T: P>(_ t: T) -> Int { 1 }
public func h(_ a: Any) -> Int { 2 }
//--- Third.swift
func k(_ o: Outer) -> Int { h(o) }
//--- after/Ext.swift
extension Outer: P {}
