// Adding an overload of `foo` in another file can change which `foo` a caller
// calls. So the callers must recompile. Inside the module the new
// `topLevel(foo)` node invalidates them. Across modules both `foo`s share one
// node in the module graph, so today only the source-file node invalidates the
// client.

// RUN: %empty-directory(%t)
// RUN: split-file %s %t

// Module A before and after the edit, built like swift-driver's separate
// -emit-module job builds it. A.swiftmodule embeds the module dependency graph.
// The client files are compiled against the old module.
// RUN: %empty-directory(%t/before-module)
// RUN: %empty-directory(%t/after-module)
// RUN: %target-swift-frontend -emit-module -module-name A -parse-as-library \
// RUN:   -experimental-skip-non-inlinable-function-bodies-without-types \
// RUN:   -o %t/before-module/A.swiftmodule %t/F1.swift %t/Third.swift \
// RUN:   %t/before/F2.swift
// RUN: %target-swift-frontend -emit-module -module-name A -parse-as-library \
// RUN:   -experimental-skip-non-inlinable-function-bodies-without-types \
// RUN:   -o %t/after-module/A.swiftmodule %t/F1.swift %t/Third.swift \
// RUN:   %t/after/F2.swift
// RUN: %target-swift-frontend -typecheck -module-name B -I %t/before-module \
// RUN:   -primary-file %t/client/Use.swift \
// RUN:   -emit-reference-dependencies-path %t/client-Use.swiftdeps
// RUN: %{python} %S/Inputs/invalidated-files.py %swift-dependency-tool \
// RUN:   --edit %t/before-module/A.swiftmodule %t/after-module/A.swiftmodule \
// RUN:   --users %t/client-Use.swiftdeps | %FileCheck --check-prefix=CROSS %s

// The graph of each file in module A. The edited file is compiled before and
// after the edit. The other files are compiled against the old sources.
// RUN: %target-swift-frontend -typecheck -module-name A -parse-as-library \
// RUN:   -primary-file %t/before/F2.swift %t/F1.swift %t/Third.swift \
// RUN:   -emit-reference-dependencies-path %t/F2-before.swiftdeps
// RUN: %target-swift-frontend -typecheck -module-name A -parse-as-library \
// RUN:   -primary-file %t/after/F2.swift %t/F1.swift %t/Third.swift \
// RUN:   -emit-reference-dependencies-path %t/F2-after.swiftdeps
// RUN: %target-swift-frontend -typecheck -module-name A -parse-as-library \
// RUN:   -primary-file %t/Third.swift %t/F1.swift %t/before/F2.swift \
// RUN:   -emit-reference-dependencies-path %t/Third.swiftdeps
// RUN: %{python} %S/Inputs/invalidated-files.py %swift-dependency-tool \
// RUN:   --edit %t/F2-before.swiftdeps %t/F2-after.swiftdeps --users \
// RUN:   %t/Third.swiftdeps | %FileCheck --check-prefix=INTRA %s

// CROSS: {{^}}client-Use: recompile
// INTRA: {{^}}Third: recompile

//--- F1.swift
public func foo(_ a: Any) -> Int { 1 }
//--- Third.swift
func third() -> Int { foo(123) }
//--- before/F2.swift
public struct F2 { public init() {} }
//--- after/F2.swift
public struct F2 { public init() {} }
public func foo(_ a: Int) -> Int { 2 }
//--- client/Use.swift
import A
func f() -> Int { foo(123) }
