// Changing the target of a typealias changes the size of `UsesAlias`, whose
// stored property has that type. Inside the module, `Types.swift` declares
// `UsesAlias` and looks up `Name`, so the `topLevel(Name)` node invalidates it.
// A client only sees `UsesAlias` with its type already resolved, so today only
// the source-file node of the module graph invalidates the client.

// RUN: %empty-directory(%t)
// RUN: split-file %s %t

// Module A before and after the edit, built like swift-driver's separate
// -emit-module job builds it. A.swiftmodule embeds the module dependency graph.
// The client files are compiled against the old module.
// RUN: %empty-directory(%t/before-module)
// RUN: %empty-directory(%t/after-module)
// RUN: %target-swift-frontend -emit-module -module-name A -parse-as-library \
// RUN:   -experimental-skip-non-inlinable-function-bodies-without-types \
// RUN:   -o %t/before-module/A.swiftmodule %t/Types.swift \
// RUN:   %t/before/Aliases.swift
// RUN: %target-swift-frontend -emit-module -module-name A -parse-as-library \
// RUN:   -experimental-skip-non-inlinable-function-bodies-without-types \
// RUN:   -o %t/after-module/A.swiftmodule %t/Types.swift \
// RUN:   %t/after/Aliases.swift
// RUN: %target-swift-frontend -typecheck -module-name B -I %t/before-module \
// RUN:   -primary-file %t/client/Use.swift \
// RUN:   -emit-reference-dependencies-path %t/client-Use.swiftdeps
// RUN: %{python} %S/Inputs/invalidated-files.py %swift-dependency-tool \
// RUN:   --edit %t/before-module/A.swiftmodule %t/after-module/A.swiftmodule \
// RUN:   --users %t/client-Use.swiftdeps | %FileCheck --check-prefix=CROSS %s

// The graph of each file in module A. The edited file is compiled before and
// after the edit. The other files are compiled against the old sources.
// RUN: %target-swift-frontend -typecheck -module-name A -parse-as-library \
// RUN:   -primary-file %t/before/Aliases.swift %t/Types.swift \
// RUN:   -emit-reference-dependencies-path %t/Aliases-before.swiftdeps
// RUN: %target-swift-frontend -typecheck -module-name A -parse-as-library \
// RUN:   -primary-file %t/after/Aliases.swift %t/Types.swift \
// RUN:   -emit-reference-dependencies-path %t/Aliases-after.swiftdeps
// RUN: %target-swift-frontend -typecheck -module-name A -parse-as-library \
// RUN:   -primary-file %t/Types.swift %t/before/Aliases.swift \
// RUN:   -emit-reference-dependencies-path %t/Types.swiftdeps
// RUN: %{python} %S/Inputs/invalidated-files.py %swift-dependency-tool \
// RUN:   --edit %t/Aliases-before.swiftdeps %t/Aliases-after.swiftdeps \
// RUN:   --users %t/Types.swiftdeps | %FileCheck --check-prefix=INTRA %s

// CROSS: {{^}}client-Use: recompile
// INTRA: {{^}}Types: recompile

//--- Types.swift
public struct UsesAlias {
  public var name: Name = 0
  public init() {}
}
//--- before/Aliases.swift
public typealias Name = Int
//--- after/Aliases.swift
public typealias Name = Int8
//--- client/Use.swift
import A
func f() -> Int { MemoryLayout<UsesAlias>.size }
