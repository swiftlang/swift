// Changing the target of a typealias changes the size of `UsesAlias`, which is
// declared in the same file and uses the alias. Users of `UsesAlias` must
// recompile. The tokens of `UsesAlias` don't change, so today only the
// source-file node invalidates them.

// RUN: %empty-directory(%t)
// RUN: split-file %s %t

// Module A before and after the edit, built like swift-driver's separate
// -emit-module job builds it. A.swiftmodule embeds the module dependency graph.
// The client files are compiled against the old module.
// RUN: %empty-directory(%t/before-module)
// RUN: %empty-directory(%t/after-module)
// RUN: %target-swift-frontend -emit-module -module-name A -parse-as-library \
// RUN:   -experimental-skip-non-inlinable-function-bodies-without-types \
// RUN:   -o %t/before-module/A.swiftmodule %t/Third.swift \
// RUN:   %t/before/Types.swift
// RUN: %target-swift-frontend -emit-module -module-name A -parse-as-library \
// RUN:   -experimental-skip-non-inlinable-function-bodies-without-types \
// RUN:   -o %t/after-module/A.swiftmodule %t/Third.swift %t/after/Types.swift
// RUN: %target-swift-frontend -typecheck -module-name B -I %t/before-module \
// RUN:   -primary-file %t/client/Use.swift \
// RUN:   -emit-reference-dependencies-path %t/client-Use.swiftdeps
// RUN: %{python} %S/Inputs/invalidated-files.py %swift-dependency-tool \
// RUN:   --edit %t/before-module/A.swiftmodule %t/after-module/A.swiftmodule \
// RUN:   --users %t/client-Use.swiftdeps | %FileCheck --check-prefix=CROSS %s

// The graph of each file in module A. The edited file is compiled before and
// after the edit. The other files are compiled against the old sources.
// RUN: %target-swift-frontend -typecheck -module-name A -parse-as-library \
// RUN:   -primary-file %t/before/Types.swift %t/Third.swift \
// RUN:   -emit-reference-dependencies-path %t/Types-before.swiftdeps
// RUN: %target-swift-frontend -typecheck -module-name A -parse-as-library \
// RUN:   -primary-file %t/after/Types.swift %t/Third.swift \
// RUN:   -emit-reference-dependencies-path %t/Types-after.swiftdeps
// RUN: %target-swift-frontend -typecheck -module-name A -parse-as-library \
// RUN:   -primary-file %t/Third.swift %t/before/Types.swift \
// RUN:   -emit-reference-dependencies-path %t/Third.swiftdeps
// RUN: %{python} %S/Inputs/invalidated-files.py %swift-dependency-tool \
// RUN:   --edit %t/Types-before.swiftdeps %t/Types-after.swiftdeps --users \
// RUN:   %t/Third.swiftdeps | %FileCheck --check-prefix=INTRA %s

// CROSS: {{^}}client-Use: recompile
// INTRA: {{^}}Third: recompile

//--- Third.swift
func third() -> Int { MemoryLayout<UsesAlias>.size }
//--- before/Types.swift
public typealias Name = Int
public struct UsesAlias {
  public var name: Name = 0
  public init() {}
}
//--- after/Types.swift
public typealias Name = Int8
public struct UsesAlias {
  public var name: Name = 0
  public init() {}
}
//--- client/Use.swift
import A
func f() -> Int { MemoryLayout<UsesAlias>.size }
