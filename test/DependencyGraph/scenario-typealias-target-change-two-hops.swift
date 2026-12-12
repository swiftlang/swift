// `Third.swift` uses only `UsesAlias`, whose stored property has type `Name`.
// Changing the target of `Name` changes the size of `UsesAlias`, so
// `Third.swift` must recompile. Today `Types.swift` recompiles in the first
// wave, but none of its fingerprints change, so no wave reaches `Third.swift`.
// The source-file node doesn't help here.
// No radar yet.
// XFAIL: *

// RUN: %empty-directory(%t)
// RUN: split-file %s %t

// The graph of each file in module A. The edited file is compiled before and
// after the edit. The other files are compiled against the old sources.
// `Types.swift` recompiles in the first wave. So it is compiled against
// the new sources too, and integrated as a second edit.
// RUN: %target-swift-frontend -typecheck -module-name A -parse-as-library \
// RUN:   -primary-file %t/before/Aliases.swift %t/Types.swift %t/Third.swift \
// RUN:   -emit-reference-dependencies-path %t/Aliases-before.swiftdeps
// RUN: %target-swift-frontend -typecheck -module-name A -parse-as-library \
// RUN:   -primary-file %t/after/Aliases.swift %t/Types.swift %t/Third.swift \
// RUN:   -emit-reference-dependencies-path %t/Aliases-after.swiftdeps
// RUN: %target-swift-frontend -typecheck -module-name A -parse-as-library \
// RUN:   -primary-file %t/Third.swift %t/Types.swift %t/before/Aliases.swift \
// RUN:   -emit-reference-dependencies-path %t/Third.swiftdeps
// RUN: %target-swift-frontend -typecheck -module-name A -parse-as-library \
// RUN:   -primary-file %t/Types.swift %t/Third.swift %t/before/Aliases.swift \
// RUN:   -emit-reference-dependencies-path %t/Types.swiftdeps
// RUN: %target-swift-frontend -typecheck -module-name A -parse-as-library \
// RUN:   -primary-file %t/Types.swift %t/Third.swift %t/after/Aliases.swift \
// RUN:   -emit-reference-dependencies-path %t/Types-after.swiftdeps
// RUN: %{python} %S/Inputs/invalidated-files.py %swift-dependency-tool \
// RUN:   --edit %t/Aliases-before.swiftdeps %t/Aliases-after.swiftdeps \
// RUN:   --edit %t/Types.swiftdeps %t/Types-after.swiftdeps --users \
// RUN:   %t/Third.swiftdeps | %FileCheck --check-prefix=INTRA %s

// INTRA: {{^}}Third: recompile

//--- Types.swift
public struct UsesAlias {
  public var name: Name = 0
  public init() {}
}
//--- Third.swift
func third() -> Int { MemoryLayout<UsesAlias>.size }
//--- before/Aliases.swift
public typealias Name = Int
//--- after/Aliases.swift
public typealias Name = Int8
