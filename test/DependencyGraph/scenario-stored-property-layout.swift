// Adding a private stored property to `Settings` changes its size, so files
// that use `Settings` must recompile. The property is in the type's body, so
// the type's fingerprint changes. This doesn't depend on the source-file node.

// RUN: %empty-directory(%t)
// RUN: split-file %s %t

// The graph of each file in module A. The edited file is compiled before and
// after the edit. The other files are compiled against the old sources.
// RUN: %target-swift-frontend -typecheck -module-name A -parse-as-library \
// RUN:   -primary-file %t/before/Stored.swift %t/Containers.swift \
// RUN:   -emit-reference-dependencies-path %t/Stored-before.swiftdeps
// RUN: %target-swift-frontend -typecheck -module-name A -parse-as-library \
// RUN:   -primary-file %t/after/Stored.swift %t/Containers.swift \
// RUN:   -emit-reference-dependencies-path %t/Stored-after.swiftdeps
// RUN: %target-swift-frontend -typecheck -module-name A -parse-as-library \
// RUN:   -primary-file %t/Containers.swift %t/before/Stored.swift \
// RUN:   -emit-reference-dependencies-path %t/Containers.swiftdeps
// RUN: %{python} %S/Inputs/invalidated-files.py %swift-dependency-tool \
// RUN:   --edit %t/Stored-before.swiftdeps %t/Stored-after.swiftdeps --users \
// RUN:   %t/Containers.swiftdeps | %FileCheck --check-prefix=INTRA %s

// INTRA: {{^}}Containers: recompile

//--- Containers.swift
public struct StoresSettings {
  public var settings = Settings()
  public init() {}
}
//--- before/Stored.swift
public struct Settings {
  public var a = 0
  public init() {}
}
//--- after/Stored.swift
public struct Settings {
  public var a = 0
  private var b = 0
  public init() {}
}
