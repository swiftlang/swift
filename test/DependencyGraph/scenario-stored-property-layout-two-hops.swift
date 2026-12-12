// `Third.swift` and the client use only `StoresSettings`, which stores a
// `Settings`. Adding a private stored property to `Settings` changes the size
// of `StoresSettings`, so both must recompile. Today `Containers.swift`
// recompiles in the first wave, but none of its fingerprints change, so no wave
// reaches `Third.swift`. The client's module graph doesn't record that
// `StoresSettings` contains a `Settings` at all. The source-file node doesn't
// help here.
// rdar://178535430 is the same failure through an `@_exported import`.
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
// RUN:   -o %t/before-module/A.swiftmodule %t/Containers.swift %t/Third.swift \
// RUN:   %t/before/Stored.swift
// RUN: %target-swift-frontend -emit-module -module-name A -parse-as-library \
// RUN:   -experimental-skip-non-inlinable-function-bodies-without-types \
// RUN:   -o %t/after-module/A.swiftmodule %t/Containers.swift %t/Third.swift \
// RUN:   %t/after/Stored.swift
// RUN: %target-swift-frontend -typecheck -module-name B -I %t/before-module \
// RUN:   -primary-file %t/client/Use.swift \
// RUN:   -emit-reference-dependencies-path %t/client-Use.swiftdeps
// RUN: %{python} %S/Inputs/invalidated-files.py %swift-dependency-tool \
// RUN:   --edit %t/before-module/A.swiftmodule %t/after-module/A.swiftmodule \
// RUN:   --users %t/client-Use.swiftdeps | %FileCheck --check-prefix=CROSS %s

// The graph of each file in module A. The edited file is compiled before and
// after the edit. The other files are compiled against the old sources.
// `Containers.swift` recompiles in the first wave. So it is compiled against
// the new sources too, and integrated as a second edit.
// RUN: %target-swift-frontend -typecheck -module-name A -parse-as-library \
// RUN:   -primary-file %t/before/Stored.swift %t/Containers.swift \
// RUN:   %t/Third.swift \
// RUN:   -emit-reference-dependencies-path %t/Stored-before.swiftdeps
// RUN: %target-swift-frontend -typecheck -module-name A -parse-as-library \
// RUN:   -primary-file %t/after/Stored.swift %t/Containers.swift \
// RUN:   %t/Third.swift \
// RUN:   -emit-reference-dependencies-path %t/Stored-after.swiftdeps
// RUN: %target-swift-frontend -typecheck -module-name A -parse-as-library \
// RUN:   -primary-file %t/Third.swift %t/Containers.swift \
// RUN:   %t/before/Stored.swift \
// RUN:   -emit-reference-dependencies-path %t/Third.swiftdeps
// RUN: %target-swift-frontend -typecheck -module-name A -parse-as-library \
// RUN:   -primary-file %t/Containers.swift %t/Third.swift \
// RUN:   %t/before/Stored.swift \
// RUN:   -emit-reference-dependencies-path %t/Containers.swiftdeps
// RUN: %target-swift-frontend -typecheck -module-name A -parse-as-library \
// RUN:   -primary-file %t/Containers.swift %t/Third.swift \
// RUN:   %t/after/Stored.swift \
// RUN:   -emit-reference-dependencies-path %t/Containers-after.swiftdeps
// RUN: %{python} %S/Inputs/invalidated-files.py %swift-dependency-tool \
// RUN:   --edit %t/Stored-before.swiftdeps %t/Stored-after.swiftdeps \
// RUN:   --edit %t/Containers.swiftdeps %t/Containers-after.swiftdeps --users \
// RUN:   %t/Third.swiftdeps | %FileCheck --check-prefix=INTRA %s

// CROSS: {{^}}client-Use: recompile
// INTRA: {{^}}Third: recompile

//--- Containers.swift
public struct StoresSettings {
  public var settings = Settings()
  public init() {}
}
//--- Third.swift
func third() -> Int { MemoryLayout<StoresSettings>.size }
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
//--- client/Use.swift
import A
func f() -> Int { MemoryLayout<StoresSettings>.size }
