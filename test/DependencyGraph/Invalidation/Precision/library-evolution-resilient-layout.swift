// Under `-enable-library-evolution`, a non-`@frozen` `Settings` has resilient
// layout (queried dynamically via VWT). Adding a private stored property to
// `Settings` must skip downstream clients that store `Settings` in either a
// resilient struct (`StoresSettings`) or a `@frozen` struct (`FrozenHost`).
// Guards resilient layout precision.
// Contrast with KnownIssues/UnderCompilation/Layout/
// library-evolution-frozen-layout-two-hops.swift.

// RUN: %empty-directory(%t)
// RUN: split-file %s %t

// RUN: %emit-module-deps -enable-library-evolution -module-name A \
// RUN:   -o %t/before/A.swiftmodule %t/Containers.swift %t/before/Stored.swift
// RUN: %emit-module-deps -enable-library-evolution -module-name A \
// RUN:   -o %t/after/A.swiftmodule %t/Containers.swift %t/after/Stored.swift
// RUN: %compile-deps -module-name B -I %t/before \
// RUN:   -primary-file %t/client/UseResilient.swift \
// RUN:   -emit-reference-dependencies-path %t/client-UseResilient.swiftdeps
// RUN: %compile-deps -module-name B -I %t/before \
// RUN:   -primary-file %t/client/UseFrozen.swift \
// RUN:   -emit-reference-dependencies-path %t/client-UseFrozen.swiftdeps
// RUN: %invalidated-files \
// RUN:   --edit %t/before/A.swiftmodule %t/after/A.swiftmodule \
// RUN:   --users %t/client-UseResilient.swiftdeps \
// RUN:     %t/client-UseFrozen.swiftdeps | %FileCheck --check-prefix=CROSS %s

// Ensure growing resilient `Settings` skips resilient `StoresSettings` users.
// CROSS: {{^}}client-UseResilient: skip
// Ensure growing resilient `Settings` skips clients of `@frozen FrozenHost`.
// CROSS: {{^}}client-UseFrozen: skip

//--- Containers.swift
public struct StoresSettings { public var settings: Settings }
@frozen public struct FrozenHost {
  public var settings = Settings()
  public init() {}
}
//--- before/Stored.swift
public struct Settings { public var a = 0; public init() {} }
//--- after/Stored.swift
public struct Settings { public var a = 0; private var b = 0; public init() {} }
//--- client/UseResilient.swift
import A
func use() -> Int { MemoryLayout<StoresSettings>.size }
//--- client/UseFrozen.swift
import A
func use() -> Int { MemoryLayout<FrozenHost>.size }
