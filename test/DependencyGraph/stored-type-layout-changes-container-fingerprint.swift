// In the module graph, a struct's fingerprint must change when the layout of
// a type that it stores changes: a new stored property, a new private one, or
// a new enum case. A new method must not change it, because the layout stays
// the same.
// rdar://178535430.
// XFAIL: *

// RUN: %empty-directory(%t)
// RUN: split-file %s %t

// RUN: %target-swift-frontend -emit-module -module-name A -parse-as-library \
// RUN:   -experimental-skip-non-inlinable-function-bodies-without-types \
// RUN:   -o %t/A-before.swiftmodule %t/Containers.swift %t/Stored-before.swift
// RUN: %swift-dependency-tool --to-yaml --input-filename=%t/A-before.swiftmodule --output-filename=%t/before.yaml

// RUN: %target-swift-frontend -emit-module -module-name A -parse-as-library \
// RUN:   -experimental-skip-non-inlinable-function-bodies-without-types \
// RUN:   -o %t/A-method.swiftmodule %t/Containers.swift %t/Stored-method.swift
// RUN: %swift-dependency-tool --to-yaml --input-filename=%t/A-method.swiftmodule --output-filename=%t/method.yaml
// RUN: cat %t/before.yaml %t/method.yaml | %FileCheck --check-prefix=SAME -DTYPE=1A14StoresSettingsV %s

// RUN: %target-swift-frontend -emit-module -module-name A -parse-as-library \
// RUN:   -experimental-skip-non-inlinable-function-bodies-without-types \
// RUN:   -o %t/A-property.swiftmodule %t/Containers.swift %t/Stored-property.swift
// RUN: %swift-dependency-tool --to-yaml --input-filename=%t/A-property.swiftmodule --output-filename=%t/property.yaml
// RUN: cat %t/property.yaml %t/before.yaml | %FileCheck --check-prefix=CHANGED -DTYPE=1A14StoresSettingsV %s

// RUN: %target-swift-frontend -emit-module -module-name A -parse-as-library \
// RUN:   -experimental-skip-non-inlinable-function-bodies-without-types \
// RUN:   -o %t/A-private-property.swiftmodule %t/Containers.swift %t/Stored-private-property.swift
// RUN: %swift-dependency-tool --to-yaml --input-filename=%t/A-private-property.swiftmodule --output-filename=%t/private-property.yaml
// RUN: cat %t/private-property.yaml %t/before.yaml | %FileCheck --check-prefix=CHANGED -DTYPE=1A14StoresSettingsV %s

// RUN: %target-swift-frontend -emit-module -module-name A -parse-as-library \
// RUN:   -experimental-skip-non-inlinable-function-bodies-without-types \
// RUN:   -o %t/A-enum-case.swiftmodule %t/Containers.swift %t/Stored-enum-case.swift
// RUN: %swift-dependency-tool --to-yaml --input-filename=%t/A-enum-case.swiftmodule --output-filename=%t/enum-case.yaml
// RUN: cat %t/enum-case.yaml %t/before.yaml | %FileCheck --check-prefix=CHANGED -DTYPE=1A10StoresModeV %s

// For `CHANGED`, the new graph comes first, so the check also requires its
// fingerprint.

// CHANGED:      context: [[TYPE]]{{$}}
// CHANGED-NEXT: name: ''
// CHANGED-NEXT: fingerprint: [[FP:[0-9a-f]+]]
// CHANGED:      # Fine-grained v0
// CHANGED:      context: [[TYPE]]{{$}}
// CHANGED-NEXT: name: ''
// CHANGED-NOT:  [[FP]]
// CHANGED:      sequenceNumber:

// SAME:      context: [[TYPE]]{{$}}
// SAME-NEXT: name: ''
// SAME-NEXT: fingerprint: [[FP:[0-9a-f]+]]
// SAME:      # Fine-grained v0
// SAME:      context: [[TYPE]]{{$}}
// SAME-NEXT: name: ''
// SAME-NEXT: fingerprint: [[FP]]{{$}}

//--- Containers.swift
public struct StoresSettings { public var settings = Settings(); public init() {} }
public struct StoresMode { public var mode: Mode = .a(0); public init() {} }

//--- Stored-before.swift
public struct Settings { public var a = 0; public init() {} }
public enum Mode { case a(Int) }

//--- Stored-method.swift
public struct Settings { public var a = 0; public init() {}; public func describe() -> String { "" } }
public enum Mode { case a(Int) }

//--- Stored-property.swift
public struct Settings { public var a = 0; public var b = 0; public init() {} }
public enum Mode { case a(Int) }

//--- Stored-private-property.swift
public struct Settings { public var a = 0; private var b = 0; public init() {} }
public enum Mode { case a(Int) }

//--- Stored-enum-case.swift
public struct Settings { public var a = 0; public init() {} }
public enum Mode { case a(Int), b(Int, Int) }
