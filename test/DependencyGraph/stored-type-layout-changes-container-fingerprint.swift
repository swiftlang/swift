// In the module graph, a type's fingerprint must change when the layout of a
// type that it stores, or of its superclass, changes: a new stored property, a
// private one, an enum case, a property wrapper's storage, or a superclass's
// stored property, method, or overridden method's type, which changes a
// subclass's layout or vtable. A new method in a stored struct must not change
// it, because the struct's layout stays the same.
// rdar://178535430.
// XFAIL: *

// DEFINE: %{args} = -emit-module -module-name A -parse-as-library \
// DEFINE:   -experimental-skip-non-inlinable-function-bodies-without-types

// RUN: %empty-directory(%t)
// RUN: split-file %s %t

// RUN: %target-swift-frontend %{args} -o %t/method-before.swiftmodule %t/method-before.swift
// RUN: %target-swift-frontend %{args} -o %t/method-after.swiftmodule %t/method-after.swift
// RUN: %swift-dependency-tool --to-yaml --input-filename=%t/method-before.swiftmodule --output-filename=%t/method-before.yaml
// RUN: %swift-dependency-tool --to-yaml --input-filename=%t/method-after.swiftmodule --output-filename=%t/method-after.yaml
// RUN: cat %t/method-before.yaml %t/method-after.yaml | %FileCheck --check-prefix=SAME -DTYPE=1A14StoresSettingsV %s

// RUN: %target-swift-frontend %{args} -o %t/property-before.swiftmodule %t/property-before.swift
// RUN: %target-swift-frontend %{args} -o %t/property-after.swiftmodule %t/property-after.swift
// RUN: %swift-dependency-tool --to-yaml --input-filename=%t/property-before.swiftmodule --output-filename=%t/property-before.yaml
// RUN: %swift-dependency-tool --to-yaml --input-filename=%t/property-after.swiftmodule --output-filename=%t/property-after.yaml
// RUN: cat %t/property-after.yaml %t/property-before.yaml | %FileCheck --check-prefix=CHANGED -DTYPE=1A14StoresSettingsV %s

// RUN: %target-swift-frontend %{args} -o %t/private-property-before.swiftmodule %t/private-property-before.swift
// RUN: %target-swift-frontend %{args} -o %t/private-property-after.swiftmodule %t/private-property-after.swift
// RUN: %swift-dependency-tool --to-yaml --input-filename=%t/private-property-before.swiftmodule --output-filename=%t/private-property-before.yaml
// RUN: %swift-dependency-tool --to-yaml --input-filename=%t/private-property-after.swiftmodule --output-filename=%t/private-property-after.yaml
// RUN: cat %t/private-property-after.yaml %t/private-property-before.yaml | %FileCheck --check-prefix=CHANGED -DTYPE=1A14StoresSettingsV %s

// RUN: %target-swift-frontend %{args} -o %t/enum-case-before.swiftmodule %t/enum-case-before.swift
// RUN: %target-swift-frontend %{args} -o %t/enum-case-after.swiftmodule %t/enum-case-after.swift
// RUN: %swift-dependency-tool --to-yaml --input-filename=%t/enum-case-before.swiftmodule --output-filename=%t/enum-case-before.yaml
// RUN: %swift-dependency-tool --to-yaml --input-filename=%t/enum-case-after.swiftmodule --output-filename=%t/enum-case-after.yaml
// RUN: cat %t/enum-case-after.yaml %t/enum-case-before.yaml | %FileCheck --check-prefix=CHANGED -DTYPE=1A10StoresModeV %s

// RUN: %target-swift-frontend %{args} -o %t/wrapper-storage-before.swiftmodule %t/wrapper-storage-before.swift
// RUN: %target-swift-frontend %{args} -o %t/wrapper-storage-after.swiftmodule %t/wrapper-storage-after.swift
// RUN: %swift-dependency-tool --to-yaml --input-filename=%t/wrapper-storage-before.swiftmodule --output-filename=%t/wrapper-storage-before.yaml
// RUN: %swift-dependency-tool --to-yaml --input-filename=%t/wrapper-storage-after.swiftmodule --output-filename=%t/wrapper-storage-after.yaml
// RUN: cat %t/wrapper-storage-after.yaml %t/wrapper-storage-before.yaml | %FileCheck --check-prefix=CHANGED -DTYPE=1A13StoresWrapperV %s

// RUN: %target-swift-frontend %{args} -o %t/superclass-property-before.swiftmodule %t/superclass-property-before.swift
// RUN: %target-swift-frontend %{args} -o %t/superclass-property-after.swiftmodule %t/superclass-property-after.swift
// RUN: %swift-dependency-tool --to-yaml --input-filename=%t/superclass-property-before.swiftmodule --output-filename=%t/superclass-property-before.yaml
// RUN: %swift-dependency-tool --to-yaml --input-filename=%t/superclass-property-after.swiftmodule --output-filename=%t/superclass-property-after.yaml
// RUN: cat %t/superclass-property-after.yaml %t/superclass-property-before.yaml | %FileCheck --check-prefix=CHANGED -DTYPE=1A3SubC %s

// RUN: %target-swift-frontend %{args} -o %t/superclass-method-before.swiftmodule %t/superclass-method-before.swift
// RUN: %target-swift-frontend %{args} -o %t/superclass-method-after.swiftmodule %t/superclass-method-after.swift
// RUN: %swift-dependency-tool --to-yaml --input-filename=%t/superclass-method-before.swiftmodule --output-filename=%t/superclass-method-before.yaml
// RUN: %swift-dependency-tool --to-yaml --input-filename=%t/superclass-method-after.swiftmodule --output-filename=%t/superclass-method-after.yaml
// RUN: cat %t/superclass-method-after.yaml %t/superclass-method-before.yaml | %FileCheck --check-prefix=CHANGED -DTYPE=1A3SubC %s

// RUN: %target-swift-frontend %{args} -o %t/override-vtable-entry-before.swiftmodule %t/override-vtable-entry-before.swift
// RUN: %target-swift-frontend %{args} -o %t/override-vtable-entry-after.swiftmodule %t/override-vtable-entry-after.swift
// RUN: %swift-dependency-tool --to-yaml --input-filename=%t/override-vtable-entry-before.swiftmodule --output-filename=%t/override-vtable-entry-before.yaml
// RUN: %swift-dependency-tool --to-yaml --input-filename=%t/override-vtable-entry-after.swiftmodule --output-filename=%t/override-vtable-entry-after.yaml
// RUN: cat %t/override-vtable-entry-after.yaml %t/override-vtable-entry-before.yaml | %FileCheck --check-prefix=CHANGED -DTYPE=1A3SubC %s

// The new graph comes first, so a `CHANGED` check also requires its fingerprint.

// SAME:      context: [[TYPE]]{{$}}
// SAME-NEXT: name: ''
// SAME-NEXT: fingerprint: [[FP:[0-9a-f]+]]
// SAME:      # Fine-grained v0
// SAME:      context: [[TYPE]]{{$}}
// SAME-NEXT: name: ''
// SAME-NEXT: fingerprint: [[FP]]{{$}}

// CHANGED:      context: [[TYPE]]{{$}}
// CHANGED-NEXT: name: ''
// CHANGED-NEXT: fingerprint: [[FP:[0-9a-f]+]]
// CHANGED:      # Fine-grained v0
// CHANGED:      context: [[TYPE]]{{$}}
// CHANGED-NEXT: name: ''
// CHANGED-NOT:  [[FP]]
// CHANGED:      sequenceNumber:

//--- method-before.swift
public struct Settings { public var a = 0; public init() {} }
public struct StoresSettings { public var settings = Settings(); public init() {} }

//--- method-after.swift
public struct Settings { public var a = 0; public init() {}; public func describe() -> String { "" } }
public struct StoresSettings { public var settings = Settings(); public init() {} }

//--- property-before.swift
public struct Settings { public var a = 0; public init() {} }
public struct StoresSettings { public var settings = Settings(); public init() {} }

//--- property-after.swift
public struct Settings { public var a = 0; public var b = 0; public init() {} }
public struct StoresSettings { public var settings = Settings(); public init() {} }

//--- private-property-before.swift
public struct Settings { public var a = 0; public init() {} }
public struct StoresSettings { public var settings = Settings(); public init() {} }

//--- private-property-after.swift
public struct Settings { public var a = 0; private var b = 0; public init() {} }
public struct StoresSettings { public var settings = Settings(); public init() {} }

//--- enum-case-before.swift
public enum Mode { case a(Int) }
public struct StoresMode { public var mode: Mode = .a(0); public init() {} }

//--- enum-case-after.swift
public enum Mode { case a(Int), b(Int, Int) }
public struct StoresMode { public var mode: Mode = .a(0); public init() {} }

//--- wrapper-storage-before.swift
@propertyWrapper public struct Wrapper {
  public var wrappedValue: Int
  public init(wrappedValue: Int) { self.wrappedValue = wrappedValue }
}
public struct StoresWrapper { @Wrapper public var x: Int = 0; public init() {} }

//--- wrapper-storage-after.swift
@propertyWrapper public struct Wrapper {
  public var wrappedValue: Int
  public var extra = 0
  public init(wrappedValue: Int) { self.wrappedValue = wrappedValue }
}
public struct StoresWrapper { @Wrapper public var x: Int = 0; public init() {} }

//--- superclass-property-before.swift
open class Base { public init() {} }
open class Sub: Base { public override init() {} }

//--- superclass-property-after.swift
open class Base { public var extra = 0; public init() {} }
open class Sub: Base { public override init() {} }

//--- superclass-method-before.swift
open class Base { public init() {} }
open class Sub: Base { public override init() {} }

//--- superclass-method-after.swift
open class Base { public init() {}; open func added() {} }
open class Sub: Base { public override init() {} }

//--- override-vtable-entry-before.swift
open class Base { public init() {}; open func f() -> Int? { nil } }
open class Sub: Base { public override init() {}; open override func f() -> Int { 0 } }

//--- override-vtable-entry-after.swift
open class Base { public init() {}; open func f() -> Int { 0 } }
open class Sub: Base { public override init() {}; open override func f() -> Int { 0 } }
