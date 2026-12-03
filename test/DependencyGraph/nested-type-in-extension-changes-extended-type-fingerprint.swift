// In the module graph, changing a type nested in an extension must change the
// node of `Outer`, which clients of `Outer.Background` depend on. Today neither
// that node nor the module's fingerprint changes.
// XFAIL: *

// RUN: %empty-directory(%t)
// RUN: split-file %s %t
// RUN: %target-swift-frontend -emit-module -module-name A -parse-as-library \
// RUN:   -experimental-skip-non-inlinable-function-bodies-without-types \
// RUN:   -o %t/A-before.swiftmodule %t/Outer.swift %t/Background-before.swift
// RUN: %target-swift-frontend -emit-module -module-name A -parse-as-library \
// RUN:   -experimental-skip-non-inlinable-function-bodies-without-types \
// RUN:   -o %t/A-after.swiftmodule %t/Outer.swift %t/Background-after.swift
// RUN: %swift-dependency-tool --to-yaml --input-filename=%t/A-before.swiftmodule --output-filename=%t/before.yaml
// RUN: %swift-dependency-tool --to-yaml --input-filename=%t/A-after.swiftmodule --output-filename=%t/after.yaml
// RUN: cat %t/after.yaml %t/before.yaml | %FileCheck %s

// CHECK:      context: 1A5OuterV{{$}}
// CHECK-NEXT: name: ''
// CHECK-NEXT: fingerprint: [[FP:[0-9a-f]+]]
// CHECK:      # Fine-grained v0
// CHECK:      context: 1A5OuterV{{$}}
// CHECK-NEXT: name: ''
// CHECK-NOT:  [[FP]]
// CHECK:      sequenceNumber:

//--- Outer.swift
public struct Outer { public init() {} }

//--- Background-before.swift
extension Outer { public enum Background { case color(Int) } }

//--- Background-after.swift
extension Outer { public struct Background { public var color: Int } }
