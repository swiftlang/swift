// In the graph of a file that extends a type from another file, the type's
// fingerprint must not depend on whether that other file is also a primary
// file in the same job. Otherwise a build without edits rebuilds its users.

// RUN: %empty-directory(%t)
// RUN: split-file %s %t
// RUN: cd %t
// RUN: %target-swift-frontend -typecheck -module-name A -primary-file Type.swift \
// RUN:   -primary-file Ext.swift -supplementary-output-file-map map.yaml
// RUN: %target-swift-frontend -typecheck -module-name A Type.swift -primary-file Ext.swift \
// RUN:   -emit-reference-dependencies-path Ext-alone.swiftdeps
// RUN: %swift-dependency-tool --to-yaml --input-filename=Ext-batch.swiftdeps --output-filename=batch.yaml
// RUN: %swift-dependency-tool --to-yaml --input-filename=Ext-alone.swiftdeps --output-filename=alone.yaml
// RUN: cat batch.yaml alone.yaml | %FileCheck %s

// `1A1SV` is `S`.
// CHECK:      context: 1A1SV{{$}}
// CHECK-NEXT: name: ''
// CHECK-NEXT: fingerprint: [[FP:[0-9a-f]+]]
// CHECK:      # Fine-grained v0
// CHECK:      context: 1A1SV{{$}}
// CHECK-NEXT: name: ''
// CHECK-NEXT: fingerprint: [[FP]]{{$}}

//--- Type.swift
public struct S { public init() {} }

//--- Ext.swift
extension S { public func f() {} }

//--- map.yaml
"Type.swift": { swift-dependencies: "Type-batch.swiftdeps" }
"Ext.swift": { swift-dependencies: "Ext-batch.swiftdeps" }
