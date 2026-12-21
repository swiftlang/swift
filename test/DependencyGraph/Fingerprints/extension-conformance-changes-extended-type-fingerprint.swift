// A new conformance in an extension must change the extended type's node, in
// both graphs. Today that node keeps the type's own fingerprint, so only the
// arc catches the edit, and removing the arc would miss it.
// XFAIL: *

// RUN: %empty-directory(%t)
// RUN: split-file %s %t
// RUN: %target-swift-frontend -emit-module -module-name A -parse-as-library \
// RUN:   -experimental-skip-non-inlinable-function-bodies-without-types \
// RUN:   -o %t/A-before.swiftmodule %t/before.swift
// RUN: %target-swift-frontend -emit-module -module-name A -parse-as-library \
// RUN:   -experimental-skip-non-inlinable-function-bodies-without-types \
// RUN:   -o %t/A-after.swiftmodule %t/after.swift
// RUN: %target-swift-frontend -typecheck -module-name A -primary-file %t/before.swift \
// RUN:   -emit-reference-dependencies-path %t/before.swiftdeps
// RUN: %target-swift-frontend -typecheck -module-name A -primary-file %t/after.swift \
// RUN:   -emit-reference-dependencies-path %t/after.swiftdeps
// RUN: %swift-dependency-tool --to-yaml --input-filename=%t/A-before.swiftmodule --output-filename=%t/module-before.yaml
// RUN: %swift-dependency-tool --to-yaml --input-filename=%t/A-after.swiftmodule --output-filename=%t/module-after.yaml
// RUN: %swift-dependency-tool --to-yaml --input-filename=%t/before.swiftdeps --output-filename=%t/file-before.yaml
// RUN: %swift-dependency-tool --to-yaml --input-filename=%t/after.swiftdeps --output-filename=%t/file-after.yaml
// RUN: cat %t/module-after.yaml %t/module-before.yaml | %FileCheck %s
// RUN: cat %t/file-after.yaml %t/file-before.yaml | %FileCheck %s

// CHECK:      context: 1A9WorkspaceV{{$}}
// CHECK-NEXT: name: ''
// CHECK-NEXT: fingerprint: [[FP:[0-9a-f]+]]
// CHECK:      # Fine-grained v0
// CHECK:      context: 1A9WorkspaceV{{$}}
// CHECK-NEXT: name: ''
// CHECK-NOT:  [[FP]]
// CHECK:      sequenceNumber:

//--- before.swift
public protocol P {}
public struct Workspace { public init() {} }

//--- after.swift
public protocol P {}
public struct Workspace { public init() {} }
extension Workspace: P {}
