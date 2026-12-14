// In the module graph and in the graph of the file, an edit at file scope must
// not change the fingerprint of a type in the same file, or of `String`, which
// the module extends.
// rdar://188355949, rdar://71597463.

// RUN: %empty-directory(%t)
// RUN: split-file %s %t
// RUN: %target-swift-frontend -emit-module -module-name A -parse-as-library \
// RUN:   -experimental-skip-non-inlinable-function-bodies-without-types \
// RUN:   -o %t/A-before.swiftmodule %t/Types-before.swift %t/Ext.swift
// RUN: %target-swift-frontend -emit-module -module-name A -parse-as-library \
// RUN:   -experimental-skip-non-inlinable-function-bodies-without-types \
// RUN:   -o %t/A-after.swiftmodule %t/Types-after.swift %t/Ext.swift
// RUN: %target-swift-frontend -typecheck -module-name A -primary-file %t/Types-before.swift \
// RUN:   -emit-reference-dependencies-path %t/Types-before.swiftdeps
// RUN: %target-swift-frontend -typecheck -module-name A -primary-file %t/Types-after.swift \
// RUN:   -emit-reference-dependencies-path %t/Types-after.swiftdeps
// RUN: %swift-dependency-tool --to-yaml --input-filename=%t/A-before.swiftmodule --output-filename=%t/module-before.yaml
// RUN: %swift-dependency-tool --to-yaml --input-filename=%t/A-after.swiftmodule --output-filename=%t/module-after.yaml
// RUN: %swift-dependency-tool --to-yaml --input-filename=%t/Types-before.swiftdeps --output-filename=%t/file-before.yaml
// RUN: %swift-dependency-tool --to-yaml --input-filename=%t/Types-after.swiftdeps --output-filename=%t/file-after.yaml
// RUN: cat %t/module-before.yaml %t/module-after.yaml | %FileCheck --check-prefix=WORKSPACE %s
// RUN: cat %t/module-before.yaml %t/module-after.yaml | %FileCheck --check-prefix=STRING %s
// RUN: cat %t/file-before.yaml %t/file-after.yaml | %FileCheck --check-prefix=WORKSPACE %s

// `SS` is `String`. `{{$}}` skips the extension's own node, `SS@<fingerprint>`.

// WORKSPACE:      context: 1A9WorkspaceV{{$}}
// WORKSPACE-NEXT: name: ''
// WORKSPACE-NEXT: fingerprint: [[FP:[0-9a-f]+]]
// WORKSPACE:      # Fine-grained v0
// WORKSPACE:      context: 1A9WorkspaceV{{$}}
// WORKSPACE-NEXT: name: ''
// WORKSPACE-NEXT: fingerprint: [[FP]]{{$}}

// STRING:      context: SS{{$}}
// STRING-NEXT: name: ''
// STRING-NEXT: fingerprint: [[FP:[0-9a-f]+]]
// STRING:      # Fine-grained v0
// STRING:      context: SS{{$}}
// STRING-NEXT: name: ''
// STRING-NEXT: fingerprint: [[FP]]{{$}}

//--- Types-before.swift
public struct Workspace { public var name = "w"; public init() {} }

//--- Types-after.swift
public struct Workspace { public var name = "w"; public init() {} }
struct Later {}
private func probe() -> Int { 2 }

//--- Ext.swift
extension String { public var aLength: Int { utf8.count } }
