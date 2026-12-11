// With -enable-fingerprint-only-invalidation, a declaration with a complete
// fingerprint must not have an arc from the source-file node, in the module
// graph and in the graph of each file. A declaration without one must keep the
// arc. Without the flag, every declaration has it, so any edit at file scope
// invalidates every type in the file or module, and `String` if the module
// extends it.
// rdar://188355949, rdar://71597463.

// RUN: %empty-directory(%t)
// RUN: split-file %s %t
// RUN: %target-swift-frontend -emit-module -module-name A -parse-as-library \
// RUN:   -enable-fingerprint-only-invalidation \
// RUN:   -experimental-skip-non-inlinable-function-bodies-without-types \
// RUN:   -o %t/A.swiftmodule %t/Types.swift %t/Edit.swift
// RUN: %swift-dependency-tool --to-yaml --input-filename=%t/A.swiftmodule --output-filename=%t/A.yaml
// RUN: %FileCheck --check-prefix=WORKSPACE-TOPLEVEL %s < %t/A.yaml
// RUN: %FileCheck --check-prefix=WORKSPACE-NOMINAL %s < %t/A.yaml
// RUN: %FileCheck --check-prefix=WORKSPACE-MEMBERS %s < %t/A.yaml
// RUN: %FileCheck --check-prefix=UNRELATED %s < %t/A.yaml

// `String` gets a module of its own. In `A`, its nodes would come first, and
// the checks that start at `kind:` would match them instead.
// RUN: %target-swift-frontend -emit-module -module-name A -parse-as-library \
// RUN:   -enable-fingerprint-only-invalidation \
// RUN:   -experimental-skip-non-inlinable-function-bodies-without-types \
// RUN:   -o %t/A-ext.swiftmodule %t/Ext.swift %t/Edit.swift
// RUN: %swift-dependency-tool --to-yaml --input-filename=%t/A-ext.swiftmodule --output-filename=%t/Ext.yaml
// RUN: %FileCheck --check-prefix=STRING %s < %t/Ext.yaml

// The same checks on the graph of each file.
// RUN: %target-swift-frontend -typecheck -module-name A -enable-fingerprint-only-invalidation -primary-file %t/Types.swift %t/Edit.swift \
// RUN:   -emit-reference-dependencies-path %t/Types.swiftdeps
// RUN: %target-swift-frontend -typecheck -module-name A -enable-fingerprint-only-invalidation %t/Types.swift -primary-file %t/Edit.swift \
// RUN:   -emit-reference-dependencies-path %t/Edit.swiftdeps
// RUN: %target-swift-frontend -typecheck -module-name A -enable-fingerprint-only-invalidation -primary-file %t/Ext.swift \
// RUN:   -emit-reference-dependencies-path %t/Ext.swiftdeps
// RUN: %swift-dependency-tool --to-yaml --input-filename=%t/Types.swiftdeps --output-filename=%t/Types-file.yaml
// RUN: %swift-dependency-tool --to-yaml --input-filename=%t/Edit.swiftdeps --output-filename=%t/Edit-file.yaml
// RUN: %swift-dependency-tool --to-yaml --input-filename=%t/Ext.swiftdeps --output-filename=%t/Ext-file.yaml
// RUN: %FileCheck --check-prefix=WORKSPACE-TOPLEVEL %s < %t/Types-file.yaml
// RUN: %FileCheck --check-prefix=WORKSPACE-NOMINAL %s < %t/Types-file.yaml
// RUN: %FileCheck --check-prefix=WORKSPACE-MEMBERS %s < %t/Types-file.yaml
// RUN: %FileCheck --check-prefix=UNRELATED %s < %t/Edit-file.yaml
// RUN: %FileCheck --check-prefix=STRING %s < %t/Ext-file.yaml

// Node 0 is the source-file node, so `defsIDependUpon: [ 0 ]` is the arc.

// WORKSPACE-TOPLEVEL:      name: Workspace
// WORKSPACE-TOPLEVEL-NEXT: fingerprint: {{[0-9a-f]+}}
// WORKSPACE-TOPLEVEL-NEXT: sequenceNumber: {{[0-9]+}}
// WORKSPACE-TOPLEVEL-NEXT: defsIDependUpon: [ ]

// WORKSPACE-NOMINAL:      kind: nominal
// WORKSPACE-NOMINAL-NEXT: aspect: interface
// WORKSPACE-NOMINAL-NEXT: context: 1A9WorkspaceV
// WORKSPACE-NOMINAL-NEXT: name: ''
// WORKSPACE-NOMINAL-NEXT: fingerprint: {{[0-9a-f]+}}
// WORKSPACE-NOMINAL-NEXT: sequenceNumber: {{[0-9]+}}
// WORKSPACE-NOMINAL-NEXT: defsIDependUpon: [ ]

// WORKSPACE-MEMBERS:      kind: potentialMember
// WORKSPACE-MEMBERS-NEXT: aspect: interface
// WORKSPACE-MEMBERS-NEXT: context: 1A9WorkspaceV
// WORKSPACE-MEMBERS-NEXT: name: ''
// WORKSPACE-MEMBERS-NEXT: fingerprint: {{[0-9a-f]+}}
// WORKSPACE-MEMBERS-NEXT: sequenceNumber: {{[0-9]+}}
// WORKSPACE-MEMBERS-NEXT: defsIDependUpon: [ ]

// A global variable has no fingerprint, so `sequenceNumber` follows the name.
// UNRELATED:      name: unrelated
// UNRELATED-NEXT: sequenceNumber: {{[0-9]+}}
// UNRELATED-NEXT: defsIDependUpon: [ 0 ]

// `SS` is `String`. `{{$}}` skips the extension's own node, `SS@<fingerprint>`.
// STRING:      context: SS{{$}}
// STRING-NEXT: name: ''
// STRING-NEXT: fingerprint: {{[0-9a-f]+}}
// STRING-NEXT: sequenceNumber: {{[0-9]+}}
// STRING-NEXT: defsIDependUpon: [ ]

//--- Types.swift
public struct Workspace { public var name = "w"; public init() {} }

//--- Ext.swift
extension String { public var aLength: Int { utf8.count } }

//--- Edit.swift
var unrelated = 0
