// A conformance added via an extension of another module's type changes the
// extended type's `nominal` and `potentialMember` fingerprints in both the
// `.swiftmodule` and the `.swiftdeps`. Similar to
// extension-conformance-changes-extended-type-fingerprint.swift, except the
// extended type in this test (Int) is not owned by the extending module.
// Today this test fails because adding `extension Int: P {}`
// leaves those fingerprints unchanged; once the node-0 arc is removed,
// incremental builds would miss the new conformance unless those fingerprints
// change.
// rdar://194598590.
// XFAIL: *

// DEFINE: %{emit-module} = %target-swift-frontend -emit-module -parse-as-library -enable-testing -experimental-skip-non-inlinable-function-bodies-without-types
// DEFINE: %{emit-deps} = %target-swift-frontend -typecheck -parse-as-library
// DEFINE: %{to-yaml} = %swift-dependency-tool --to-yaml

// RUN: %empty-directory(%t)
// RUN: split-file %s %t

// RUN: %{emit-module} -module-name A -o %t/before.swiftmodule %t/before.swift
// RUN: %{emit-deps} -module-name A -primary-file %t/before.swift -emit-reference-dependencies-path %t/before.swiftdeps
// RUN: %{to-yaml} --input-filename=%t/before.swiftmodule --output-filename=%t/module-before.yaml
// RUN: %{to-yaml} --input-filename=%t/before.swiftdeps --output-filename=%t/file-before.yaml

// RUN: %{emit-module} -module-name A -o %t/after.swiftmodule %t/after.swift
// RUN: %{emit-deps} -module-name A -primary-file %t/after.swift -emit-reference-dependencies-path %t/after.swiftdeps
// RUN: %{to-yaml} --input-filename=%t/after.swiftmodule --output-filename=%t/module-after.yaml
// RUN: %{to-yaml} --input-filename=%t/after.swiftdeps --output-filename=%t/file-after.yaml

// RUN: cat %t/module-after.yaml %t/module-before.yaml | %FileCheck %s
// RUN: cat %t/file-after.yaml %t/file-before.yaml | %FileCheck %s

// CHECK:      context: Si{{$}}
// CHECK-NEXT: name: ''
// CHECK-NEXT: fingerprint: [[NOMINAL_FP:[0-9a-f]+]]
// CHECK-NEXT: sequenceNumber: {{[0-9]+}}
// CHECK-NEXT: defsIDependUpon: [{{.*}}]
// CHECK-NEXT: isProvides: true
// CHECK-NEXT: - key:
// CHECK-NEXT: kind: nominal
// CHECK-NEXT: aspect: implementation
// CHECK-NEXT: context: Si{{$}}
// CHECK:      kind: potentialMember
// CHECK-NEXT: aspect: interface
// CHECK-NEXT: context: Si{{$}}
// CHECK-NEXT: name: ''
// CHECK-NEXT: fingerprint: [[PM_FP:[0-9a-f]+]]
// CHECK:      # Fine-grained v0
// CHECK:      context: Si{{$}}
// CHECK-NEXT: name: ''
// CHECK-NEXT: fingerprint:
// CHECK-NOT:  [[NOMINAL_FP]]
// CHECK-NEXT: sequenceNumber: {{[0-9]+}}
// CHECK-NEXT: defsIDependUpon: [{{.*}}]
// CHECK-NEXT: isProvides: true
// CHECK-NEXT: - key:
// CHECK-NEXT: kind: nominal
// CHECK-NEXT: aspect: implementation
// CHECK-NEXT: context: Si{{$}}
// CHECK:      kind: potentialMember
// CHECK-NEXT: aspect: interface
// CHECK-NEXT: context: Si{{$}}
// CHECK-NEXT: name: ''
// CHECK-NEXT: fingerprint:
// CHECK-NOT:  [[PM_FP]]
// CHECK-NEXT: sequenceNumber: {{[0-9]+}}

//--- before.swift
public protocol P {}

internal extension Int {
  func internalHelper() -> Int { self + 1 }
}

//--- after.swift
public protocol P {}

internal extension Int {
  func internalHelper() -> Int { self + 1 }
}

extension Int: P {}
