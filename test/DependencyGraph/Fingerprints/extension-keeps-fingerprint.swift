// An unrelated file-scope edit should not change the `nominal`, `<type>@<fp>`,
// or `potentialMember` fingerprints of an `internal` extension of another
// module's type in `.swiftmodule` (with `-enable-testing`) or `.swiftdeps`.
// rdar://194598590.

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

// RUN: cat %t/module-before.yaml %t/module-after.yaml | %FileCheck --check-prefix=SAME-INT %s
// RUN: cat %t/file-before.yaml %t/file-after.yaml | %FileCheck --check-prefix=SAME-INT %s

// FIXME: Once internal-extension-has-no-source-arc.swift passes, tighten
// `defsIDependUpon: [{{.*}}]` below to `defsIDependUpon: [ ]`.

// SAME-INT:      context: Si{{$}}
// SAME-INT-NEXT: name: ''
// SAME-INT-NEXT: fingerprint: [[INT_FP:[0-9a-f]+]]
// SAME-INT-NEXT: sequenceNumber: {{[0-9]+}}
// SAME-INT-NEXT: defsIDependUpon: [{{.*}}]
// SAME-INT-NEXT: isProvides: true
// SAME-INT-NEXT: - key:
// SAME-INT-NEXT: kind: nominal
// SAME-INT-NEXT: aspect: implementation
// SAME-INT-NEXT: context: Si{{$}}
// SAME-INT:      context: 'Si@[[EXT_CTX_FP:[0-9a-f]+]]'{{$}}
// SAME-INT-NEXT: name: ''
// SAME-INT-NEXT: fingerprint: [[EXT_FP:[0-9a-f]+]]
// SAME-INT-NEXT: sequenceNumber: {{[0-9]+}}
// SAME-INT-NEXT: defsIDependUpon: [{{.*}}]
// SAME-INT-NEXT: isProvides: true
// SAME-INT-NEXT: - key:
// SAME-INT-NEXT: kind: nominal
// SAME-INT-NEXT: aspect: implementation
// SAME-INT-NEXT: context: 'Si@[[EXT_CTX_FP]]'{{$}}
// SAME-INT:      kind: potentialMember
// SAME-INT-NEXT: aspect: interface
// SAME-INT-NEXT: context: Si{{$}}
// SAME-INT-NEXT: name: ''
// SAME-INT-NEXT: fingerprint: [[PM_FP:[0-9a-f]+]]
// SAME-INT:      # Fine-grained v0
// SAME-INT:      context: Si{{$}}
// SAME-INT-NEXT: name: ''
// SAME-INT-NEXT: fingerprint: [[INT_FP]]{{$}}
// SAME-INT-NEXT: sequenceNumber: {{[0-9]+}}
// SAME-INT-NEXT: defsIDependUpon: [{{.*}}]
// SAME-INT-NEXT: isProvides: true
// SAME-INT-NEXT: - key:
// SAME-INT-NEXT: kind: nominal
// SAME-INT-NEXT: aspect: implementation
// SAME-INT-NEXT: context: Si{{$}}
// SAME-INT:      context: 'Si@[[EXT_CTX_FP]]'{{$}}
// SAME-INT-NEXT: name: ''
// SAME-INT-NEXT: fingerprint: [[EXT_FP]]{{$}}
// SAME-INT-NEXT: sequenceNumber: {{[0-9]+}}
// SAME-INT-NEXT: defsIDependUpon: [{{.*}}]
// SAME-INT-NEXT: isProvides: true
// SAME-INT-NEXT: - key:
// SAME-INT-NEXT: kind: nominal
// SAME-INT-NEXT: aspect: implementation
// SAME-INT-NEXT: context: 'Si@[[EXT_CTX_FP]]'{{$}}
// SAME-INT:      kind: potentialMember
// SAME-INT-NEXT: aspect: interface
// SAME-INT-NEXT: context: Si{{$}}
// SAME-INT-NEXT: name: ''
// SAME-INT-NEXT: fingerprint: [[PM_FP]]{{$}}

//--- before.swift
internal extension Int {
  func internalHelper() -> Int { self + 1 }
}

//--- after.swift
internal let unrelated = 1
private let unrelatedPrivate = 2

internal extension Int {
  func internalHelper() -> Int { self + 1 }
}
