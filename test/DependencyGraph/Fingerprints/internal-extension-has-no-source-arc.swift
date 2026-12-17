// Fingerprinted `nominal` (both the type and `<type>@<fp>` extension) and
// `potentialMember` nodes for an `internal` extension of another module's type
// must not have a dependency arc from the source-file root node (node 0) in
// `.swiftmodule` (with `-enable-testing`) or `.swiftdeps`. Otherwise any
// unrelated file-scope edit invalidates every user of the extended type.
// Removing the arc is only safe together with
// extension-conformance-changes-other-module-type-fingerprint.swift.
// rdar://194598590.
// XFAIL: *

// DEFINE: %{emit-module} = %target-swift-frontend -emit-module -parse-as-library -enable-testing -experimental-skip-non-inlinable-function-bodies-without-types -print-zero-stats
// DEFINE: %{emit-deps} = %target-swift-frontend -typecheck -parse-as-library -print-zero-stats
// DEFINE: %{to-yaml} = %swift-dependency-tool --to-yaml

// RUN: %empty-directory(%t)
// RUN: split-file %s %t
// RUN: mkdir -p %t/stats-mod %t/stats-file

// RUN: %{emit-module} -module-name A -o %t/A.swiftmodule -stats-output-dir %t/stats-mod %t/A.swift
// RUN: %{emit-deps} -module-name A -primary-file %t/A.swift -emit-reference-dependencies-path %t/A.swiftdeps -stats-output-dir %t/stats-file
// RUN: %{to-yaml} --input-filename=%t/A.swiftmodule --output-filename=%t/module.yaml
// RUN: %{to-yaml} --input-filename=%t/A.swiftdeps --output-filename=%t/file.yaml
// RUN: %{python} %utils/process-stats-dir.py --set-csv-baseline %t/stats-mod.csv %t/stats-mod
// RUN: %{python} %utils/process-stats-dir.py --set-csv-baseline %t/stats-file.csv %t/stats-file

// RUN: %FileCheck --check-prefix=NO-ARC-INT %s < %t/module.yaml
// RUN: %FileCheck --check-prefix=NO-ARC-INT %s < %t/file.yaml
// RUN: %FileCheck -input-file %t/stats-mod.csv --check-prefix=STATS %s
// RUN: %FileCheck -input-file %t/stats-file.csv --check-prefix=STATS %s

// STATS: {{"AST.NumDepGraphFingerprintedDeclsWithSourceArc"	0$}}
// STATS: {{"AST.NumDepGraphProvidedDecls"	4$}}

// Partially match the next key as an implementation to ensure the key matched
// above was the interface key.
// NO-ARC-INT:      context: Si{{$}}
// NO-ARC-INT-NEXT: name: ''
// NO-ARC-INT-NEXT: fingerprint: {{[0-9a-f]+}}
// NO-ARC-INT-NEXT: sequenceNumber: {{[0-9]+}}
// NO-ARC-INT-NEXT: defsIDependUpon: [ ]
// NO-ARC-INT-NEXT: isProvides: true
// NO-ARC-INT-NEXT: - key:
// NO-ARC-INT-NEXT: kind: nominal
// NO-ARC-INT-NEXT: aspect: implementation
// NO-ARC-INT-NEXT: context: Si{{$}}

// NO-ARC-INT:      context: 'Si@[[EXT_CTX_FP:[0-9a-f]+]]'{{$}}
// NO-ARC-INT-NEXT: name: ''
// NO-ARC-INT-NEXT: fingerprint: {{[0-9a-f]+}}
// NO-ARC-INT-NEXT: sequenceNumber: {{[0-9]+}}
// NO-ARC-INT-NEXT: defsIDependUpon: [ ]
// NO-ARC-INT-NEXT: isProvides: true
// NO-ARC-INT-NEXT: - key:
// NO-ARC-INT-NEXT: kind: nominal
// NO-ARC-INT-NEXT: aspect: implementation
// NO-ARC-INT-NEXT: context: 'Si@[[EXT_CTX_FP]]'{{$}}

// NO-ARC-INT:      kind: potentialMember
// NO-ARC-INT-NEXT: aspect: interface
// NO-ARC-INT-NEXT: context: Si{{$}}
// NO-ARC-INT-NEXT: name: ''
// NO-ARC-INT-NEXT: fingerprint: {{[0-9a-f]+}}
// NO-ARC-INT-NEXT: sequenceNumber: {{[0-9]+}}
// NO-ARC-INT-NEXT: defsIDependUpon: [ ]

//--- A.swift
internal extension Int {
  func internalHelper() -> Int { self + 1 }
}
