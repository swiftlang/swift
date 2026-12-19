// Extensions that are not exposed to clients of the module must not emit
// dependency nodes into `.swiftmodule`, while client-visible extensions must
// still be emitted:
// - With `-enable-testing`, a `private` extension of `String` (`SS`) emits no
//   `SS` / `SS@<fp>` nodes, while a `public` extension of `Int` (`Si`) and an
//   `internal` extension of `Float` (`Sf`) are kept.
// - Without `-enable-testing`, an `internal` extension of `Bool` (`Sb`) emits
//   no `Sb` / `Sb@<fp>` nodes, while unmodified extensions that add a public
//   conformance (`Double`, `Sd`), a `public` member (`Float`, `Sf`), or a
//   `@usableFromInline internal` member (`UInt`, `Su`) are kept.
// Today all extensions are emitted regardless of visibility.
// rdar://194598590.
// XFAIL: *

// DEFINE: %{emit-module} = %target-swift-frontend -emit-module -parse-as-library -experimental-skip-non-inlinable-function-bodies-without-types -print-zero-stats
// DEFINE: %{to-yaml} = %swift-dependency-tool --to-yaml

// RUN: %empty-directory(%t)
// RUN: split-file %s %t
// RUN: mkdir -p %t/stats-testable %t/stats-nontestable

// RUN: %{emit-module} -enable-testing -module-name Testable -o %t/Testable.swiftmodule -stats-output-dir %t/stats-testable %t/testable.swift
// RUN: %{to-yaml} --input-filename=%t/Testable.swiftmodule --output-filename=%t/testable.yaml
// RUN: %{python} %utils/process-stats-dir.py --set-csv-baseline %t/stats-testable.csv %t/stats-testable

// RUN: %{emit-module} -module-name NonTestable -o %t/NonTestable.swiftmodule -stats-output-dir %t/stats-nontestable %t/non-testable.swift
// RUN: %{to-yaml} --input-filename=%t/NonTestable.swiftmodule --output-filename=%t/non-testable.yaml
// RUN: %{python} %utils/process-stats-dir.py --set-csv-baseline %t/stats-nontestable.csv %t/stats-nontestable

// RUN: %FileCheck --check-prefix=KEEP-PUBLIC-INT %s < %t/testable.yaml
// RUN: %FileCheck --check-prefix=KEEP-INTERNAL-FLOAT %s < %t/testable.yaml
// RUN: %FileCheck --check-prefix=KEEP-CONFORMANCE-DOUBLE %s < %t/non-testable.yaml
// RUN: %FileCheck --check-prefix=KEEP-PUBLIC-MEMBER-FLOAT %s < %t/non-testable.yaml
// RUN: %FileCheck --check-prefix=KEEP-USABLE-FROM-INLINE-UINT %s < %t/non-testable.yaml
// RUN: %FileCheck --check-prefix=NO-PRIVATE-STRING %s < %t/testable.yaml
// RUN: %FileCheck --check-prefix=NO-INTERNAL-BOOL %s < %t/non-testable.yaml
// RUN: %FileCheck -input-file %t/stats-testable.csv --check-prefix=STATS-TESTABLE %s
// RUN: %FileCheck -input-file %t/stats-nontestable.csv --check-prefix=STATS-NONTESTABLE %s

// STATS-TESTABLE:    {{"AST.NumDepGraphNonExportedInternalModuleDecls"	0$}}
// STATS-TESTABLE:    {{"AST.NumDepGraphNonExportedPrivateModuleDecls"	0$}}
// STATS-TESTABLE:    {{"AST.NumDepGraphProvidedDecls"	8$}}

// STATS-NONTESTABLE: {{"AST.NumDepGraphNonExportedInternalModuleDecls"	0$}}
// STATS-NONTESTABLE: {{"AST.NumDepGraphNonExportedPrivateModuleDecls"	0$}}
// STATS-NONTESTABLE: {{"AST.NumDepGraphProvidedDecls"	14$}}

// `Si` is `Swift.Int`, `Sf` is `Swift.Float`, `SS` is `Swift.String`,
// `Sb` is `Swift.Bool`, `Sd` is `Swift.Double`, `Su` is `Swift.UInt`.

// KEEP-PUBLIC-INT: context: Si{{$}}

// KEEP-INTERNAL-FLOAT: context: Sf{{$}}

// KEEP-CONFORMANCE-DOUBLE: context: Sd{{$}}

// KEEP-PUBLIC-MEMBER-FLOAT: context: Sf{{$}}

// KEEP-USABLE-FROM-INLINE-UINT: context: Su{{$}}

// NO-PRIVATE-STRING:     allNodes:
// NO-PRIVATE-STRING-NOT: context: SS{{$}}
// NO-PRIVATE-STRING-NOT: context: 'SS@

// NO-INTERNAL-BOOL:     allNodes:
// NO-INTERNAL-BOOL-NOT: context: Sb{{$}}
// NO-INTERNAL-BOOL-NOT: context: 'Sb@

//--- testable.swift
public extension Int {
  func publicHelper() -> Int { self + 1 }
}

internal extension Float {
  func internalHelper() -> Float { self + 1 }
}

private extension String {
  func privateHelper() -> Int { count }
}

//--- non-testable.swift
public protocol P {}

extension Double: P {}

extension Float {
  public func publicMember() -> Float { self + 1 }
}

extension UInt {
  @usableFromInline internal func usableHelper() -> UInt { self + 1 }
}

internal extension Bool {
  func internalHelper() -> Bool { !self }
}
