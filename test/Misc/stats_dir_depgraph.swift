// Verify fine-grained dependency graph statistics emitted to -stats-output-dir
// for module graphs (.swiftmodule, with -enable-testing, -enable-private-imports,
// and neither) and per-file graphs (.swiftdeps).
//
// NOTE: The non-zero NumDepGraphFingerprintedDeclsWithSourceArc and
// NumDepGraphNonExported* counts below pin current compiler behavior
// (rdar://194598590). Update them when
// test/DependencyGraph/Fingerprints/internal-extension-has-no-source-arc.swift and
// test/DependencyGraph/Fingerprints/non-exported-extension-omitted-from-module-graph.swift
// stop XFAILing.

// DEFINE: %{emit-module} = %target-swift-frontend -emit-module -parse-as-library -experimental-skip-non-inlinable-function-bodies-without-types -print-zero-stats
// DEFINE: %{emit-deps} = %target-swift-frontend -typecheck -parse-as-library -print-zero-stats

// RUN: %empty-directory(%t)
// RUN: mkdir -p %t/mod-test %t/mod-notest %t/mod-priv %t/file

// RUN: %{emit-module} -enable-testing -module-name A -o %t/A-test.swiftmodule -stats-output-dir %t/mod-test %s
// RUN: %{emit-module} -module-name A -o %t/A-notest.swiftmodule -stats-output-dir %t/mod-notest %s
// RUN: %{emit-module} -enable-private-imports -module-name A -o %t/A-priv.swiftmodule -stats-output-dir %t/mod-priv %s
// RUN: %{emit-deps} -module-name A -primary-file %s -emit-reference-dependencies-path %t/A.swiftdeps -stats-output-dir %t/file

// RUN: %{python} %utils/process-stats-dir.py --set-csv-baseline %t/mod-test.csv %t/mod-test
// RUN: %{python} %utils/process-stats-dir.py --set-csv-baseline %t/mod-notest.csv %t/mod-notest
// RUN: %{python} %utils/process-stats-dir.py --set-csv-baseline %t/mod-priv.csv %t/mod-priv
// RUN: %{python} %utils/process-stats-dir.py --set-csv-baseline %t/file.csv %t/file

// RUN: %FileCheck -input-file %t/mod-test.csv --check-prefix=MOD-TEST %s
// RUN: %FileCheck -input-file %t/mod-notest.csv --check-prefix=MOD-NOTEST %s
// RUN: %FileCheck -input-file %t/mod-priv.csv --check-prefix=MOD-PRIV %s
// RUN: %FileCheck -input-file %t/file.csv --check-prefix=FILE %s

// MOD-TEST:   {{"AST.NumDepGraphFingerprintedDeclsWithSourceArc"	34$}}
// MOD-TEST:   {{"AST.NumDepGraphNonExportedInternalModuleDecls"	0$}}
// MOD-TEST:   {{"AST.NumDepGraphNonExportedPrivateModuleDecls"	8$}}
// MOD-TEST:   {{"AST.NumDepGraphProvidedDecls"	41$}}

// MOD-NOTEST: {{"AST.NumDepGraphFingerprintedDeclsWithSourceArc"	34$}}
// MOD-NOTEST: {{"AST.NumDepGraphNonExportedInternalModuleDecls"	8$}}
// MOD-NOTEST: {{"AST.NumDepGraphNonExportedPrivateModuleDecls"	8$}}
// MOD-NOTEST: {{"AST.NumDepGraphProvidedDecls"	41$}}

// MOD-PRIV:   {{"AST.NumDepGraphFingerprintedDeclsWithSourceArc"	34$}}
// MOD-PRIV:   {{"AST.NumDepGraphNonExportedInternalModuleDecls"	0$}}
// MOD-PRIV:   {{"AST.NumDepGraphNonExportedPrivateModuleDecls"	0$}}
// MOD-PRIV:   {{"AST.NumDepGraphProvidedDecls"	41$}}

// FILE:       {{"AST.NumDepGraphFingerprintedDeclsWithSourceArc"	34$}}
// FILE:       {{"AST.NumDepGraphNonExportedInternalModuleDecls"	0$}}
// FILE:       {{"AST.NumDepGraphNonExportedPrivateModuleDecls"	0$}}
// FILE:       {{"AST.NumDepGraphProvidedDecls"	41$}}

public protocol P {}
private protocol PrivP {}
internal protocol IntP {}

public struct Outer {
  private struct Inner {}
}

internal struct Hidden {}
extension Hidden {
  public func hiddenHelper() {}
}

public extension Int {
  func pubHelper() -> Int { self + 1 }
}

extension Int: IntP {
  private func helper() {}
}

internal extension Float {
  func intHelper() -> Float { self + 1 }
}

private extension String {
  func privHelper() -> Int { count }
  var isNonEmpty: Bool { !isEmpty }
}

extension Double: P {}
extension Double: PrivP {}

extension UInt {
  @usableFromInline internal func usableHelper() -> UInt { self + 1 }
}
