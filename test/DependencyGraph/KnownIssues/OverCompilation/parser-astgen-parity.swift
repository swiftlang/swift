// C++ parser and `ParserASTGen` must emit identical fingerprints for the same
// unchanged source so downstream clients do not over-compile when a module or
// file switches parsers. Today the C++ parser hashes some tokens twice (e.g.
// those it skips while looking ahead for a declaration), so the source file
// interface hashes differ (rdar://195095019). The C++ runs disable
// `ParserASTGen` so they stay C++ under `--param swift_parser_astgen`.
// REQUIRES: swift_feature_ParserASTGen
// REQUIRES: swift_swift_parser
// XFAIL: *

// RUN: %empty-directory(%t)
// RUN: split-file %s %t

// Cross-module (consumer `client-Use` keeps identical flags):
// RUN: %emit-module-deps -module-name A \
// RUN:   -disable-experimental-feature ParserASTGen \
// RUN:   -o %t/cpp/A.swiftmodule %t/Corpus.swift
// RUN: %emit-module-deps -module-name A \
// RUN:   -enable-experimental-feature ParserASTGen \
// RUN:   -o %t/astgen/A.swiftmodule %t/Corpus.swift
// RUN: %compile-deps -module-name B -I %t/cpp \
// RUN:   -primary-file %t/client/Use.swift \
// RUN:   -emit-reference-dependencies-path %t/client-Use.swiftdeps
// RUN: %invalidated-files \
// RUN:   --edit %t/cpp/A.swiftmodule %t/astgen/A.swiftmodule \
// RUN:   --users %t/client-Use.swiftdeps | %FileCheck --check-prefix=CROSS %s

// Intra-module:
// RUN: %compile-deps -module-name A \
// RUN:   -disable-experimental-feature ParserASTGen \
// RUN:   -primary-file %t/Corpus.swift %t/Use.swift \
// RUN:   -emit-reference-dependencies-path %t/Corpus-cpp.swiftdeps
// RUN: %compile-deps -module-name A \
// RUN:   -enable-experimental-feature ParserASTGen \
// RUN:   -primary-file %t/Corpus.swift %t/Use.swift \
// RUN:   -emit-reference-dependencies-path %t/Corpus-astgen.swiftdeps
// RUN: %compile-deps -module-name A -primary-file %t/Use.swift \
// RUN:   %t/Corpus.swift -emit-reference-dependencies-path %t/Use.swiftdeps
// RUN: %invalidated-files \
// RUN:   --edit %t/Corpus-cpp.swiftdeps %t/Corpus-astgen.swiftdeps \
// RUN:   --users %t/Use.swiftdeps | %FileCheck --check-prefix=INTRA %s

// Ensure switching module `A` to ASTGen on unchanged source skips `client-Use`.
// CROSS: {{^}}client-Use: skip
// Ensure switching C++ to ASTGen on unchanged source skips `Use.swift`.
// INTRA: {{^}}Use: skip

//--- Corpus.swift
public struct S { public var a = 1; public func f() -> Int { 2 } }
public let g = { if true { return 1 } else { return 2 } }()
//--- Use.swift
func use(_ s: S) -> Int { s.a + g }
//--- client/Use.swift
import A
func use(_ s: S) -> Int { s.a + g }
