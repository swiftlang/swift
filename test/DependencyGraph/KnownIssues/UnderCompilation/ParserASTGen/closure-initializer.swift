// Under `ParserASTGen`, changing the inferred type of a public global
// initialized by a closure with control flow must recompile its users. Today
// ASTGen skips `CodeBlockSyntax` inside initializer closures, so even `Node 0`
// stays unchanged and users skip (rdar://195095019).
// REQUIRES: swift_feature_ParserASTGen
// REQUIRES: swift_swift_parser
// XFAIL: *

// RUN: %empty-directory(%t)
// RUN: split-file %s %t

// Cross-module:
// RUN: %emit-module-deps -module-name A \
// RUN:   -enable-experimental-feature ParserASTGen \
// RUN:   -o %t/before/A.swiftmodule %t/before/Global.swift
// RUN: %emit-module-deps -module-name A \
// RUN:   -enable-experimental-feature ParserASTGen \
// RUN:   -o %t/after/A.swiftmodule %t/after/Global.swift
// RUN: %compile-deps -module-name B -I %t/before \
// RUN:   -enable-experimental-feature ParserASTGen \
// RUN:   -primary-file %t/client/Use.swift \
// RUN:   -emit-reference-dependencies-path %t/client-Use.swiftdeps
// RUN: %invalidated-files \
// RUN:   --edit %t/before/A.swiftmodule %t/after/A.swiftmodule \
// RUN:   --users %t/client-Use.swiftdeps | %FileCheck --check-prefix=CROSS %s

// Intra-module:
// RUN: %compile-deps -module-name A \
// RUN:   -enable-experimental-feature ParserASTGen \
// RUN:   -primary-file %t/before/Global.swift %t/Use.swift \
// RUN:   -emit-reference-dependencies-path %t/Global-before.swiftdeps
// RUN: %compile-deps -module-name A \
// RUN:   -enable-experimental-feature ParserASTGen \
// RUN:   -primary-file %t/after/Global.swift %t/Use.swift \
// RUN:   -emit-reference-dependencies-path %t/Global-after.swiftdeps
// RUN: %compile-deps -module-name A \
// RUN:   -enable-experimental-feature ParserASTGen \
// RUN:   -primary-file %t/Use.swift %t/before/Global.swift \
// RUN:   -emit-reference-dependencies-path %t/Use.swiftdeps
// RUN: %invalidated-files \
// RUN:   --edit %t/Global-before.swiftdeps %t/Global-after.swiftdeps \
// RUN:   --users %t/Use.swiftdeps | %FileCheck --check-prefix=INTRA %s

// Ensure editing `gv`'s closure under ASTGen recompiles a client reader.
// CROSS: {{^}}client-Use: recompile
// Ensure editing `gv`'s closure under ASTGen recompiles an intra reader.
// INTRA: {{^}}Use: recompile

//--- before/Global.swift
public let gv = { if true { return Int(1) } else { return Int(2) } }()
//--- after/Global.swift
public let gv = { if true { return Int8(1) } else { return Int8(2) } }()
//--- Use.swift
func use() -> Int { MemoryLayout.size(ofValue: gv) }
//--- client/Use.swift
import A
func use() -> Int { MemoryLayout.size(ofValue: gv) }
