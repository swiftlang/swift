// Under `ParserASTGen`, adding a stored property to `Settings` must recompile
// its users inside and across modules. Today `generateFingerprint(declGroup:)`
// skips `MemberBlockSyntax` children and emits a constant empty body hash
// (rdar://195095019).
// REQUIRES: swift_feature_ParserASTGen
// REQUIRES: swift_swift_parser
// XFAIL: *

// RUN: %empty-directory(%t)
// RUN: split-file %s %t

// Cross-module:
// RUN: %emit-module-deps -module-name A \
// RUN:   -enable-experimental-feature ParserASTGen \
// RUN:   -o %t/before/A.swiftmodule %t/before/Settings.swift
// RUN: %emit-module-deps -module-name A \
// RUN:   -enable-experimental-feature ParserASTGen \
// RUN:   -o %t/after/A.swiftmodule %t/after/Settings.swift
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
// RUN:   -primary-file %t/before/Settings.swift %t/Use.swift \
// RUN:   -emit-reference-dependencies-path %t/Settings-before.swiftdeps
// RUN: %compile-deps -module-name A \
// RUN:   -enable-experimental-feature ParserASTGen \
// RUN:   -primary-file %t/after/Settings.swift %t/Use.swift \
// RUN:   -emit-reference-dependencies-path %t/Settings-after.swiftdeps
// RUN: %compile-deps -module-name A \
// RUN:   -enable-experimental-feature ParserASTGen \
// RUN:   -primary-file %t/Use.swift %t/before/Settings.swift \
// RUN:   -emit-reference-dependencies-path %t/Use.swiftdeps
// RUN: %invalidated-files \
// RUN:   --edit %t/Settings-before.swiftdeps %t/Settings-after.swiftdeps \
// RUN:   --users %t/Use.swiftdeps | %FileCheck --check-prefix=INTRA %s

// Ensure growing `Settings` under ASTGen recompiles a cross-module user.
// CROSS: {{^}}client-Use: recompile
// Ensure growing `Settings` under ASTGen recompiles an intra-module user.
// INTRA: {{^}}Use: recompile

//--- before/Settings.swift
public struct Settings { public var a = 0 }
//--- after/Settings.swift
public struct Settings { public var a = 0; private var b = 0 }
//--- Use.swift
func use() -> Int { MemoryLayout<Settings>.size }
//--- client/Use.swift
import A
func use() -> Int { MemoryLayout<Settings>.size }
