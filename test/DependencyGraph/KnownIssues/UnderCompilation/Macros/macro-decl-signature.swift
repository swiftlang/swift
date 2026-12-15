// Editing a macro declaration's signature must recompile files that expand it.
// Today `DeclFinder::topValues` omits `MacroDecl`, so no node is provided for
// `MyMac` and clients skip recompiling (rdar://195095264).
// REQUIRES: swift_swift_parser
// XFAIL: *

// RUN: %empty-directory(%t)
// RUN: split-file %s %t
// RUN: %host-build-swift -emit-library -no-toolchain-stdlib-rpath \
// RUN:   -o %t/%target-library-name(TestMacros) -module-name=TestMacros \
// RUN:   %t/Plugin.swift

// Cross-module:
// RUN: %emit-module-deps -module-name A \
// RUN:   -load-plugin-library %t/%target-library-name(TestMacros) \
// RUN:   -o %t/before/A.swiftmodule %t/before/Macros.swift
// RUN: %emit-module-deps -module-name A \
// RUN:   -load-plugin-library %t/%target-library-name(TestMacros) \
// RUN:   -o %t/after/A.swiftmodule %t/after/Macros.swift
// RUN: %compile-deps -module-name B -I %t/before \
// RUN:   -load-plugin-library %t/%target-library-name(TestMacros) \
// RUN:   -primary-file %t/client/Use.swift \
// RUN:   -emit-reference-dependencies-path %t/client-Use.swiftdeps
// RUN: %invalidated-files \
// RUN:   --edit %t/before/A.swiftmodule %t/after/A.swiftmodule \
// RUN:   --users %t/client-Use.swiftdeps | %FileCheck --check-prefix=CROSS %s

// Intra-module:
// RUN: %compile-deps -module-name A \
// RUN:   -load-plugin-library %t/%target-library-name(TestMacros) \
// RUN:   -primary-file %t/before/Macros.swift %t/Use.swift \
// RUN:   -emit-reference-dependencies-path %t/Macros-before.swiftdeps
// RUN: %compile-deps -module-name A \
// RUN:   -load-plugin-library %t/%target-library-name(TestMacros) \
// RUN:   -primary-file %t/after/Macros.swift %t/Use.swift \
// RUN:   -emit-reference-dependencies-path %t/Macros-after.swiftdeps
// RUN: %compile-deps -module-name A \
// RUN:   -load-plugin-library %t/%target-library-name(TestMacros) \
// RUN:   -primary-file %t/Use.swift %t/before/Macros.swift \
// RUN:   -emit-reference-dependencies-path %t/Use.swiftdeps
// RUN: %invalidated-files \
// RUN:   --edit %t/Macros-before.swiftdeps %t/Macros-after.swiftdeps \
// RUN:   --users %t/Use.swiftdeps | %FileCheck --check-prefix=INTRA %s

// Ensure changing `#MyMac()`'s return type recompiles a cross-module caller.
// CROSS: {{^}}client-Use: recompile
// Ensure changing `#MyMac()`'s return type recompiles an intra-module caller.
// INTRA: {{^}}Use: recompile

//--- Plugin.swift
import SwiftSyntax
import SwiftSyntaxMacros

public struct ConstMacro: ExpressionMacro {
  public static func expansion(
    of node: some FreestandingMacroExpansionSyntax,
    in context: some MacroExpansionContext
  ) -> ExprSyntax { "0" }
}
//--- before/Macros.swift
@freestanding(expression)
public macro MyMac() -> Int =
  #externalMacro(module: "TestMacros", type: "ConstMacro")
//--- after/Macros.swift
@freestanding(expression)
public macro MyMac() -> Int8 =
  #externalMacro(module: "TestMacros", type: "ConstMacro")
//--- Use.swift
func use() -> Int { MemoryLayout.size(ofValue: #MyMac()) }
//--- client/Use.swift
import A
func use() -> Int { MemoryLayout.size(ofValue: #MyMac()) }
