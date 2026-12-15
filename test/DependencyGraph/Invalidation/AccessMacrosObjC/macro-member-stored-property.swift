// Changing an `@attached(member)` attribute on `Host` synthesizes a stored
// property, so users must recompile. Today the attribute sits outside `{ ... }`
// and relies on `Node 0`; guards removing `Node 0` arcs to nominals.
// REQUIRES: swift_swift_parser

// RUN: %empty-directory(%t)
// RUN: split-file %s %t
// RUN: %host-build-swift -emit-library -no-toolchain-stdlib-rpath \
// RUN:   -o %t/%target-library-name(MemberFieldMacros) \
// RUN:   -module-name=MemberFieldMacros %t/Plugin.swift

// Cross-module:
// RUN: %emit-module-deps -module-name A \
// RUN:   -load-plugin-library %t/%target-library-name(MemberFieldMacros) \
// RUN:   -o %t/before/A.swiftmodule %t/Macros.swift %t/before/Host.swift
// RUN: %emit-module-deps -module-name A \
// RUN:   -load-plugin-library %t/%target-library-name(MemberFieldMacros) \
// RUN:   -o %t/after/A.swiftmodule %t/Macros.swift %t/after/Host.swift
// RUN: %compile-deps -module-name B -I %t/before \
// RUN:   -load-plugin-library %t/%target-library-name(MemberFieldMacros) \
// RUN:   -primary-file %t/client/Use.swift \
// RUN:   -emit-reference-dependencies-path %t/client-Use.swiftdeps
// RUN: %invalidated-files \
// RUN:   --edit %t/before/A.swiftmodule %t/after/A.swiftmodule \
// RUN:   --users %t/client-Use.swiftdeps | %FileCheck --check-prefix=CROSS %s

// Intra-module:
// RUN: %compile-deps -module-name A \
// RUN:   -load-plugin-library %t/%target-library-name(MemberFieldMacros) \
// RUN:   -primary-file %t/before/Host.swift %t/Macros.swift %t/Use.swift \
// RUN:   -emit-reference-dependencies-path %t/Host-before.swiftdeps
// RUN: %compile-deps -module-name A \
// RUN:   -load-plugin-library %t/%target-library-name(MemberFieldMacros) \
// RUN:   -primary-file %t/after/Host.swift %t/Macros.swift %t/Use.swift \
// RUN:   -emit-reference-dependencies-path %t/Host-after.swiftdeps
// RUN: %compile-deps -module-name A \
// RUN:   -load-plugin-library %t/%target-library-name(MemberFieldMacros) \
// RUN:   -primary-file %t/Use.swift %t/Macros.swift %t/before/Host.swift \
// RUN:   -emit-reference-dependencies-path %t/Use.swiftdeps
// RUN: %invalidated-files \
// RUN:   --edit %t/Host-before.swiftdeps %t/Host-after.swiftdeps \
// RUN:   --users %t/Use.swiftdeps | %FileCheck --check-prefix=INTRA %s

// Ensure changing `@AddFields` on `Host` recompiles a cross-module user.
// CROSS: {{^}}client-Use: recompile
// Ensure changing `@AddFields` on `Host` recompiles an intra-module user.
// INTRA: {{^}}Use: recompile

//--- Plugin.swift
import SwiftSyntax
import SwiftSyntaxMacros

public struct AddFieldsMacro: MemberMacro {
  public static func expansion(
    of node: AttributeSyntax,
    providingMembersOf declaration: some DeclGroupSyntax,
    conformingTo protocols: [TypeSyntax],
    in context: some MacroExpansionContext
  ) throws -> [DeclSyntax] {
    node.description.contains("true") ? ["private var extra = 0"] : []
  }
}
//--- Macros.swift
@attached(member, names: named(extra))
public macro AddFields(_ enabled: Bool) =
  #externalMacro(module: "MemberFieldMacros", type: "AddFieldsMacro")
//--- before/Host.swift
@AddFields(false)
public struct Host { public var a = 0 }
//--- after/Host.swift
@AddFields(true)
public struct Host { public var a = 0 }
//--- Use.swift
func use() -> Int { MemoryLayout<Host>.size }
//--- client/Use.swift
import A
func use() -> Int { MemoryLayout<Host>.size }
