// Editing a freestanding `#genDecl()` argument inside `struct Outer` passes
// without `Node 0` via `nominal(Outer)`'s body fingerprint; editing an
// `@attached(extension, conformances: P)` argument on `Host` relies on
// `Node 0` today, guarding `Node 0` arc removal on macro-attributed types.
// REQUIRES: swift_swift_parser

// RUN: %empty-directory(%t)
// RUN: split-file %s %t

// RUN: %host-build-swift -swift-version 5 -emit-library \
// RUN:   -no-toolchain-stdlib-rpath \
// RUN:   -o %t/%target-library-name(Ws1Macros) \
// RUN:   -module-name Ws1Macros %t/Plugin.swift

// RUN: %emit-module-deps \
// RUN:   -load-plugin-library %t/%target-library-name(Ws1Macros) \
// RUN:   -module-name A -o %t/before-module/A.swiftmodule \
// RUN:   %t/Macros.swift %t/Edit-before.swift
// RUN: %emit-module-deps \
// RUN:   -load-plugin-library %t/%target-library-name(Ws1Macros) \
// RUN:   -module-name A -o %t/after-module/A.swiftmodule \
// RUN:   %t/Macros.swift %t/Edit-after.swift
// RUN: %compile-deps \
// RUN:   -load-plugin-library %t/%target-library-name(Ws1Macros) \
// RUN:   -module-name B -I %t/before-module \
// RUN:   -primary-file %t/client-Free.swift \
// RUN:   -emit-reference-dependencies-path %t/client-Free.swiftdeps
// RUN: %compile-deps \
// RUN:   -load-plugin-library %t/%target-library-name(Ws1Macros) \
// RUN:   -module-name B -I %t/before-module \
// RUN:   -primary-file %t/client-Conf.swift \
// RUN:   -emit-reference-dependencies-path %t/client-Conf.swiftdeps
// RUN: %invalidated-files \
// RUN:   --edit %t/before-module/A.swiftmodule %t/after-module/A.swiftmodule \
// RUN:   --users %t/client-Free.swiftdeps %t/client-Conf.swiftdeps \
// RUN:   | %FileCheck --check-prefix=CROSS %s

// Ensure editing `#genDecl(...)` inside `Outer` recompiles `client-Free`.
// CROSS: {{^}}client-Free: recompile
// Ensure editing `@AddConf(...)` conformance macro recompiles `client-Conf`.
// CROSS: {{^}}client-Conf: recompile

//--- Plugin.swift
import SwiftSyntax
import SwiftSyntaxMacros

public struct GenDeclMacro: DeclarationMacro {
  public static func expansion(
    of node: some FreestandingMacroExpansionSyntax,
    in context: some MacroExpansionContext
  ) throws -> [DeclSyntax] {
    let small = node.arguments.first?.expression.trimmedDescription == "true"
    return [small ? "public struct FreeGen { public var a: Int8 = 1 }"
                  : "public struct FreeGen { public var a: Int = 1 }"]
  }
}

public struct AddConfMacro: ExtensionMacro {
  public static func expansion(
    of node: AttributeSyntax,
    attachedTo declaration: some DeclGroupSyntax,
    providingExtensionsOf type: some TypeSyntaxProtocol,
    conformingTo protocols: [TypeSyntax],
    in context: some MacroExpansionContext
  ) throws -> [ExtensionDeclSyntax] {
    guard let args = node.arguments?.as(LabeledExprListSyntax.self),
          args.first?.expression.trimmedDescription == "true" else { return [] }
    return [try ExtensionDeclSyntax("extension \(type.trimmed): P {}")]
  }
}
//--- Macros.swift
@freestanding(declaration, names: named(FreeGen))
public macro genDecl(_ small: Bool) =
  #externalMacro(module: "Ws1Macros", type: "GenDeclMacro")
@attached(extension, conformances: P)
public macro AddConf(_ enabled: Bool) =
  #externalMacro(module: "Ws1Macros", type: "AddConfMacro")
public protocol P {}
//--- Edit-before.swift
public struct Outer { #genDecl(false) }
@AddConf(false) public struct Host {}
//--- Edit-after.swift
public struct Outer { #genDecl(true) }
@AddConf(true) public struct Host {}
//--- client-Free.swift
import A
public func use() -> Int { MemoryLayout<Outer.FreeGen>.size }
//--- client-Conf.swift
import A
func pick(_ x: Any) -> Int { 0 }
func pick<T: P>(_ x: T) -> Int { 1 }
public func use(_ h: Host) -> Int { pick(h) }
