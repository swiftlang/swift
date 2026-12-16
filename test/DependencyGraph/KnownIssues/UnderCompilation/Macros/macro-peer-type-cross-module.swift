// Changing a nested type synthesized by a peer macro inside `Outer` must
// recompile clients using `Outer.Generated`. Today `DeclFinder` skips
// auxiliary peer decls inside nominals and the edit does not rotate `Node 0`,
// so `client-Use` skips (rdar://195095264).
// REQUIRES: swift_swift_parser
// XFAIL: *

// RUN: %empty-directory(%t)
// RUN: split-file %s %t
// RUN: %host-build-swift -emit-library -no-toolchain-stdlib-rpath \
// RUN:   -o %t/%target-library-name(PeerTypeMacros) \
// RUN:   -module-name=PeerTypeMacros %t/Plugin.swift

// RUN: %emit-module-deps -module-name A \
// RUN:   -load-plugin-library %t/%target-library-name(PeerTypeMacros) \
// RUN:   -o %t/before/A.swiftmodule %t/Macros.swift %t/Factory.swift \
// RUN:   %t/before/Outer.swift
// RUN: %emit-module-deps -module-name A \
// RUN:   -load-plugin-library %t/%target-library-name(PeerTypeMacros) \
// RUN:   -o %t/after/A.swiftmodule %t/Macros.swift %t/Factory.swift \
// RUN:   %t/after/Outer.swift
// RUN: %compile-deps -module-name B -I %t/before \
// RUN:   -load-plugin-library %t/%target-library-name(PeerTypeMacros) \
// RUN:   -primary-file %t/client/Use.swift \
// RUN:   -emit-reference-dependencies-path %t/client-Use.swiftdeps
// RUN: %invalidated-files \
// RUN:   --edit %t/before/A.swiftmodule %t/after/A.swiftmodule \
// RUN:   --users %t/client-Use.swiftdeps | %FileCheck --check-prefix=CROSS %s

// Ensure growing peer-macro `Outer.Generated` recompiles a client user.
// CROSS: {{^}}client-Use: recompile

//--- Plugin.swift
import SwiftSyntax
import SwiftSyntaxMacros

public struct GenStructMacro: PeerMacro {
  public static func expansion(
    of node: AttributeSyntax,
    providingPeersOf declaration: some DeclSyntaxProtocol,
    in context: some MacroExpansionContext
  ) throws -> [DeclSyntax] {
    let extra = node.description.contains("true") ? "private var b = 0" : ""
    return ["public struct Generated { public var a = 0; \(raw: extra) }"]
  }
}
//--- Macros.swift
@attached(peer, names: named(Generated))
public macro GenStruct(_ extra: Bool) =
  #externalMacro(module: "PeerTypeMacros", type: "GenStructMacro")
//--- before/Outer.swift
public struct Outer { @GenStruct(false) public func anchor() {} }
//--- after/Outer.swift
public struct Outer { @GenStruct(true) public func anchor() {} }
//--- Factory.swift
public func makeG() -> Outer.Generated { Outer.Generated() }
//--- client/Use.swift
import A
func use() -> Int { MemoryLayout.size(ofValue: makeG()) }
