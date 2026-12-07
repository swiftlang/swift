// A member macro attached to an enum may add 'case' elements. The expansion
// has no enclosing enum in its syntax tree, but it belongs to the enum the
// macro is attached to. (Found by building OrOther from the Swift Package
// Index.)

// REQUIRES: swift_swift_parser
// REQUIRES: swift_feature_ParserASTGen

// RUN: %empty-directory(%t)
// RUN: split-file --leading-lines %s %t

// RUN: %host-build-swift -emit-library -o %t/%target-library-name(MacroPlugin) -module-name=MacroPlugin %t/MacroPlugin.swift -g -no-toolchain-stdlib-rpath

// RUN: %target-swift-frontend -typecheck -verify -load-plugin-library %t/%target-library-name(MacroPlugin) -module-name TestModule %t/TestModule.swift
// RUN: %target-swift-frontend -typecheck -verify -load-plugin-library %t/%target-library-name(MacroPlugin) -module-name TestModule %t/TestModule.swift -enable-experimental-feature ParserASTGen

//--- MacroPlugin.swift
import SwiftSyntax
import SwiftSyntaxMacros

public struct AddOtherCaseMacro: MemberMacro {
  public static func expansion(
    of node: AttributeSyntax,
    providingMembersOf declaration: some DeclGroupSyntax,
    conformingTo protocols: [TypeSyntax],
    in context: some MacroExpansionContext
  ) throws -> [DeclSyntax] {
    return ["case other(String)"]
  }
}

//--- TestModule.swift
@attached(member, names: named(other))
macro AddOtherCase() = #externalMacro(module: "MacroPlugin", type: "AddOtherCaseMacro")

@AddOtherCase
enum Color {
  case red
}

func use(_ color: Color) -> String {
  switch color {
  case .red: return "red"
  case .other(let name): return name
  }
}
