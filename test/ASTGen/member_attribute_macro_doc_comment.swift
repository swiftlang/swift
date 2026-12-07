// A member attribute macro whose expansion carries the member's doc comment
// in front of the attribute it adds. The comment is in the expansion's buffer,
// so it must not become the declaration's doc comment: writing the
// .swiftsourceinfo used to assert that the comment's location was in the
// declaration's file.

// REQUIRES: swift_swift_parser
// REQUIRES: swift_feature_ParserASTGen

// RUN: %empty-directory(%t)
// RUN: split-file --leading-lines %s %t

// RUN: %host-build-swift -emit-library -o %t/%target-library-name(MacroPlugin) -module-name=MacroPlugin %t/MacroPlugin.swift -g -no-toolchain-stdlib-rpath

// RUN: %target-swift-frontend -emit-module -load-plugin-library %t/%target-library-name(MacroPlugin) -module-name TestModule %t/TestModule.swift -emit-module-path %t/cpp/TestModule.swiftmodule -emit-module-source-info-path %t/cpp/TestModule.swiftsourceinfo
// RUN: %target-swift-frontend -emit-module -load-plugin-library %t/%target-library-name(MacroPlugin) -module-name TestModule %t/TestModule.swift -emit-module-path %t/astgen/TestModule.swiftmodule -emit-module-source-info-path %t/astgen/TestModule.swiftsourceinfo -enable-experimental-feature ParserASTGen

//--- MacroPlugin.swift
import SwiftSyntax
import SwiftSyntaxMacros

/// Adds an attribute to each stored property, repeating the property's leading
/// trivia -- including its doc comment -- in front of the attribute.
public struct AnnotatePropertiesMacro: MemberAttributeMacro {
  public static func expansion(
    of node: AttributeSyntax,
    attachedTo declaration: some DeclGroupSyntax,
    providingAttributesFor member: some DeclSyntaxProtocol,
    in context: some MacroExpansionContext
  ) throws -> [AttributeSyntax] {
    guard member.is(VariableDeclSyntax.self) else {
      return []
    }
    let attribute: AttributeSyntax = "@available(macOS, introduced: 10.0)"
    return [attribute.with(\.leadingTrivia, member.leadingTrivia)]
  }
}

//--- TestModule.swift
@attached(memberAttribute)
public macro AnnotateProperties() = #externalMacro(module: "MacroPlugin", type: "AnnotatePropertiesMacro")

@AnnotateProperties
public class Item {
  /// The item's name.
  public var name: String

  public init(name: String) {
    self.name = name
  }
}
