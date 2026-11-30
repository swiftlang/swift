//===--- PassFinder.swift - Find the source files of a pass ---------------===//
//
// This source file is part of the Swift.org open source project
//
// Copyright (c) 2026 Apple Inc. and the Swift project authors
// Licensed under Apache License v2.0 with Runtime Library Exception
//
// See https://swift.org/LICENSE.txt for license information
// See https://swift.org/CONTRIBUTORS.txt for the list of Swift project authors
//
//===----------------------------------------------------------------------===//

public import SwiftSyntax
import SwiftParser

/// Finds pass registrations like
/// ```
///   let copySinking = FunctionPass(name: "copy-sinking") { ... }
/// ```
public final class PassRegistrationFinder: SyntaxVisitor {
  static let passTypes: Set<String> = ["FunctionPass", "ModulePass"]

  private var passNames: [String] = []

  private init() {
    super.init(viewMode: .sourceAccurate)
  }

  /// Returns the names of all passes which are registered in `source`.
  public static func passNames(in source: String) -> [String] {
    let finder = PassRegistrationFinder()
    finder.walk(Parser.parse(source: source))
    return finder.passNames
  }

  public override func visit(_ node: FunctionCallExprSyntax) -> SyntaxVisitorContinueKind {
    guard let callee = node.calleeName, Self.passTypes.contains(callee),
          let nameArg = node.arguments.first(where: { $0.label?.text == "name" }),
          let literal = nameArg.expression.as(StringLiteralExprSyntax.self),
          let name = literal.representedLiteralValue else {
      return .visitChildren
    }
    passNames.append(name)
    return .visitChildren
  }
}
