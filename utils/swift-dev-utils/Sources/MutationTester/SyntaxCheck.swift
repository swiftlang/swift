//===--- SyntaxCheck.swift - Find syntax errors ---------------------------===//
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

import SwiftParser
import SwiftParserDiagnostics
import SwiftDiagnostics
import SwiftSyntax

/// A syntax error in a source file.
public struct SyntaxError: Sendable {
  public let utf8Offset: Int
  public let message: String
}

/// Returns all syntax errors in `source`.
public func syntaxErrors(in source: String) -> [SyntaxError] {
  let tree = Parser.parse(source: source)
  guard tree.hasError else {
    return []
  }
  return ParseDiagnosticsGenerator.diagnostics(for: tree).map {
    SyntaxError(utf8Offset: $0.position.utf8Offset, message: $0.message)
  }
}
