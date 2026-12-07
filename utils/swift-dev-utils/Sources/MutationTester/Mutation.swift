//===--- Mutation.swift - A single source code mutation -------------------===//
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

/// The kinds of bugs which the mutation tester can introduce.
public enum MutationKind: String, CaseIterable, Codable, Sendable {
  /// `if c {` -> `if !(c) {`, also for `guard`, `while`, `repeat-while` and `?:`.
  case negateCondition = "negate-condition"

  /// `!x` -> `x`
  case removeNegation = "remove-negation"

  /// `true` -> `false` and vice versa.
  case flipBooleanLiteral = "flip-boolean"

  /// For example `<` -> `<=`, `==` -> `!=`, `&&` -> `||`, `+` -> `-`.
  case replaceBinaryOperator = "replace-operator"

  /// For example `0` -> `1`, `1` -> `0`, `n` -> `n + 1`.
  case changeIntegerLiteral = "change-integer"

  /// Removes a statement which only consists of a function call, e.g. `context.erase(instruction: i)`.
  case removeCall = "remove-call"

  /// Rotates the labels of payload-less cases in a switch statement, e.g.
  /// ```
  ///   switch x {          switch x {
  ///   case .a: f()   ->   case .b: f()
  ///   case .b: g()        case .c: g()
  ///   case .c: h()        case .a: h()
  ///   }                   }
  /// ```
  case rotateSwitchCases = "rotate-switch-cases"
}

/// A mutation replaces a syntax node (the "target") of a source file with a new text.
///
/// In the instrumented source file, the mutation is conditionally enabled with the
/// `-mutation-test=<id>` compiler option, see `Instrumenter`.
public struct Mutation: Codable, Sendable, Hashable {
  /// The unique (across all mutated files) identifier of the mutation. It's the value which
  /// enables the mutation with the `-mutation-test` option. Always > 0.
  public var id: Int

  /// The absolute path of the mutated source file.
  public let file: String

  public let kind: MutationKind

  /// The UTF-8 byte range of the target node in the original source.
  public let utf8Range: Range<Int>

  /// The original text in `utf8Range`.
  public let original: String

  /// The text which replaces `original`. Empty for `removeCall`.
  public let replacement: String

  /// A description of the mutation, if `original` and `replacement` are not suitable for this.
  public let details: String?

  /// The source location of the mutation. This is not necessarily the start of the target node,
  /// e.g. for binary operators it's the location of the operator.
  public let line: Int
  public let column: Int

  public init(id: Int = 0, file: String, kind: MutationKind, utf8Range: Range<Int>,
              original: String, replacement: String, details: String? = nil, line: Int, column: Int) {
    self.id = id
    self.file = file
    self.kind = kind
    self.utf8Range = utf8Range
    self.original = original
    self.replacement = replacement
    self.details = details
    self.line = line
    self.column = column
  }

  /// A short, human readable description of the mutation.
  public var summary: String {
    if let details {
      return details
    }
    switch kind {
    case .removeCall:
      return "remove `\(abbreviated(original))`"
    default:
      return "replace `\(abbreviated(original))` with `\(abbreviated(replacement))`"
    }
  }

  /// Returns the source code with (only) this mutation applied.
  public func apply(to source: String) -> String {
    var bytes = Array(source.utf8)
    bytes.replaceSubrange(utf8Range, with: Array(replacement.utf8))
    return String(decoding: bytes, as: UTF8.self)
  }
}

func abbreviated(_ text: String, maxLength: Int = 60) -> String {
  let singleLine = text.split(whereSeparator: \.isNewline)
                       .map { $0.trimmingCharacters(in: [" ", "\t"]) }
                       .joined(separator: " ")
  if singleLine.count <= maxLength {
    return singleLine
  }
  return String(singleLine.prefix(maxLength)) + "…"
}

extension StringProtocol {
  func trimmingCharacters(in chars: Set<Character>) -> String {
    var s = Substring(self)
    while let f = s.first, chars.contains(f) { s = s.dropFirst() }
    while let l = s.last, chars.contains(l) { s = s.dropLast() }
    return String(s)
  }
}
