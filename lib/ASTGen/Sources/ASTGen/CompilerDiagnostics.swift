//===--- CompilerDiagnostics.swift ----------------------------------------===//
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
//
// Support for emitting the compiler's own diagnostics -- the ones declared in
// the `Diagnostics*.def` files and emitted from C++ as `diag::some_diagnostic`
// -- from ASTGen.
//
// Prefer these to `ASTGenDiagnostic`, which describes a diagnostic with an
// ad-hoc string. A diagnostic declared in a `.def` file participates in
// diagnostic groups, education notes, and `-Wwarning`/`@diagnose` group
// behavior control, and it has exactly one definition shared with the C++
// parser rather than a copy that can drift from it. `ASTGenDiagnostic` remains
// appropriate for reporting internal ASTGen inconsistencies, which have no
// counterpart in the C++ compiler.
//
// The per-diagnostic entry points are generated into `DiagnosticsParse.swift`
// from `include/swift/AST/DiagnosticsParse.def`; see
// `tools/swift-def-to-swift-converter`.
//
//===----------------------------------------------------------------------===//

import ASTBridging
import BasicBridging
@_spi(RawSyntax) import SwiftSyntax

/// An argument to a compiler diagnostic.
///
/// Arguments are held in their Swift form until the diagnostic is emitted,
/// because a `DiagnosticArgument` holding a string does not own its storage;
/// see `ASTGenVisitor.diagnose(_:at:highlight:fixIts:)` for how long that
/// storage needs to live.
enum CompilerDiagnosticArgument {
  case string(String)
  case identifier(Identifier)
  case integer(Int)
  case unsigned(UInt)
  case boolean(Bool)
  case staticSpelling(BridgedStaticSpelling)
  case declAttribute(BridgedDeclAttribute)

  /// Bridge this argument, using `bridgeText` to get storage for a string's
  /// UTF-8 that outlives the emission of the diagnostic.
  fileprivate func bridged(
    bridgeText: (String) -> BridgedStringRef
  ) -> BridgedDiagnosticArgument {
    switch self {
    case .string(let value):
      return BridgedDiagnosticArgument(bridgeText(value))
    case .identifier(let value):
      return BridgedDiagnosticArgument(value)
    case .integer(let value):
      return BridgedDiagnosticArgument(value)
    case .unsigned(let value):
      return .unsigned(UInt32(truncatingIfNeeded: value))
    case .boolean(let value):
      // The diagnostic engine has no dedicated boolean argument kind; a
      // diagnostic declared as taking `bool` is formatted through the integer
      // path, which is what `%select` expects.
      return BridgedDiagnosticArgument(value ? 1 : 0)
    case .staticSpelling(let value):
      return .staticSpelling(value)
    case .declAttribute(let value):
      return .declAttribute(value)
    }
  }
}

/// A diagnostic declared in one of the compiler's `Diagnostics*.def` files,
/// together with the arguments it was declared to take.
///
/// Construct one using the generated static members, whose names match the
/// diagnostic IDs used from C++:
///
///     self.diagnose(.expectedExpr, at: node)
///     self.diagnose(.attrExpectedRparen(attrName, false), at: node.rightParen)
struct CompilerDiagnostic {
  let id: swift.DiagID
  let arguments: [CompilerDiagnosticArgument]

  /// If nonzero, the diagnostic is only a warning in language modes before this
  /// major version, like `InFlightDiagnostic::warnUntilLanguageMode`.
  var warnUntilMajor: Int = 0

  init(_ id: swift.DiagID, _ arguments: [CompilerDiagnosticArgument] = []) {
    self.id = id
    self.arguments = arguments
  }

  /// This diagnostic, as a warning until the given language mode.
  func warnUntilLanguageMode(_ major: Int) -> Self {
    var copy = self
    copy.warnUntilMajor = major
    return copy
  }

  /// The language mode before which this diagnostic is only a warning, if any.
  var bridgedWarnUntilLanguageMode: BridgedLanguageMode {
    switch warnUntilMajor {
    case 0: return .none
    case 4: return .v4
    case 5: return .v5
    case 6: return .v6
    default: fatalError("unknown major language mode \(warnUntilMajor)")
    }
  }
}

/// A fix-it attached to a compiler diagnostic, replacing the source text of
/// `range` with `replacement`.
struct CompilerDiagnosticFixIt {
  let range: CharSourceRange
  let replacement: String

  init(replace range: CharSourceRange, with replacement: String) {
    self.range = range
    self.replacement = replacement
  }

  /// A fix-it that deletes the source text of `range`.
  init(remove range: CharSourceRange) {
    self.init(replace: range, with: "")
  }
}

extension ASTGenVisitor {
  /// Emit `diagnostic` at the start of `node`, excluding leading trivia.
  func diagnose(
    _ diagnostic: CompilerDiagnostic,
    at node: some SyntaxProtocol,
    highlight: Syntax? = nil,
    fixIts: [CompilerDiagnosticFixIt] = []
  ) {
    // A diagnostic that points to the first bad token is reported at the end of
    // the previous token when the bad token starts a line.
    var loc = self.generateSourceLoc(node)
    if self.diagnosticEngine.pointsToFirstBadToken(diagnostic.id),
      let token = node.firstToken(viewMode: .sourceAccurate),
      token.leadingTrivia.contains(where: { $0.isNewline }),
      let previous = token.previousToken(viewMode: .sourceAccurate)
    {
      loc = SourceLoc(at: previous.endPositionBeforeTrailingTrivia, in: self.base)
    }
    self.diagnose(
      diagnostic,
      at: loc,
      highlight: highlight,
      fixIts: fixIts
    )
  }

  /// Emit `diagnostic` at `loc`.
  ///
  /// A nil `loc` still emits the diagnostic, without a location, matching how
  /// the C++ parser behaves when it has no location to point at.
  func diagnose(
    _ diagnostic: CompilerDiagnostic,
    at loc: SourceLoc,
    highlight: Syntax? = nil,
    highlightRange explicitRange: CharSourceRange? = nil,
    fixIts: [CompilerDiagnosticFixIt] = []
  ) {
    let highlightRange = explicitRange ?? highlight.map { self.generateCharSourceRange($0) }

    // Copy the text of the string arguments and fix-it replacements into one
    // buffer that only lives for the duration of the call. Nothing needs it
    // after that: the diagnostic engine copies fix-it text into each fix-it,
    // and it either emits the diagnostic before returning or, if it holds on
    // to the diagnostic (e.g. in a transaction), copies its string arguments
    // first. See `DiagnosticEngine::onTentativeDiagnosticFlush`.
    var textLength = fixIts.reduce(0) { $0 + $1.replacement.utf8.count }
    for case .string(let value) in diagnostic.arguments {
      textLength += value.utf8.count
    }

    withUnsafeTemporaryAllocation(of: UInt8.self, capacity: textLength) { text in
      var textEnd = text.startIndex
      func bridgeText(_ string: String) -> BridgedStringRef {
        let start = textEnd
        let (_, count) = UnsafeMutableBufferPointer(rebasing: text[start...])
          .initialize(from: string.utf8)
        textEnd += count
        return BridgedStringRef(data: text.baseAddress.map { $0 + start }, count: count)
      }

      let bridgedArguments = diagnostic.arguments.map {
        $0.bridged(bridgeText: bridgeText)
      }
      let bridgedFixIts = fixIts.map { fixIt in
        BridgedDiagnosticFixIt(
          fixIt.range.getStart(),
          fixIt.range.getByteLength(),
          bridgeText(fixIt.replacement)
        )
      }

      bridgedArguments.withUnsafeBufferPointer { arguments in
        bridgedFixIts.withUnsafeBufferPointer { fixIts in
          self.diagnosticEngine.diagnose(
            at: loc,
            diagnostic.id,
            BridgedArrayRef(data: arguments.baseAddress, count: arguments.count),
            highlightAt: highlightRange?.getStart() ?? nil,
            highlightLength: highlightRange?.getByteLength() ?? 0,
            fixIts: BridgedArrayRef(data: fixIts.baseAddress, count: fixIts.count),
            warnUntilLanguageMode: diagnostic.bridgedWarnUntilLanguageMode
          )
        }
      }
    }
  }

  /// A fix-it that deletes `node`, tidying up the whitespace around the hole the
  /// way `InFlightDiagnostic::fixItRemove(SourceRange)` does: if only whitespace
  /// precedes the node on its line and a newline follows it, the whole line goes;
  /// if a space follows it and whitespace precedes it, that one space goes too.
  func tidyRemovalFixIt(_ node: some SyntaxProtocol) -> CompilerDiagnosticFixIt {
    let start = node.positionAfterSkippingLeadingTrivia.utf8Offset
    let end = node.endPositionBeforeTrailingTrivia.utf8Offset
    let after: UInt8? = end < self.base.count ? self.base[end] : nil
    let before: UInt8? = start > 0 ? self.base[start - 1] : nil
    func isSpace(_ c: UInt8?) -> Bool {
      guard let c else { return false }
      return c == UInt8(ascii: " ") || c == UInt8(ascii: "\t") || c == UInt8(ascii: "\n") || c == UInt8(ascii: "\r")
    }

    var removalStart = start
    var length = end - start
    if after == UInt8(ascii: "\n") || after == UInt8(ascii: "\r") {
      var lineStart = start
      while lineStart > 0, self.base[lineStart - 1] != UInt8(ascii: "\n"), self.base[lineStart - 1] != UInt8(ascii: "\r") {
        lineStart -= 1
      }
      if self.base[lineStart..<start].allSatisfy({ isSpace($0) }) {
        removalStart = lineStart
        length = (start - lineStart) + length + 1
      }
    } else if after == UInt8(ascii: " "), isSpace(before) {
      length += 1
    }
    return .init(
      remove: self.generateCharSourceRange(
        start: AbsolutePosition(utf8Offset: removalStart), length: SourceLength(utf8Length: length)))
  }

  /// The character range covering `node`, excluding trivia.
  func generateCharSourceRange(_ node: some SyntaxProtocol) -> CharSourceRange {
    self.generateCharSourceRange(
      start: node.positionAfterSkippingLeadingTrivia,
      length: node.trimmedLength
    )
  }
}
