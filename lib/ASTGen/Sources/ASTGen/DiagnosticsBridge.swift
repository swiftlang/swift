//===--- DiagnosticsBridge.swift ------------------------------------------===//
//
// This source file is part of the Swift.org open source project
//
// Copyright (c) 2022-2025 Apple Inc. and the Swift project authors
// Licensed under Apache License v2.0 with Runtime Library Exception
//
// See https://swift.org/LICENSE.txt for license information
// See https://swift.org/CONTRIBUTORS.txt for the list of Swift project authors
//
//===----------------------------------------------------------------------===//

import ASTBridging
import BasicBridging
@_spi(Compiler) import SwiftDiagnostics
import SwiftSyntax

fileprivate struct PerFrontendDiagnosticState {
  /// The set of categories that were referenced by a diagnostic.
  var referencedCategories: Set<DiagnosticCategory> = []
}

fileprivate func emitDiagnosticParts(
  diagnosticEngine: BridgedDiagnosticEngine,
  sourceFileBuffer: UnsafeBufferPointer<UInt8>,
  message: String,
  severity: DiagnosticSeverity,
  position: AbsolutePosition,
  offset: Int,
  highlights: [Syntax] = [],
  edits: [SourceEdit] = [],
  canonicalizeEdits: Bool = false,
  trimEdits: Bool = true,
  trimEverything: Bool = false
) {
  // Map severity
  let bridgedSeverity = severity.bridged

  func sourceLoc(at position: AbsolutePosition) -> SourceLoc {
    return SourceLoc(at: position.advanced(by: offset), in: sourceFileBuffer)
  }

  // Emit the diagnostic
  var mutableMessage = message
  let diag = mutableMessage.withBridgedString { bridgedMessage in
    BridgedDiagnostic(
      at: sourceLoc(at: position),
      message: bridgedMessage,
      severity: bridgedSeverity,
      engine: diagnosticEngine
    )
  }

  // Emit highlights
  for highlight in highlights {
    diag.highlight(
      start: sourceLoc(at: highlight.positionAfterSkippingLeadingTrivia),
      end: sourceLoc(at: highlight.endPositionBeforeTrailingTrivia)
    )
  }

  // Emit changes for a Fix-It. When asked to, make the edits one change that
  // spans them all, as the C++ parser does for the Fix-Its it attaches to notes.
  // An insertion right next to the text another edit replaces is one change,
  // as in the C++ parser. Such a change is left as it is.
  var mergedEdits: [SourceEdit] = []
  var wasMerged: [Bool] = []
  for edit in edits.sorted(by: { $0.range.lowerBound < $1.range.lowerBound }) {
    if let last = mergedEdits.last,
      canonicalizeEdits
        || (edit.range.lowerBound <= last.range.upperBound
          && (edit.range.isEmpty || last.range.isEmpty || wasMerged[wasMerged.count - 1]))
    {
      mergedEdits[mergedEdits.count - 1] = SourceEdit(
        range: last.range.lowerBound..<max(last.range.upperBound, edit.range.upperBound),
        replacement: last.replacement + edit.replacement
      )
      wasMerged[wasMerged.count - 1] = true
    } else {
      mergedEdits.append(edit)
      wasMerged.append(false)
    }
  }
  for (editIndex, edit) in mergedEdits.enumerated() {
    var lower = edit.range.lowerBound
    var upper = edit.range.upperBound
    var replacement = Array(edit.replacement.utf8)

    // Leave out the text that the edit leaves as it was, e.g., the newline in
    // front of the indentation whose spaces it changes.
    let start = offset + lower.utf8Offset
    let end = offset + upper.utf8Offset
    if trimEdits, !canonicalizeEdits, !wasMerged[editIndex], start >= 0, end <= sourceFileBuffer.count, start <= end {
      let original = Array(sourceFileBuffer[start..<end])
      func isContinuation(_ byte: UInt8) -> Bool { byte & 0xC0 == 0x80 }
      // Trim what is common at the end first, so that an insertion lands right
      // after the text it follows, as in `else` + ` if`.
      var suffix = 0
      while suffix < original.count, suffix < replacement.count,
        original[original.count - 1 - suffix] == replacement[replacement.count - 1 - suffix]
      {
        suffix += 1
      }
      // Do not stop in the middle of a character.
      while suffix > 0,
        (suffix < original.count && isContinuation(original[original.count - suffix]))
          || (suffix < replacement.count && isContinuation(replacement[replacement.count - suffix]))
      {
        suffix -= 1
      }
      var prefix = 0
      while prefix < original.count - suffix, prefix < replacement.count - suffix,
        original[prefix] == replacement[prefix]
      {
        prefix += 1
      }
      while prefix > 0,
        (prefix < original.count && isContinuation(original[prefix]))
          || (prefix < replacement.count && isContinuation(replacement[prefix]))
      {
        prefix -= 1
      }
      if !trimEverything {
        // Only drop trivia that the edit repeats: leading whitespace, and
        // trailing whitespace and comments. A fix-it that replaces a node
        // together with the comment after it should not edit that comment.
        func isSpace(_ byte: UInt8) -> Bool {
          byte == UInt8(ascii: " ") || byte == UInt8(ascii: "\t") || byte == UInt8(ascii: "\n")
            || byte == UInt8(ascii: "\r")
        }
        var leadingSpaces = 0
        while leadingSpaces < prefix, isSpace(original[leadingSpaces]) { leadingSpaces += 1 }
        prefix = leadingSpaces
        let suffixStart = original.count - suffix
        var keep = suffix
        var i = suffixStart
        keep = 0
        while i < original.count {
          var j = i
          while j < original.count, isSpace(original[j]) { j += 1 }
          let isComment = j + 1 < original.count && original[j] == UInt8(ascii: "/")
            && (original[j + 1] == UInt8(ascii: "/") || original[j + 1] == UInt8(ascii: "*"))
          if j == original.count || isComment {
            keep = original.count - i
            break
          }
          i += 1
        }
        suffix = keep
      }
      lower = lower.advanced(by: prefix)
      upper = upper.advanced(by: -suffix)
      replacement = Array(replacement[prefix..<(replacement.count - suffix)])
    }

    // A joined name does not swallow the whitespace after it.
    if canonicalizeEdits, !replacement.isEmpty, let last = replacement.last, last != UInt8(ascii: " ") {
      let s = offset + lower.utf8Offset
      var e = offset + upper.utf8Offset
      while e > s, e <= sourceFileBuffer.count, sourceFileBuffer[e - 1] == UInt8(ascii: " ") {
        e -= 1
        upper = upper.advanced(by: -1)
      }
    }

    var newText = String(decoding: replacement, as: UTF8.self)
    newText.withBridgedString { bridgedMessage in
      diag.fixItReplace(
        start: sourceLoc(at: lower),
        end: sourceLoc(at: upper),
        replacement: bridgedMessage
      )
    }
  }

  diag.finish();
}

/// Emit the given diagnostic via the diagnostic engine.
public func emitDiagnostic(
  diagnosticEngine: BridgedDiagnosticEngine,
  sourceFileBuffer: UnsafeBufferPointer<UInt8>,
  sourceFileBufferOffset: Int = 0,
  diagnostic: Diagnostic,
  diagnosticSeverity: DiagnosticSeverity,
  messageSuffix: String? = nil
) {
  // SwiftParser diagnostics: attach the Fix-It to the diagnostic itself, as the
  // C++ parser does, rather than emitting it as a separate note. SwiftParser
  // can offer several alternative Fix-Its for one diagnostic (e.g. "insert
  // newline" or "insert ';'"); they cannot all be applied together, so only the
  // first is attached.
  //
  // Other sources, such as SwiftIfConfig, have no C++-parser counterpart that
  // attaches the Fix-It; the C++ side reports those as notes, so keep that.
  let domain = diagnostic.diagnosticID.domain
  let attachFixIt = domain == "SwiftParser" || domain == "SwiftLexer"

  // The C++ parser offers these as notes with a Fix-It, not as a Fix-It on the
  // diagnostic. Each maps a Fix-It message to the text of the C++ note.
  let noteFixItMessages: [String: String] = [
    "if this name is unavoidable, use backticks to escape it":
      "if this name is unavoidable, use backticks to escape it",
    "join the identifiers together": "join the identifiers together",
    "join the identifiers together with camel-case": "join the identifiers together with camel-case",
    "insert 'do'": "did you mean to use a 'do' statement?",
  ]
  // Only for the diagnostics that have such a note in the C++ parser.
  let diagMessage = diagnostic.diagMessage.message
  let hasNoteForm =
    (diagMessage.hasPrefix("keyword '") && diagMessage.hasSuffix("cannot be used as an identifier here"))
    || diagMessage.hasPrefix("found an unexpected second identifier")
    || diagMessage == "braces here form a trailing closure separated from its callee by multiple newlines"
  func isNoteFixIt(_ fixIt: FixIt) -> Bool {
    attachFixIt && hasNoteForm && noteFixItMessages[fixIt.message.message] != nil
  }
  emitDiagnosticParts(
    diagnosticEngine: diagnosticEngine,
    sourceFileBuffer: sourceFileBuffer,
    message: diagnostic.diagMessage.message + (messageSuffix ?? ""),
    severity: diagnosticSeverity,
    position: diagnostic.position,
    offset: sourceFileBufferOffset,
    highlights: diagnostic.highlights,
    edits: attachFixIt ? (diagnostic.fixIts.first(where: { !isNoteFixIt($0) })?.edits ?? []) : [],
    trimEverything: ["replace non-breaking space with ' '", "insert 'if'"].contains(diagnostic.fixIts.first?.message.message ?? "")
  )

  for fixIt in diagnostic.fixIts where !attachFixIt || isNoteFixIt(fixIt) {
    // FIXME: Ths assumes the fixIt is on the same tree/buffer, which is not guaranteed.
    emitDiagnosticParts(
      diagnosticEngine: diagnosticEngine,
      sourceFileBuffer: sourceFileBuffer,
      message: isNoteFixIt(fixIt) ? noteFixItMessages[fixIt.message.message]! : fixIt.message.message,
      severity: .note,
      position: diagnostic.position,
      offset: sourceFileBufferOffset,
      edits: fixIt.edits,
      canonicalizeEdits: isNoteFixIt(fixIt)
    )
  }

  // Emit any notes as follow-ons.
  // FIXME: Ths assumes the node is on the same tree/buffer, which is not guaranteed.
  for note in diagnostic.notes {
    emitDiagnosticParts(
      diagnosticEngine: diagnosticEngine,
      sourceFileBuffer: sourceFileBuffer,
      message: note.message,
      severity: .note,
      position: note.position,
      offset: sourceFileBufferOffset
    )
  }
}

extension DiagnosticSeverity {
  public var bridged: swift.DiagnosticKind {
    switch self {
    case .error: return .error
    case .note: return .note
    case .warning: return .warning
    case .remark: return .remark
    }
  }
}

struct QueuedDiagnostics {
  var grouped: GroupedDiagnostics = GroupedDiagnostics()

  /// The source file IDs we allocated, mapped from the buffer IDs used
  /// by the C++ source manager.
  var sourceFileIDs: [Int: UnsafeMutablePointer<GroupedDiagnostics.SourceFileID>] = [:]

  /// The known source files
  var sourceFiles: [ExportedSourceFile] = []

  /// Diagnostics raised without a source location.
  ///
  /// 'grouped' does not hold them since they have no matching source.
  var unlocated: [SimpleDiagnostic] = []
}

/// Create a grouped diagnostics structure in which we can add osou
@_cdecl("swift_ASTGen_createQueuedDiagnostics")
public func createQueuedDiagnostics() -> UnsafeRawPointer {
  let ptr = UnsafeMutablePointer<QueuedDiagnostics>.allocate(capacity: 1)
  ptr.initialize(to: .init())
  return UnsafeRawPointer(ptr)
}

/// Destroy the queued diagnostics.
@_cdecl("swift_ASTGen_destroyQueuedDiagnostics")
public func destroyQueuedDiagnostics(
  queuedDiagnosticsPtr: UnsafeMutableRawPointer
) {
  let queuedDiagnostics = queuedDiagnosticsPtr.assumingMemoryBound(to: QueuedDiagnostics.self)
  for (_, sourceFileID) in queuedDiagnostics.pointee.sourceFileIDs {
    sourceFileID.deinitialize(count: 1)
    sourceFileID.deallocate()
  }

  queuedDiagnostics.deinitialize(count: 1)
  queuedDiagnostics.deallocate()
}

/// Diagnostic message used for thrown errors.
struct SimpleDiagnostic: DiagnosticMessage {
  let diagnosticID: MessageID

  let message: String

  let severity: DiagnosticSeverity

  let category: DiagnosticCategory?

  /// Full category chain (leaf-first).
  let categoryChain: [DiagnosticCategory]

  init(
    id: String,
    message: String,
    severity: DiagnosticSeverity,
    category: DiagnosticCategory?,
    categoryChain: [DiagnosticCategory]
  ) {
    self.diagnosticID = MessageID(domain: "SwiftCompiler", id: id)
    self.message = message
    self.severity = severity
    self.category = category
    self.categoryChain = categoryChain
  }
}

extension swift.DiagnosticKind {
  var asSeverity: DiagnosticSeverity {
    switch self {
    case .error: return .error
    case .warning: return .warning
    case .remark: return .remark
    case .note: return .note
    @unknown default: return .error
    }
  }
}

/// Register a source file wih the queued diagnostics.
@_cdecl("swift_ASTGen_addQueuedSourceFile")
public func addQueuedSourceFile(
  queuedDiagnosticsPtr: UnsafeMutableRawPointer,
  bufferID: Int,
  sourceFilePtr: UnsafeMutableRawPointer,
  displayNamePtr: UnsafePointer<UInt8>,
  displayNameLength: Int,
  parentID: Int,
  positionInParent: Int
) {
  let queuedDiagnostics = queuedDiagnosticsPtr.assumingMemoryBound(to: QueuedDiagnostics.self)
  // Determine the parent link, for a child buffer.
  let parent: (GroupedDiagnostics.SourceFileID, AbsolutePosition)?
  if parentID >= 0,
    let parentSourceFileID = queuedDiagnostics.pointee.sourceFileIDs[parentID]
  {
    parent = (parentSourceFileID.pointee, AbsolutePosition(utf8Offset: positionInParent))
  } else {
    parent = nil
  }

  let displayName = String(
    decoding: UnsafeBufferPointer(
      start: displayNamePtr,
      count: displayNameLength
    ),
    as: UTF8.self
  )

  // Add the source file.
  let sourceFile = sourceFilePtr.assumingMemoryBound(to: ExportedSourceFile.self)
  let sourceFileID = queuedDiagnostics.pointee.grouped.addSourceFile(
    tree: sourceFile.pointee.syntax,
    sourceLocationConverter: sourceFile.pointee.sourceLocationConverter,
    displayName: displayName,
    parent: parent
  )
  queuedDiagnostics.pointee.sourceFiles.append(sourceFile.pointee)

  // Record the buffer ID.
  let allocatedSourceFileID = UnsafeMutablePointer<GroupedDiagnostics.SourceFileID>.allocate(capacity: 1)
  allocatedSourceFileID.initialize(to: sourceFileID)
  queuedDiagnostics.pointee.sourceFileIDs[bufferID] = allocatedSourceFileID
}

private struct BridgedFixItMessage: FixItMessage {
  var message: String { "" }

  var fixItID: MessageID {
    .init(domain: "SwiftCompiler", id: "BridgedFixIt")
  }
}

/// Convert a bridged category chain array to [DiagnosticCategory].
private func convertCategoryChain(
  _ ptr: UnsafePointer<BridgedDiagnosticCategoryEntry>?,
  count: Int
) -> [DiagnosticCategory] {
  guard count > 0, let ptr = ptr else { return [] }
  return (0..<count).map { i in
    let entry = ptr[i]
    let name = String(bridged: entry.name)
    let docPath = String(bridged: entry.documentationPath)
    let url: String? = if !docPath.isEmpty {
        docPath.looksLikeURL ? docPath : "file://\(docPath)"
      } else {
        nil
      }
    return DiagnosticCategory(name: name, documentationURL: url)
  }
}

/// Add a new diagnostic to the queue.
@_cdecl("swift_ASTGen_addQueuedDiagnostic")
public func addQueuedDiagnostic(
  queuedDiagnosticsPtr: UnsafeMutableRawPointer,
  perFrontendDiagnosticStatePtr: UnsafeMutableRawPointer,
  text: BridgedStringRef,
  severity: swift.DiagnosticKind,
  loc: SourceLoc,
  diagnosticID: BridgedStringRef,
  categoryChainPtr: UnsafePointer<BridgedDiagnosticCategoryEntry>?,
  numCategoryChainEntries: Int,
  highlightRangesPtr: UnsafePointer<CharSourceRange>?,
  numHighlightRanges: Int,
  fixItsUntyped: BridgedArrayRef
) {
  let queuedDiagnostics = queuedDiagnosticsPtr.assumingMemoryBound(
    to: QueuedDiagnostics.self
  )

  let diagnosticState = perFrontendDiagnosticStatePtr.assumingMemoryBound(
    to: PerFrontendDiagnosticState.self
  )

  let categoryChain = convertCategoryChain(categoryChainPtr, count: numCategoryChainEntries)
  let category: DiagnosticCategory? = categoryChain.first

  // Register all groups for footnote generation.
  for category in categoryChain {
    diagnosticState.pointee.referencedCategories.insert(category)
  }

  guard let rawPosition = loc.raw else {
    // A diagnostic raised without a source location has nothing to render it
    // against, so it is added to `unlocated`.
    queuedDiagnostics.pointee.unlocated.append(
      SimpleDiagnostic(
        id: String(bridged: diagnosticID),
        message: String(bridged: text),
        severity: severity.asSeverity,
        category: category,
        categoryChain: categoryChain
      )
    )
    return
  }

  // Find the source file that contains this location.
  let sourceFileIndex = queuedDiagnostics.pointee.sourceFiles.firstIndex { sf in
    guard let baseAddress = sf.buffer.baseAddress else {
      return false
    }

    return rawPosition >= baseAddress && rawPosition <= baseAddress + sf.buffer.count
  }
  guard let sourceFileIndex = sourceFileIndex else {
    // FIXME: Hard to report an error here...
    return
  }
  let sourceFile = queuedDiagnostics.pointee.sourceFiles[sourceFileIndex]

  let sourceFileBaseAddress = UnsafeRawPointer(sourceFile.buffer.baseAddress!)
  let sourceFileEndAddress = sourceFileBaseAddress + sourceFile.buffer.count
  let offset = rawPosition - sourceFileBaseAddress
  let position = AbsolutePosition(utf8Offset: offset)

  // Find the token at that offset.
  let node: Syntax
  if let token = sourceFile.syntax.token(at: position) {
    node = Syntax(token)
  } else if position == sourceFile.syntax.endPosition {
    // FIXME: EOF token is not included in '.token(at: position)'
    // We might want to include it, but want to avoid special handling.
    // Also 'sourceFile.syntax' is not guaranteed to be 'SourceFileSyntax'.
    if let token = sourceFile.syntax.lastToken(viewMode: .all) {
      node = Syntax(token)
    } else {
      node = sourceFile.syntax
    }
  } else {
    // position out of range.
    return
  }

  // Map the highlights.
  var highlights: [Syntax] = []
  let highlightRanges = UnsafeBufferPointer<CharSourceRange>(
    start: highlightRangesPtr,
    count: numHighlightRanges
  )
  for index in 0..<numHighlightRanges {
    let range = highlightRanges[index]

    // Make sure both the start and the end land within this source file.
    guard let start = range.start.raw, let end = range.end.raw else {
      continue
    }

    guard start >= sourceFileBaseAddress && start < sourceFileEndAddress,
      end >= sourceFileBaseAddress && end <= sourceFileEndAddress
    else {
      continue
    }

    // Find start tokens in the source file.
    let startPos = AbsolutePosition(utf8Offset: start - sourceFileBaseAddress)
    guard let startToken = sourceFile.syntax.token(at: startPos) else {
      continue
    }

    // Walk up from the start token until we find a syntax node that matches
    // the highlight range.
    let endPos = AbsolutePosition(utf8Offset: end - sourceFileBaseAddress)
    var highlightSyntax = Syntax(startToken)
    while true {
      // If this syntax matches our starting/ending positions, add the
      // highlight and we're done.
      if highlightSyntax.positionAfterSkippingLeadingTrivia == startPos
        && highlightSyntax.endPositionBeforeTrailingTrivia == endPos
      {
        highlights.append(highlightSyntax)
        break
      }

      // Go up to the parent.
      guard let parent = highlightSyntax.parent else {
        break
      }

      highlightSyntax = parent
    }
  }

  // Map the Fix-Its
  let fixItChanges: [FixIt.Change] = fixItsUntyped.withElements(ofType: BridgedFixIt.self) { fixIts in
    fixIts.compactMap { fixIt in
      guard let startPos = sourceFile.position(of: fixIt.replacementRange.start),
            let endPos = sourceFile.position(of: fixIt.replacementRange.end) else {
        return nil
      }

      return FixIt.Change.replaceText(
        range: startPos..<endPos,
        with: String(bridged: fixIt.replacementText),
        in: sourceFile.syntax
      )
    }
  }

  let fixIts: [FixIt] = fixItChanges.isEmpty
      ? []
      : [
          FixIt(
            message: BridgedFixItMessage(),
            changes: fixItChanges
          )
        ]

  let diagnostic = Diagnostic(
    node: node,
    position: position,
    message: SimpleDiagnostic(
      id: String(bridged: diagnosticID),
      message: String(bridged: text),
      severity: severity.asSeverity,
      category: category,
      categoryChain: categoryChain
    ),
    highlights: highlights,
    fixIts: fixIts
  )

  queuedDiagnostics.pointee.grouped.addDiagnostic(diagnostic)
}

/// Render a single diagnostic that has no source location information.
@_cdecl("swift_ASTGen_renderSingleDiagnostic")
public func renderSingleDiagnostic(
  perFrontendDiagnosticStatePtr: UnsafeMutableRawPointer,
  text: BridgedStringRef,
  severity: swift.DiagnosticKind,
  categoryChainPtr: UnsafePointer<BridgedDiagnosticCategoryEntry>?,
  numCategoryChainEntries: Int,
  colorize: Int,
  renderedStringOutPtr: UnsafeMutablePointer<BridgedStringRef>
) {
  let diagnosticState = perFrontendDiagnosticStatePtr.assumingMemoryBound(
    to: PerFrontendDiagnosticState.self
  )

  // Convert the category chain from bridged data.
  let categoryChain = convertCategoryChain(categoryChainPtr, count: numCategoryChainEntries)
  let category: DiagnosticCategory? = categoryChain.first

  // Register all groups for footnote generation.
  for category in categoryChain {
    diagnosticState.pointee.referencedCategories.insert(category)
  }

  let formatter = DiagnosticsFormatter(colorize: colorize != 0)

  let renderedStr = formatter.formattedMessage(
    SimpleDiagnostic(
      // This path only renders; nothing reads the identifier.
      id: "SimpleDiagnostic",
      message: String(bridged: text),
      severity: severity.asSeverity,
      category: category,
      categoryChain: categoryChain
    )
  )

  renderedStringOutPtr.pointee = allocateBridgedString(renderedStr)
}

/// Render the queued diagnostics into a UTF-8 string.
@_cdecl("swift_ASTGen_renderQueuedDiagnostics")
public func renderQueuedDiagnostics(
  queuedDiagnosticsPtr: UnsafeMutableRawPointer,
  contextSize: Int,
  colorize: Int,
  renderedStringOutPtr: UnsafeMutablePointer<BridgedStringRef>
) {
  let queuedDiagnostics = queuedDiagnosticsPtr.assumingMemoryBound(to: QueuedDiagnostics.self)
  let formatter = DiagnosticsFormatter(contextSize: contextSize, colorize: colorize != 0)
  let renderedStr = formatter.annotateSources(in: queuedDiagnostics.pointee.grouped)

  renderedStringOutPtr.pointee = allocateBridgedString(renderedStr)
}

extension String {
  /// Simple check to determine whether the string looks like the start of a
  /// URL.
  fileprivate var looksLikeURL: Bool {
    var sawColon: Bool = false
    var forwardSlashes: Int = 0
    for c in self {
      if c == ":" {
        sawColon = true
        continue
      }

      if c == "/" && sawColon {
        forwardSlashes += 1
        if forwardSlashes >= 2 {
          return true
        }

        continue
      }

      if c.isLetter || c.isNumber {
        forwardSlashes = 0
        sawColon = false
        continue
      }

      return false
    }

    return false
  }
}

@_cdecl("swift_ASTGen_createPerFrontendDiagnosticState")
public func createPerFrontendDiagnosticState() -> UnsafeMutableRawPointer {
  let ptr = UnsafeMutablePointer<PerFrontendDiagnosticState>.allocate(capacity: 1)
  ptr.initialize(to: .init())
  return UnsafeMutableRawPointer(ptr)
}

@_cdecl("swift_ASTGen_destroyPerFrontendDiagnosticState")
public func destroyPerFrontendDiagnosticState(
  statePtr: UnsafeMutableRawPointer
) {
  let state = statePtr.assumingMemoryBound(to: PerFrontendDiagnosticState.self)
  state.deinitialize(count: 1)
  state.deallocate()
}

@_cdecl("swift_ASTGen_renderCategoryFootnotes")
public func renderCategoryFootnotes(
  statePtr: UnsafeMutableRawPointer,
  colorize: Int,
  renderedStringOutPtr: UnsafeMutablePointer<BridgedStringRef>
) {
  let state = statePtr.assumingMemoryBound(to: PerFrontendDiagnosticState.self)
  let formatter = DiagnosticsFormatter(contextSize: 0, colorize: colorize != 0)
  var renderedStr = formatter.categoryFootnotes(
    Array(state.pointee.referencedCategories),
    leadingText: "\n"
  )

  if !renderedStr.isEmpty {
    renderedStr += "\n"
  }

  renderedStringOutPtr.pointee = allocateBridgedString(renderedStr)

  // Clear out categories so we start fresh.
  state.pointee.referencedCategories = []
}
