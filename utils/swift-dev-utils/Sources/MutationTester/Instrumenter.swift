//===--- Instrumenter.swift - Insert conditional mutations into a file ----===//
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

/// Creates a source file which contains all mutations, each of which is conditionally enabled
/// by the `-mutation-test=<id>` compiler option.
///
/// This lets the mutation tester build the compiler only a single time for all mutations.
///
/// An expression mutation is instrumented as
/// ```
///   (mutationTest() == <id> ? (<replacement>) : (<original>))
/// ```
/// a removed call as
/// ```
///   if mutationTest() != <id> { <original> }
/// ```
/// and a switch statement with rotated cases as
/// ```
///   if mutationTest() == <id> { <rotated switch> } else { <original switch> }
/// ```
/// Mutations can be nested, e.g. if the operands of a mutated binary operator contain mutations.
/// The `<original>` part contains the instrumented nested mutations, whereas the `<replacement>`
/// part just contains the original text of nested expressions. That's sufficient, because only
/// a single mutation is active at a time. This way, each mutation appears only once in the
/// instrumented file and the size of the file grows only linearly with the number of mutations.
public enum Instrumenter {
  /// The function in SwiftCompilerSources which returns the value of the `-mutation-test` option.
  public static let mutationTestFunction = "mutationTest()"

  /// Returns the instrumented `source` with all `mutations` (which must be mutations of `source`).
  public static func instrument(source: String, mutations: [Mutation]) -> InstrumentedFile {
    var builder = Builder(source: Array(source.utf8))
    builder.emit(range: 0..<builder.source.count, children: buildTree(mutations))
    return InstrumentedFile(bytes: builder.output, mutationRanges: builder.mutationRanges,
                            segments: builder.segments)
  }

  private final class Node {
    let mutation: Mutation
    var children: [Node] = []
    init(_ mutation: Mutation) { self.mutation = mutation }
  }

  /// The order of mutations with the same range: the first one is the outermost.
  private static func nestingOrder(_ kind: MutationKind) -> Int {
    switch kind {
      case .removeCall, .rotateSwitchCases: return 0
      case .negateCondition: return 1
      default:               return 2
    }
  }

  /// Builds the tree of nested mutations.
  private static func buildTree(_ mutations: [Mutation]) -> [Node] {
    let sorted = mutations.sorted {
      let (r0, r1) = ($0.utf8Range, $1.utf8Range)
      if r0.lowerBound != r1.lowerBound { return r0.lowerBound < r1.lowerBound }
      if r0.upperBound != r1.upperBound { return r0.upperBound > r1.upperBound }
      let (o0, o1) = (nestingOrder($0.kind), nestingOrder($1.kind))
      if o0 != o1 { return o0 < o1 }
      return $0.id < $1.id
    }
    var roots: [Node] = []
    var stack: [Node] = []
    for mutation in sorted {
      let node = Node(mutation)
      // Mutation targets are syntax nodes and therefore either nested or disjoint.
      while let top = stack.last, mutation.utf8Range.upperBound > top.mutation.utf8Range.upperBound {
        stack.removeLast()
      }
      if let parent = stack.last {
        parent.children.append(node)
      } else {
        roots.append(node)
      }
      stack.append(node)
    }
    return roots
  }

  private struct Builder {
    let source: [UInt8]
    var output: [UInt8] = []
    var mutationRanges: [Int: Range<Int>] = [:]
    var segments: [InstrumentedFile.Segment] = []

    init(source: [UInt8]) {
      self.source = source
      output.reserveCapacity(source.count * 2)
    }

    /// Emits `range` of the source, where `children` are instrumented.
    mutating func emit(range: Range<Int>, children: [Node]) {
      var pos = range.lowerBound
      for child in children {
        let childRange = child.mutation.utf8Range
        copyVerbatim(pos..<childRange.lowerBound)
        emit(child)
        pos = childRange.upperBound
      }
      copyVerbatim(pos..<range.upperBound)
    }

    private mutating func emit(_ node: Node) {
      let m = node.mutation
      let start = output.count
      switch m.kind {
      case .removeCall:
        append("if \(Instrumenter.mutationTestFunction) != \(m.id) { ")
        emit(range: m.utf8Range, children: node.children)
        append(" }")
      case .rotateSwitchCases:
        append("if \(Instrumenter.mutationTestFunction) == \(m.id) { ")
        append(m.replacement)
        append(" } else { ")
        emit(range: m.utf8Range, children: node.children)
        append(" }")
      default:
        append("(\(Instrumenter.mutationTestFunction) == \(m.id) ? (")
        append(m.replacement)
        append(") : (")
        emit(range: m.utf8Range, children: node.children)
        append("))")
      }
      mutationRanges[m.id] = start..<output.count
    }

    private mutating func copyVerbatim(_ range: Range<Int>) {
      if range.isEmpty { return }
      segments.append(.init(instrumentedOffset: output.count, originalOffset: range.lowerBound, length: range.count))
      output += source[range]
    }

    private mutating func append(_ text: String) {
      output += Array(text.utf8)
    }
  }
}

/// The result of `Instrumenter.instrument`.
public struct InstrumentedFile: Sendable {
  struct Segment: Sendable {
    let instrumentedOffset: Int
    let originalOffset: Int
    let length: Int
  }

  public let bytes: [UInt8]

  /// The byte ranges in the instrumented text of all mutations, keyed by mutation id.
  public let mutationRanges: [Int: Range<Int>]

  /// Text which is copied verbatim from the original source.
  let segments: [Segment]

  private let lineStarts: [Int]

  init(bytes: [UInt8], mutationRanges: [Int: Range<Int>], segments: [Segment]) {
    self.bytes = bytes
    self.mutationRanges = mutationRanges
    self.segments = segments
    var lineStarts = [0]
    for (i, b) in bytes.enumerated() where b == UInt8(ascii: "\n") {
      lineStarts.append(i + 1)
    }
    self.lineStarts = lineStarts
  }

  public var text: String { String(decoding: bytes, as: UTF8.self) }

  /// Converts a 1-based line and (UTF-8) column to a byte offset.
  public func offset(line: Int, column: Int) -> Int? {
    guard line >= 1 && line <= lineStarts.count else {
      return nil
    }
    return min(lineStarts[line - 1] + max(column - 1, 0), bytes.count)
  }

  /// Returns the id of the innermost mutation whose instrumented code contains `offset`.
  public func innermostMutation(containing offset: Int) -> Int? {
    var best: (id: Int, size: Int)? = nil
    for (id, range) in mutationRanges where range.contains(offset) {
      if best == nil || range.count < best!.size {
        best = (id, range.count)
      }
    }
    return best?.id
  }

  /// Maps an offset in the instrumented text to the corresponding offset in the original source.
  /// For offsets in inserted code, the end of the previous verbatim segment is returned.
  public func originalOffset(forInstrumentedOffset offset: Int) -> Int {
    var lo = 0, hi = segments.count
    while lo < hi {
      let mid = (lo + hi) / 2
      if segments[mid].instrumentedOffset <= offset { lo = mid + 1 } else { hi = mid }
    }
    guard lo > 0 else {
      return 0
    }
    let s = segments[lo - 1]
    return s.originalOffset + min(offset - s.instrumentedOffset, s.length)
  }
}

/// Finds the statements, declarations and closures which contain an offset in the original source.
///
/// Used to attribute compiler errors which are not located in the instrumented code of a mutation,
/// e.g. "the compiler is unable to type-check this expression in reasonable time" (reported at the
/// start of the statement), or "missing return" (reported at the end of a function).
public final class ScopeFinder: SyntaxVisitor {
  private let offset: Int
  private var scopes: [Range<Int>] = []

  private init(offset: Int) {
    self.offset = offset
    super.init(viewMode: .sourceAccurate)
  }

  /// Returns the ranges of all enclosing scopes, innermost first.
  public static func enclosingScopes(of offset: Int, in source: String) -> [Range<Int>] {
    let finder = ScopeFinder(offset: offset)
    finder.walk(Parser.parse(source: source))
    return finder.scopes.reversed()
  }

  private func check(_ node: some SyntaxProtocol) -> SyntaxVisitorContinueKind {
    let range = node.positionAfterSkippingLeadingTrivia.utf8Offset..<node.endPositionBeforeTrailingTrivia.utf8Offset
    guard range.contains(offset) || range.upperBound == offset else {
      return .skipChildren
    }
    scopes.append(range)
    return .visitChildren
  }

  public override func visit(_ node: CodeBlockItemSyntax) -> SyntaxVisitorContinueKind { check(node) }
  public override func visit(_ node: MemberBlockItemSyntax) -> SyntaxVisitorContinueKind { check(node) }
  public override func visit(_ node: FunctionDeclSyntax) -> SyntaxVisitorContinueKind { check(node) }
  public override func visit(_ node: InitializerDeclSyntax) -> SyntaxVisitorContinueKind { check(node) }
  public override func visit(_ node: DeinitializerDeclSyntax) -> SyntaxVisitorContinueKind { check(node) }
  public override func visit(_ node: SubscriptDeclSyntax) -> SyntaxVisitorContinueKind { check(node) }
  public override func visit(_ node: AccessorDeclSyntax) -> SyntaxVisitorContinueKind { check(node) }
  public override func visit(_ node: PatternBindingSyntax) -> SyntaxVisitorContinueKind { check(node) }
  public override func visit(_ node: ClosureExprSyntax) -> SyntaxVisitorContinueKind { check(node) }
}
