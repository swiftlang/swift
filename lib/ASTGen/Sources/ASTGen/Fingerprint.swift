//===--- Fingerprint.swift -------------------------------------------------===//
//
// This source file is part of the Swift.org open source project
//
// Copyright (c) 2024 Apple Inc. and the Swift project authors
// Licensed under Apache License v2.0 with Runtime Library Exception
//
// See https://swift.org/LICENSE.txt for license information
// See https://swift.org/CONTRIBUTORS.txt for the list of Swift project authors
//
//===----------------------------------------------------------------------===//

@_spi(RawSyntax)
import SwiftSyntax
import SwiftIfConfig
import ASTBridging

struct Fingerprint: Equatable {
  typealias Core = (UInt64, UInt64)
  var core: Core
  init(core: Core) {
    self.core = core
  }

  static func == (lhs: Self, rhs: Self) -> Bool {
    return lhs.core == rhs.core
  }
}

extension StableHasher {
  @inline(__always)
  mutating func combine(text: SyntaxText) {
    let buffer = UnsafeRawBufferPointer(
      start: UnsafeRawPointer(text.baseAddress),
      count: text.count
    )
    self.combine(UInt(truncatingIfNeeded: buffer.count))
    self.combine(bytes: buffer)
    // Separate tokens with a null byte, as `Parser::recordTokenHash` does.
    self.combine(UInt8(0))
  }
}

final class FingerprintVisitor: SyntaxVisitor {
  let configuredRegions: ConfiguredRegions
  var hasher: StableHasher

  init(configuredRegions: ConfiguredRegions) {
    self.configuredRegions = configuredRegions
    self.hasher = StableHasher()
    super.init(viewMode: .sourceAccurate)
  }

  func finalize() -> Fingerprint {
    Fingerprint(core: hasher.finalize())
  }

  /// Whether to hash the tokens of function bodies and other code blocks,
  /// rather than skipping them as part of a declaration's own fingerprint.
  var includesBodies = false

  /// The fingerprint of a function body: a hash of the tokens the C++ parser
  /// would have consumed for it, i.e., those in active `#if` clauses.
  static func fingerprint(
    ofBody body: some SyntaxProtocol,
    configuredRegions: ConfiguredRegions
  ) -> Fingerprint {
    let visitor = FingerprintVisitor(configuredRegions: configuredRegions)
    visitor.includesBodies = true
    visitor.walk(body)
    return visitor.finalize()
  }

  override func visit(_ token: TokenSyntax) -> SyntaxVisitorContinueKind {
    // Collect all token texts, except for the end-of-file token and missing
    // tokens, which the C++ parser never consumes.
    if !token.rawText.isEmpty {
      hasher.combine(text: token.rawText)
    }
    return .skipChildren
  }

  /// The member block being fingerprinted. Its own tokens are hashed; the
  /// member blocks of nominal types and extensions nested inside it are not,
  /// because those have fingerprints of their own.
  var root: MemberBlockSyntax?

  override func visit(_ node: MemberBlockSyntax) -> SyntaxVisitorContinueKind {
    // Skip nested nominal decl / extension member blocks, unless hashing a
    // body, which covers the local types declared inside it. Like the C++
    // parser, only record the braces of a skipped block.
    if includesBodies || node == root {
      return .visitChildren
    }
    hasher.combine(text: node.leftBrace.rawText)
    hasher.combine(text: node.rightBrace.rawText)
    return .skipChildren
  }

  override func visit(_ node: AccessorBlockSyntax) -> SyntaxVisitorContinueKind {
    // The statements of an implicit getter (`var p: Int { return 0 }`) are a
    // function body just like a `CodeBlockSyntax`, but are not wrapped in one.
    if case .getter = node.accessors, !includesBodies {
      hasher.combine(text: node.leftBrace.rawText)
      hasher.combine(text: node.rightBrace.rawText)
      return .skipChildren
    }
    return .visitChildren
  }

  override func visit(_ node: CodeBlockSyntax) -> SyntaxVisitorContinueKind {
    if includesBodies {
      return .visitChildren
    }
    switch node.parent?.kind {
    case .functionDecl, .initializerDecl, .deinitializerDecl, .accessorDecl:
      // Like `Parser::parseAbstractFunctionBody`, record only the braces of a
      // function body.
      hasher.combine(text: node.leftBrace.rawText)
      hasher.combine(text: node.rightBrace.rawText)
      return .skipChildren
    case .deferStmt:
      // The C++ parser hashes a 'defer' body, braces included, separately.
      return .skipChildren
    default:
      // Control flow blocks, e.g. those of an 'if' expression initializing a
      // global, are part of the interface hash.
      return .visitChildren
    }
  }

  override func visit(_ node: IfConfigDeclSyntax) -> SyntaxVisitorContinueKind {
    if let active = configuredRegions.activeClause(for: node) {
      self.walk(active)
    }
    return .skipChildren
  }
}

@_cdecl("swift_ASTGen_getSourceFileFingerprint")
func getSourceFileFingerprint(
  sourceFilePtr: UnsafeMutableRawPointer,
  ctx: BridgedASTContext
) -> BridgedFingerprint {
  let sourceFile = sourceFilePtr.assumingMemoryBound(to: ExportedSourceFile.self)
  let configuredRegions = sourceFile.pointee.configuredRegions(astContext: ctx)
  let visitor = FingerprintVisitor(configuredRegions: configuredRegions)
  visitor.walk(sourceFile.pointee.syntax)
  return visitor.finalize().bridged
}

extension ASTGenVisitor {
  func generateFingerprint(declGroup node: some DeclGroupSyntax) -> Fingerprint {
    let visitor = FingerprintVisitor(configuredRegions: self.configuredRegions)
    visitor.root = node.memberBlock
    visitor.walk(node.memberBlock)
    return visitor.finalize()
  }
}
