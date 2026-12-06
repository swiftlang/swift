//===--- DelayedBodies.swift ----------------------------------------------===//
//
// This source file is part of the Swift.org open source project
//
// Copyright (c) 2025 Apple Inc. and the Swift project authors
// Licensed under Apache License v2.0 with Runtime Library Exception
//
// See https://swift.org/LICENSE.txt for license information
// See https://swift.org/CONTRIBUTORS.txt for the list of Swift project authors
//
//===----------------------------------------------------------------------===//

// Function bodies and member lists are built on demand. While generating a
// declaration, ASTGen records only the source range of the body of a function,
// initializer, deinitializer or accessor, or of the members of a type or
// extension. Any parsing or #if-related diagnostics are held until ASTGen
// runs for that body.

import ASTBridging
import SwiftDiagnostics
import SwiftIfConfig
@_spi(ExperimentalLanguageFeatures) import SwiftParser
import SwiftParserDiagnostics
@_spi(RawSyntax) @_spi(Compiler) import SwiftSyntax

/// Whether the body of the given function-like declaration is eligible for
/// being built on demand.
func isDelayableFunctionBody(_ body: CodeBlockSyntax) -> Bool {
  hasDelayableShape(body) && isDelayableContext(startingAt: body.parent?.parent)
}

/// Whether the body of a computed property or subscript written as just its
/// getter's statements.
func isDelayableImplicitGetterBody(_ accessorBlock: AccessorBlockSyntax) -> Bool {
  hasDelayableShape(accessorBlock) && isDelayableContext(startingAt: accessorBlock.parent)
}

/// Whether the members of the given nominal type or extension are eligible for
/// being built on demand.
func isDelayableMemberBlock(_ block: MemberBlockSyntax) -> Bool {
  hasDelayableShape(block) && isDelayableContext(startingAt: block.parent?.parent)
}

/// Whether \p body has the form of a function body that can be built on
/// demand, judging only by the node and its parent.
private func hasDelayableShape(_ body: CodeBlockSyntax) -> Bool {
  guard body.leftBrace.presence == .present, body.rightBrace.presence == .present else {
    return false
  }
  switch body.parent?.kind {
  case .functionDecl, .initializerDecl, .deinitializerDecl, .accessorDecl:
    return true
  default:
    return false
  }
}

/// Whether \p block has the form of an implicit getter body that can be built
/// on demand.
private func hasDelayableShape(_ block: AccessorBlockSyntax) -> Bool {
  guard case .getter = block.accessors else {
    return false
  }
  return block.leftBrace.presence == .present && block.rightBrace.presence == .present
}

/// Whether \p block has the form of a member list that can be built on demand,
/// judging only by the node and its parent.
private func hasDelayableShape(_ block: MemberBlockSyntax) -> Bool {
  guard block.leftBrace.presence == .present, block.rightBrace.presence == .present else {
    return false
  }
  switch block.parent?.kind {
  case .structDecl, .classDecl, .enumDecl, .actorDecl, .protocolDecl, .extensionDecl:
    return true
  default:
    return false
  }
}

/// What the lookup of operators, nested classes and derivatives needs to know
/// about a member list that has not been built.
private func memberListContents(
  _ block: MemberBlockSyntax
) -> (hasOperators: Bool, hasNestedClasses: Bool, hasDerivatives: Bool) {
  let visitor = MemberListContentsVisitor(viewMode: .sourceAccurate)
  visitor.walk(block)
  return (visitor.hasOperators, visitor.hasNestedClasses, visitor.hasDerivatives)
}

/// Looks through the declarations of a member list for operator functions,
/// classes and `@derivative` functions.
///
/// The lookups that need these look through nested types too, so this does.
/// None of them can be declared inside a body or an expression, so those are
/// skipped. Inactive `#if` clauses are not, which errs on the side of building
/// the members.
private final class MemberListContentsVisitor: SyntaxVisitor {
  var hasOperators = false
  var hasNestedClasses = false
  var hasDerivatives = false

  override func visit(_ node: FunctionDeclSyntax) -> SyntaxVisitorContinueKind {
    switch node.name.tokenKind {
    case .binaryOperator, .prefixOperator, .postfixOperator:
      hasOperators = true
    default:
      break
    }
    // Look through the attributes, which can be in `#if` clauses.
    return .visitChildren
  }

  override func visit(_ node: AttributeSyntax) -> SyntaxVisitorContinueKind {
    if node.attributeName.as(IdentifierTypeSyntax.self)?.name.text == "derivative" {
      hasDerivatives = true
    }
    return .skipChildren
  }

  override func visit(_ node: FunctionSignatureSyntax) -> SyntaxVisitorContinueKind {
    .skipChildren
  }

  override func visit(_ node: ClassDeclSyntax) -> SyntaxVisitorContinueKind {
    hasNestedClasses = true
    return .visitChildren
  }

  override func visit(_ node: CodeBlockSyntax) -> SyntaxVisitorContinueKind {
    .skipChildren
  }

  override func visit(_ node: AccessorBlockSyntax) -> SyntaxVisitorContinueKind {
    .skipChildren
  }

  override func visit(_ node: InitializerClauseSyntax) -> SyntaxVisitorContinueKind {
    .skipChildren
  }
}

/// Whether a declaration can be inside \p node and still have its body or
/// members built on demand. A declaration inside another body is built along
/// with that body.
private func isDelayableContextNode(_ node: Syntax) -> Bool {
  switch node.kind {
  case .memberBlockItemList, .memberBlockItem, .memberBlock,
    .structDecl, .classDecl, .enumDecl, .actorDecl, .extensionDecl,
    .codeBlockItem, .ifConfigDecl, .ifConfigClauseList, .ifConfigClause,
    .accessorDeclList, .accessorBlock, .patternBindingList, .patternBinding,
    .variableDecl, .subscriptDecl:
    return true
  case .codeBlockItemList:
    // Only the top level of a file or of an `#if` clause.
    guard let parent = node.parent else {
      return false
    }
    return parent.kind == .sourceFile || parent.kind == .ifConfigClause
  default:
    return false
  }
}

/// Whether every node from \p start up to the source file is one that
/// `isDelayableContextNode` accepts.
private func isDelayableContext(startingAt start: Syntax?) -> Bool {
  var current = start
  while let node = current {
    if node.kind == .sourceFile {
      return true
    }
    guard isDelayableContextNode(node) else {
      return false
    }
    current = node.parent
  }
  return false
}

/// Whether the body declares a type, which the C++ parser records because such
/// a body cannot always be skipped.
private func hasNestedTypeDeclarations(_ body: some SyntaxProtocol) -> Bool {
  for token in body.tokens(viewMode: .sourceAccurate) {
    switch token.tokenKind {
    case .keyword(.class), .keyword(.struct), .keyword(.enum),
      .keyword(.typealias), .keyword(.protocol):
      return true
    case .keyword(.actor), .identifier("actor"):
      return true
    default:
      break
    }
  }
  return false
}

/// The innermost function body or member list that is built on demand and
/// contains \p node, if any, found in a single walk up the tree.
private func innermostDelayableRegion(containing node: Syntax) -> Syntax? {
  // The regions of the right shape seen so far, innermost first, whose
  // context has not been ruled out yet. Each has the declaration it belongs
  // to, which need not be a node `isDelayableContextNode` accepts; this
  // matches where the `isDelayable...` functions above start their context.
  var candidates: [(region: Syntax, owningDecl: SyntaxIdentifier?)] = []
  var current: Syntax? = node
  while let node = current {
    if node.kind == .sourceFile {
      return candidates.first?.region
    }
    if !isDelayableContextNode(node) {
      // This node rules out every region below it, except one that this node
      // is the declaration of.
      candidates.removeAll { $0.owningDecl != node.id }
    }
    switch node.as(SyntaxEnum.self) {
    case .codeBlock(let body) where hasDelayableShape(body):
      candidates.append((node, owningDecl: node.parent?.id))
    case .accessorBlock(let block) where hasDelayableShape(block):
      // The accessor block is its own declaration.
      candidates.append((node, owningDecl: nil))
    case .memberBlock(let block) where hasDelayableShape(block):
      candidates.append((node, owningDecl: node.parent?.id))
    default:
      break
    }
    current = node.parent
  }
  return nil
}

/// The function bodies and member lists of a source file that ASTGen builds on
/// demand, by the offset of their `{`, which is where the C++ requests that
/// build them say they start.
final class DelayedRegions {
  private var nodes: [Int: Syntax] = [:]

  /// Record that \p node is built on demand.
  func record(_ node: some SyntaxProtocol) {
    nodes[node.positionAfterSkippingLeadingTrivia.utf8Offset] = Syntax(node)
  }

  /// The region that starts at \p position, which must have been recorded.
  func node<Node: SyntaxProtocol>(at position: AbsolutePosition, as type: Node.Type) -> Node {
    guard let node = nodes[position.utf8Offset]?.as(Node.self) else {
      preconditionFailure("no delayed \(Node.self) at offset \(position.utf8Offset)")
    }
    return node
  }
}

/// A parser or `#if` diagnostic inside a function body or member list that
/// ASTGen builds on demand, which is emitted when it is built.
struct HeldBackDiagnostic {
  var diagnostic: Diagnostic
  /// The severity to emit it with, which can differ from its own.
  var severity: DiagnosticSeverity
}

extension ExportedSourceFile {
  /// Removes from \p diagnostics each one that lies inside a region ASTGen
  /// builds on demand and holds it back with the innermost such region, to be
  /// emitted with the severity \p severity gives it.
  ///
  /// A member list contains the bodies of its members, so a diagnostic inside
  /// such a body waits for the body rather than for the member list.
  mutating func holdBackDelayedDiagnostics(
    _ diagnostics: inout [Diagnostic],
    severity: (Diagnostic) -> DiagnosticSeverity = { $0.diagMessage.severity }
  ) {
    diagnostics.removeAll { diagnostic in
      guard let region = innermostDelayableRegion(containing: diagnostic.node) else {
        return false
      }
      self.heldBackDiagnostics[region.id, default: []].append(
        HeldBackDiagnostic(diagnostic: diagnostic, severity: severity(diagnostic)))
      return true
    }
  }

  /// Emits the diagnostics held back for \p region, which is being built, and
  /// forgets them, so they are emitted only once.
  mutating func emitHeldBackDiagnostics(for region: some SyntaxProtocol, to diagEngine: BridgedDiagnosticEngine) {
    guard let heldBack = self.heldBackDiagnostics.removeValue(forKey: region.id) else {
      return
    }
    for held in heldBack {
      emitDiagnostic(
        diagnosticEngine: diagEngine,
        sourceFileBuffer: self.buffer,
        diagnostic: held.diagnostic,
        diagnosticSeverity: held.severity
      )
    }
  }
}

extension ASTGenVisitor {
  /// Attach the body of \p decl: either build it now or, when it is eligible,
  /// only record where it is.
  func attachBody(
    _ body: CodeBlockSyntax,
    to decl: BridgedDecl,
    declContext: BridgedDeclContext,
    setParsed: (BridgedBraceStmt) -> Void
  ) {
    if let delayedRegions, isDelayableFunctionBody(body) {
      delayedRegions.record(body)
      decl.setBodyDelayed(
        range: SourceRange(
          start: self.generateSourceLoc(body.leftBrace),
          end: self.generateSourceLoc(body.rightBrace)
        ),
        hasNestedTypeDeclarations: hasNestedTypeDeclarations(body)
      )
      return
    }
    // The type checker needs to know whether the body declares types even when
    // it is not delayed.
    decl.setHasNestedTypeDeclarations(hasNestedTypeDeclarations(body))
    self.ctx.recordFunctionBodyParsed()
    self.withDeclContext(declContext) {
      setParsed(self.generate(codeBlock: body))
    }
    decl.setBodyFingerprint(
      FingerprintVisitor.fingerprint(ofBody: body, configuredRegions: self.configuredRegions).bridged)
  }
}

extension ASTGenVisitor {
  /// Attach the body of the getter written as just statements in \p block.
  func attachImplicitGetterBody(
    _ block: AccessorBlockSyntax,
    items: CodeBlockItemListSyntax,
    leftBrace: SourceLoc,
    rightBrace: SourceLoc,
    to accessor: BridgedAccessorDecl
  ) {
    if let delayedRegions, isDelayableImplicitGetterBody(block) {
      delayedRegions.record(block)
      accessor.asDecl.setBodyDelayed(
        range: SourceRange(
          start: self.generateSourceLoc(block.leftBrace),
          end: self.generateSourceLoc(block.rightBrace)
        ),
        hasNestedTypeDeclarations: hasNestedTypeDeclarations(block)
      )
      return
    }
    accessor.asDecl.setHasNestedTypeDeclarations(hasNestedTypeDeclarations(block))
    self.ctx.recordFunctionBodyParsed()
    self.withDeclContext(accessor.asDeclContext) {
      accessor.setParsedBody(
        self.generateImplicitGetterBody(items, leftBrace: leftBrace, rightBrace: rightBrace))
    }
    accessor.asDecl.setBodyFingerprint(
      FingerprintVisitor.fingerprint(ofBody: block, configuredRegions: self.configuredRegions).bridged)
  }

  func generateImplicitGetterBody(
    _ items: CodeBlockItemListSyntax,
    leftBrace: SourceLoc,
    rightBrace: SourceLoc
  ) -> BridgedBraceStmt {
    BridgedBraceStmt.createParsed(
      self.ctx,
      lBraceLoc: leftBrace,
      elements: self.generate(codeBlockItemList: items).lazy.bridgedArray(in: self),
      rBraceLoc: rightBrace
    )
  }
}

/// Build the body of a function-like declaration whose body was delayed.
@_cdecl("swift_ASTGen_buildFunctionBody")
public func buildFunctionBody(
  diagEngine: BridgedDiagnosticEngine,
  sourceFilePtr: UnsafeMutableRawPointer,
  decl: BridgedDecl,
  declContext: BridgedDeclContext,
  ctx: BridgedASTContext,
  bodyStart: SourceLoc
) {
  let sourceFile = sourceFilePtr.assumingMemoryBound(to: ExportedSourceFile.self)
  guard let position = sourceFile.pointee.position(of: bodyStart) else {
    preconditionFailure("delayed function body has no location")
  }
  // A code block, or the accessor block of an implicit getter.
  let bodyNode = sourceFile.pointee.delayedRegions.node(at: position, as: Syntax.self)

  let visitor = ASTGenVisitor(
    diagnosticEngine: diagEngine,
    sourceBuffer: sourceFile.pointee.buffer,
    declContext: declContext,
    astContext: ctx,
    configuredRegions: sourceFile.pointee.configuredRegions(astContext: ctx)
  )

  sourceFile.pointee.emitHeldBackDiagnostics(for: bodyNode, to: diagEngine)

  let fingerprint = FingerprintVisitor.fingerprint(
    ofBody: bodyNode,
    configuredRegions: visitor.configuredRegions
  ).bridged

  ctx.recordFunctionBodyParsed()
  if let body = bodyNode.as(CodeBlockSyntax.self) {
    decl.setDelayedBodyParsed(visitor.generate(codeBlock: body), fingerprint: fingerprint)
  } else if let block = bodyNode.as(AccessorBlockSyntax.self),
    case .getter(let items) = block.accessors
  {
    decl.setDelayedBodyParsed(
      visitor.generateImplicitGetterBody(
        items,
        leftBrace: visitor.generateSourceLoc(block.leftBrace),
        rightBrace: visitor.generateSourceLoc(block.rightBrace)),
      fingerprint: fingerprint)
  } else {
    preconditionFailure("delayed function body is not a code block")
  }
}

/// Build the body of a function-like declaration from the text of its
/// replacement body, which lives in a buffer of its own.
///
/// \p bodyText starts at the `{` of the body and ends where the body does. The
/// diagnostics of the body come from parsing it, since the syntax tree of
/// \p sourceFilePtr holds the body it replaces.
@_cdecl("swift_ASTGen_buildReplacementFunctionBody")
public func buildReplacementFunctionBody(
  diagEngine: BridgedDiagnosticEngine,
  sourceFilePtr: UnsafeMutableRawPointer,
  decl: BridgedDecl,
  declContext: BridgedDeclContext,
  ctx: BridgedASTContext,
  bodyText: BridgedStringRef
) {
  let originalFile = sourceFilePtr.assumingMemoryBound(to: ExportedSourceFile.self)
  let buffer = UnsafeBufferPointer(start: bodyText.data, count: bodyText.count)

  var parser = Parser(
    buffer,
    swiftVersion: Parser.SwiftVersion(from: ctx),
    languageFeatures: Parser.LanguageFeatures(from: ctx)
  )
  let body = CodeBlockSyntax.parse(from: &parser)

  var bodyFile = ExportedSourceFile(
    buffer: buffer,
    moduleName: originalFile.pointee.moduleName,
    fileName: originalFile.pointee.fileName,
    syntax: Syntax(body),
    generatedKind: .replacedFunctionBody
  )
  let configuredRegions = bodyFile.configuredRegions(astContext: ctx)

  let visitor = ASTGenVisitor(
    diagnosticEngine: diagEngine,
    sourceBuffer: buffer,
    declContext: declContext,
    astContext: ctx,
    configuredRegions: configuredRegions
  )

  // Emit the diagnostics first, as for a body held back in the source file.
  let parserDiagnostics = ParseDiagnosticsGenerator.diagnostics(for: body).filter {
    configuredRegions.isActive($0.node) != .unparsed
  }
  let downgrade = originalFile.pointee.downgradePlaceholderErrorsToWarnings
  for diagnostic in parserDiagnostics {
    emitDiagnostic(
      diagnosticEngine: diagEngine,
      sourceFileBuffer: buffer,
      diagnostic: diagnostic,
      diagnosticSeverity: parserDiagnosticSeverity(
        diagnostic,
        downgradePlaceholderErrorsToWarnings: downgrade,
        isSwift6: ctx.langOpts.isLanguageModeAtLeast(major: 6, minor: 0)
      )
    )
  }
  visitor.diagnoseAll(configuredRegions.diagnostics)

  decl.setDelayedBodyParsed(
    visitor.generate(codeBlock: body),
    fingerprint: FingerprintVisitor.fingerprint(ofBody: body, configuredRegions: configuredRegions).bridged
  )
}

extension ASTGenVisitor {
  /// Generate the members of the type or extension \p decl declared by
  /// \p node, or, when eligible, only record that they are built on demand.
  func generateMembers(
    of node: some DeclGroupSyntax,
    decl: BridgedDecl,
    declContext: BridgedDeclContext,
    setParsed: (BridgedArrayRef, BridgedFingerprint) -> Void
  ) {
    let block = node.memberBlock
    if let delayedRegions, isDelayableMemberBlock(block) {
      delayedRegions.record(block)
      let contents = memberListContents(block)
      decl.setMembersDelayed(
        hasOperatorDeclarations: contents.hasOperators,
        hasNestedClassDeclarations: contents.hasNestedClasses,
        hasDerivativeDeclarations: contents.hasDerivatives
      )
      return
    }

    let members = self.withDeclContext(declContext) {
      self.generate(memberBlockItemList: block.members)
    }
    self.ctx.recordIterableDeclContextParsed()
    let fp = self.generateFingerprint(declGroup: node)
    setParsed(members.lazy.bridgedArray(in: self), fp.bridged)
  }
}

/// Build the members of a nominal type or extension whose members were delayed.
@_cdecl("swift_ASTGen_buildMembers")
public func buildMembers(
  diagEngine: BridgedDiagnosticEngine,
  sourceFilePtr: UnsafeMutableRawPointer,
  decl: BridgedDecl,
  declContext: BridgedDeclContext,
  ctx: BridgedASTContext,
  bodyStart: SourceLoc,
  outputContext: UnsafeMutableRawPointer,
  callback: @convention(c) (BridgedDecl, UnsafeMutableRawPointer) -> Void
) -> BridgedFingerprint {
  let sourceFile = sourceFilePtr.assumingMemoryBound(to: ExportedSourceFile.self)
  guard let position = sourceFile.pointee.position(of: bodyStart) else {
    preconditionFailure("delayed member list has no location")
  }
  let block = sourceFile.pointee.delayedRegions.node(at: position, as: MemberBlockSyntax.self)
  guard let declNode = block.parent?.asProtocol(DeclGroupSyntax.self) else {
    preconditionFailure("delayed member list is not in a type or extension")
  }

  let visitor = ASTGenVisitor(
    diagnosticEngine: diagEngine,
    sourceBuffer: sourceFile.pointee.buffer,
    declContext: declContext,
    astContext: ctx,
    configuredRegions: sourceFile.pointee.configuredRegions(astContext: ctx),
    delayedRegions: sourceFile.pointee.delayedRegions
  )

  sourceFile.pointee.emitHeldBackDiagnostics(for: block, to: diagEngine)

  for member in visitor.generate(memberBlockItemList: block.members) {
    callback(member, outputContext)
  }
  ctx.recordIterableDeclContextParsed()
  return visitor.generateFingerprint(declGroup: declNode).bridged
}


/// The severity to report `diagnostic` with. A specifier such as `sending`,
/// `isolated` or `_const` written before a parameter name is a warning until
/// Swift 6, which `SpecifierOnParameterName` does not know about.
func severityForParserDiagnostic(
  _ diagnostic: Diagnostic,
  default severity: DiagnosticSeverity,
  isSwift6: Bool
) -> DiagnosticSeverity {
  if !isSwift6, let message = diagnostic.diagMessage as? SpecifierOnParameterName,
    message.misplacedSpecifiers.allSatisfy({ ["sending", "isolated", "_const"].contains($0.text) })
  {
    return .warning
  }
  return severity
}
