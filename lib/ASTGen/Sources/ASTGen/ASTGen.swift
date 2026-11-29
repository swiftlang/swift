//===--- ASTGen.swift -----------------------------------------------------===//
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
import SwiftIfConfig
// Needed to use BumpPtrAllocator
@_spi(BumpPtrAllocator) @_spi(RawSyntax) @_spi(Compiler) import SwiftSyntax

import struct SwiftDiagnostics.Diagnostic

/// Little utility wrapper that lets us have some mutable state within
/// immutable structs, and is therefore pretty evil.
@propertyWrapper
class Boxed<Value> {
  var wrappedValue: Value

  init(wrappedValue: Value) {
    self.wrappedValue = wrappedValue
  }
}

/// Generate AST from ``SwiftSyntax/Syntax``.
struct ASTGenVisitor {
  let diagnosticEngine: BridgedDiagnosticEngine

  let base: UnsafeBufferPointer<UInt8>

  @Boxed private(set) var declContext: BridgedDeclContext

  /// Whether a variable declaration should skip its `TopLevelCodeDecl` wrapper;
  /// see `withTopLevelCodeSuppressed(_:)`.
  @Boxed private(set) var suppressTopLevelCode: Bool = false

  /// The exposure kinds of the `@_expose` attributes seen so far in the
  /// attribute list being generated, to diagnose duplicates.
  @Boxed var seenExposureKinds: [UInt8] = []

  /// The kinds of the `@_extern` attributes seen so far in the attribute list
  /// being generated, to diagnose duplicates.
  @Boxed var seenExternKinds: [UInt8] = []

  /// The `#if` blocks already checked for clauses following `#else`.
  @Boxed var diagnosedIfConfigs: Set<SyntaxIdentifier> = []

  /// Set when an availability specification list was diagnosed and had a
  /// specification dropped, so the condition is marked invalid.
  @Boxed var availabilitySpecListIsInvalid: Bool = false

  /// Set when a pattern binding was diagnosed as malformed while its entries
  /// were generated, so the declaration is marked invalid.
  @Boxed var patternBindingIsInvalid: Bool = false

  /// Whether the accessors being generated belong to a declaration that was
  /// already diagnosed as invalid, so they are marked invalid too.
  @Boxed var accessorsAreInvalid: Bool = false

  /// Set when the declaration attribute being generated was rejected after a
  /// diagnostic: the C++ parser gives up on the declaration then, so later
  /// checks must not report on it.
  @Boxed var rejectedDeclAttribute: Bool = false

  let ctx: BridgedASTContext

  let configuredRegions: ConfiguredRegions

  /// Where to record the function bodies and member lists that are built on
  /// demand rather than as part of generating the declaration, or `nil` if
  /// everything is built right away; see `DelayedBodies.swift`.
  let delayedRegions: DelayedRegions?

  fileprivate let allocator: SwiftSyntax.BumpPtrAllocator = .init(initialSlabSize: 256)

  init(
    diagnosticEngine: BridgedDiagnosticEngine,
    sourceBuffer: UnsafeBufferPointer<UInt8>,
    declContext: BridgedDeclContext,
    astContext: BridgedASTContext,
    configuredRegions: ConfiguredRegions,
    delayedRegions: DelayedRegions? = nil
  ) {
    self.diagnosticEngine = diagnosticEngine
    self.base = sourceBuffer
    self.declContext = declContext
    self.ctx = astContext
    self.configuredRegions = configuredRegions
    self.delayedRegions = delayedRegions
  }

  func generate(sourceFile node: SourceFileSyntax) -> [BridgedASTNode] {
    // A hashbang line is only allowed in the main file.
    if let shebang = node.shebang, self.declContext.isModuleScopeContext,
      !self.declContext.parentSourceFile.isScriptMode
    {
      self.diagnose(.lexHashbangNotAllowed, at: shebang)
    }

    // If not top-level, no need for 'TopLevelCodeDecl' treatment.
    if !self.declContext.isModuleScopeContext {
      return self.generate(codeBlockItemList: node.statements)
    } else {
      return self.generateTopLevel(codeBlockItemList: node.statements)
    }
  }

  func generateTopLevel(codeBlockItem node: CodeBlockItemSyntax) -> BridgedASTNode? {
    let parentDC = self.declContext

    func maybeTopLevelCodeDecl(body: () -> BridgedASTNode?) -> BridgedASTNode? {
      let topLevelDecl: BridgedTopLevelCodeDecl = BridgedTopLevelCodeDecl.create(self.ctx, declContext: self.declContext)
      guard let astNode = withDeclContext(topLevelDecl.asDeclContext, body) else {
        return nil
      }

      if astNode.kind == .decl {
        // If a decl is generated, discard the TopLevelCodeDecl.
        return astNode
      }

      // Diagnose top-level code in non-script files.
      if !declContext.parentSourceFile.isScriptMode {
        switch astNode.kind {
        case .stmt:
          self.diagnose(.illegalTopLevelStmt, at: node)
        case .expr:
          self.diagnose(.illegalTopLevelExpr, at: node)
        case .decl:
          fatalError("unreachable")
        }
      }

      let bodyRange = self.generateImplicitBraceRange(node)
      let body = BridgedBraceStmt.createImplicit(
        self.ctx,
        lBraceLoc: bodyRange.start,
        element: astNode,
        rBraceLoc: bodyRange.end
      )
      topLevelDecl.setBody(body: body)
      return .decl(topLevelDecl.asDecl)
    }

    switch node.item {
    case .decl(let node):
      if let node = node.as(MacroExpansionDeclSyntax.self) {
        return maybeTopLevelCodeDecl {
          switch self.maybeGenerateBuiltinPound(freestandingMacroExpansion: node) {
          case .generated(let generated):
            return generated
          case .ignored:
            /// If it is actually a macro expansion decl, it should use the parent DC.
            return self.withDeclContext(parentDC) {
              return .decl(self.generate(macroExpansionDecl: node).asDecl)
            }
          }
        }
      }
      // Regular 'decl' nodes never be a stmt or expr. No top-level code treatment.
      return self.generate(decl: node).map { .decl($0) }

    case .expr(let node):
      // A top-level statement in a script cannot begin with a closure: that is
      // ambiguous with a trailing closure.
      if declContext.parentSourceFile.isScriptMode,
        let first = node.firstToken(viewMode: .sourceAccurate), first.rawTokenKind == .leftBrace,
        first.parent?.is(ClosureExprSyntax.self) == true, !node.hasError
      {
        self.diagnose(.statementBeginsWithClosure, at: first)
      }
      return maybeTopLevelCodeDecl {
        if let node = node.as(MacroExpansionExprSyntax.self) {
          switch self.maybeGenerateBuiltinPound(freestandingMacroExpansion: node) {
          case .generated(let generated):
            return generated
          case .ignored:
            break
          }

          // In non-script files, macro expansion at top-level must be a decl.
          if !declContext.parentSourceFile.isScriptMode {
            return withDeclContext(parentDC) {
              return .decl(self.generateMacroExpansionDecl(macroExpansionExpr: node).asDecl)
            }
          }

          // Otherwise, let regular 'self.generate(expr:)' generate the macro expansions.
        }
        return .expr(self.generate(expr: node))
      }

    case .stmt(let node):
      return maybeTopLevelCodeDecl {
        return .stmt(self.generate(stmt: node))
      }
    }
  }

  func generateTopLevel(
    codeBlockItemList node: CodeBlockItemListSyntax,
    skippingLeadingExpressions: Bool = false
  ) -> [BridgedASTNode] {
    var out = [BridgedASTNode]()
    var skipping = skippingLeadingExpressions

    /// Whether a top-level 'guard' has been seen. Such a statement introduces
    /// bindings that the rest of the file can use, so every function after it has
    /// to be treated as if it were in a local context when SILGen computes
    /// captures -- otherwise SILGen skips the capture list, and a reference to one
    /// of those bindings ends up on the global path instead. `Parser::parseBraceItems`
    /// tracks the same thing as `IsFollowingGuard`.
    var isFollowingGuard = false

    visitIfConfigElements(
      node,
      of: CodeBlockItemSyntax.self,
      split: Self.splitCodeBlockItemIfConfig
    ) { element in
      // After a stray label, the C++ parser skips to the start of the next
      // statement or declaration, dropping leading expressions.
      if skipping {
        if case .expr = element.item {
          return
        }
        skipping = false
      }
      // The statements of a 'case' outside of a 'switch' belong after it.
      defer {
        if let body = element.strayCaseBody {
          out.append(contentsOf: self.generateTopLevel(codeBlockItemList: body, skippingLeadingExpressions: true))
        }
      }
      guard let item = self.generateTopLevel(codeBlockItem: element) else {
        return
      }
      if let semicolon = element.semicolon, semicolon.presence == .present, !element.item.hasError {
        item.setTrailingSemiLoc(self.generateSourceLoc(semicolon))
      }
      if isFollowingGuard, item.kind == .decl {
        item.castToDecl().setHasTopLevelLocalContextCaptures()
      }
      if element.item.isGuardStmt {
        isFollowingGuard = true
      }
      out.append(item)

      // Hoist 'VarDecl' to the block.
      if item.kind == .decl {
        withBridgedSwiftClosure { ptr in
          let d = ptr!.load(as: BridgedDecl.self)
          out.append(.decl(d))
        } call: { handle in
          item.castToDecl().forEachDeclToHoist(handle)
        }
      }
    }
    return out
  }
}

extension CodeBlockItemSyntax.Item {
  /// Whether this item is a 'guard' statement, which at file scope introduces
  /// bindings visible to everything after it.
  var isGuardStmt: Bool {
    if case .stmt(let stmt) = self {
      return stmt.is(GuardStmtSyntax.self)
    }
    return false
  }
}

extension ASTGenVisitor {
  /// Obtains a `ASTContext`-owned "identifier".
  ///
  /// If the token text is `_`, returns an empty identifier. If the token is an
  /// escaped identifier, backticks are stripped.
  @inline(__always)
  func generateIdentifier(_ token: TokenSyntax) -> Identifier {
    if token.rawTokenKind == .wildcard {
      return nil
    }
    // A name the parser had to insert, with no text, names nothing. Its text
    // is empty but not null, and `ASTContext::getIdentifier` would intern it
    // as a non-null empty identifier, which Sema then prints (e.g. "missing
    // argument label ':'"). The C++ parser leaves a missing name null. A
    // missing token that does have text, like the `AnyObject` the parser
    // substitutes for `<T: class>`, is a deliberate stand-in and is kept.
    if token.presence == .missing, token.rawText.isEmpty {
      return nil
    }
    var text = token.rawText
    if text.count > 2 && text.hasPrefix("`") && text.hasSuffix("`") {
      text = .init(rebasing: text.dropFirst().dropLast())
    }
    return self.ctx.getIdentifier(text.bridged)
  }

  /// Obtains a `ASTContext`-owned "identifier".
  ///
  /// If the `token` text is `nil`, returns an empty identifier.
  @inline(__always)
  func generateIdentifier(_ token: TokenSyntax?) -> Identifier {
    token.map(generateIdentifier(_:)) ?? nil
  }

  /// Obtains the C++ start location of the node excluding leading trivia in the
  /// source buffer.
  @inline(__always)
  func generateSourceLoc(_ node: some SyntaxProtocol) -> SourceLoc {
    SourceLoc(at: node.positionAfterSkippingLeadingTrivia, in: self.base)
  }

  /// Obtains the C++ start location of `token`.
  ///
  /// A token that ends its parent, which the parser synthesized during recovery, has a zero-width
  /// position just past the preceding token *and its trailing trivia*, which can
  /// lie beyond the construct that contains it. The C++ parser gives a token it
  /// did not find the start of the previous token it consumed
  /// (`Parser::getErrorOrMissingLoc`), which lets a construct end where its
  /// contents end, so do the same.
  @inline(__always)
  func generateSourceLoc(_ token: TokenSyntax) -> SourceLoc {
    // This applies to a missing token that ends its parent -- a closing
    // delimiter, the ':' of a `case` -- and not to one that opens a construct,
    // such as the `{` of a `switch` whose subject is another `switch`: that
    // must not move back into what precedes it.
    if token.presence == .missing,
      token.rawTokenKind != .leftParen, token.rawTokenKind != .leftBrace,
      token.rawTokenKind != .leftSquare, token.rawTokenKind != .leftAngle,
      let parent = token.parent,
      let lastInParent = parent.lastToken(viewMode: .sourceAccurate),
      lastInParent.endPosition <= token.position,
      let previous = token.previousToken(viewMode: .sourceAccurate)
    {
      return SourceLoc(at: previous.positionAfterSkippingLeadingTrivia, in: self.base)
    }
    return SourceLoc(at: token.positionAfterSkippingLeadingTrivia, in: self.base)
  }

  @inline(__always)
  func generateSourceLoc(_ token: TokenSyntax?) -> SourceLoc {
    token.map { self.generateSourceLoc($0) } ?? nil
  }

  /// Obtains the C++ start location of the node excluding leading trivia in the
  /// source buffer. If the `node` is nil returns an invalid source location.
  @inline(__always)
  func generateSourceLoc(_ node: (some SyntaxProtocol)?) -> SourceLoc {
    node.map(generateSourceLoc(_:)) ?? nil
  }

  /// The end location for a brace-delimited construct: the '}' if the parser
  /// saw one, and otherwise the end of the last token that is actually present.
  ///
  /// A '}' the parser synthesized during recovery still has a position -- a
  /// zero-width one just past the preceding token *and its trailing trivia* --
  /// which for an unterminated construct lands beyond everything it contains,
  /// and sometimes inside whatever follows. Using it makes the construct's range
  /// exceed its contents, so its own child scopes fall outside it and ASTScope
  /// and the availability-scope builder reject the result. The C++ parser ends
  /// the range at the last token it consumed.
  func generateRBraceLoc(_ rightBrace: TokenSyntax, of node: some SyntaxProtocol) -> SourceLoc {
    let loc = self.generateSourceLocIfPresent(rightBrace)
    if loc != nil {
      return loc
    }
    if let lastPresent = node.lastToken(viewMode: .sourceAccurate) {
      return self.generateSourceLoc(lastPresent)
    }
    // Nothing in the construct is present -- `if c { } else` gives an 'else' body
    // with neither brace nor contents. Collapse to the construct's own start,
    // which is where the '{' was synthesized, so that the range stays a valid
    // zero-width point: a range with one valid and one invalid endpoint is itself
    // an assertion failure.
    return self.generateSourceLoc(node)
  }

  /// The location of a closing parenthesis or bracket, which may have been
  /// synthesized: see `generateRBraceLoc(_:of:)`.
  func generateClosingDelimiterLoc(_ token: TokenSyntax, of node: some SyntaxProtocol) -> SourceLoc {
    self.generateRBraceLoc(token, of: node)
  }

  /// Obtains the C++ start location of `token`, or an invalid location if the
  /// parser synthesized it during recovery.
  ///
  /// A missing token still has a position -- a zero-width one where the token
  /// would have gone -- so `generateSourceLoc` returns a valid location for it.
  /// That position can fall outside the enclosing node's range, which makes any
  /// AST range built from it inconsistent with its parent's. Use this wherever
  /// the C++ parser would have left the corresponding `SourceLoc` default
  /// because it never consumed a token.
  @inline(__always)
  func generateSourceLocIfPresent(_ token: TokenSyntax?) -> SourceLoc {
    guard let token, token.presence == .present else {
      return nil
    }
    return self.generateSourceLoc(token)
  }

  /// Obtains a pair of an `ASTContext`-owned identifier and a C++ source
  /// location from `token`.
  @inline(__always)
  func generateIdentifierAndSourceLoc(_ token: TokenSyntax) -> (
    identifier: Identifier, sourceLoc: SourceLoc
  ) {
    return (
      self.generateIdentifier(token),
      self.generateSourceLoc(token)
    )
  }

  /// Obtains a pair of an `ASTContext`-owned identifier and a C++ source
  /// location from `token`.
  /// If `token` is `nil`, returns a pair of an empty identifier and an invalid
  /// source location.
  @inline(__always)
  func generateIdentifierAndSourceLoc(_ token: TokenSyntax?) -> (
    identifier: Identifier, sourceLoc: SourceLoc
  ) {
    token.map(generateIdentifierAndSourceLoc(_:)) ?? (nil, nil)
  }

  /// Obtains a pair of bridged identifier and the bridged source location.
  @inline(__always)
  func generateLocatedIdentifier(_ token: TokenSyntax) -> BridgedLocatedIdentifier {
    BridgedLocatedIdentifier(
      name: self.generateIdentifier(token),
      nameLoc: self.generateSourceLoc(token)
    )
  }

  /// Obtains the bridged declaration based name and bridged source location from a token.
  func generateDeclBaseName(_ token: TokenSyntax) -> (baseName: DeclBaseName, sourceLoc: SourceLoc) {
    let baseName: DeclBaseName
    switch token.keywordKind {
    case .`init`:
      baseName = .createConstructor()
    case .deinit:
      baseName = .createDestructor()
    case .subscript:
      baseName = .createSubscript()
    default:
      baseName = .init(self.generateIdentifier(token))
    }
    let baseNameLoc = self.generateSourceLoc(token)
    return (baseName, baseNameLoc)
  }

  /// Obtains the bridged module name and bridged source location from a module selector.
  func generateModuleSelector(_ node: ModuleSelectorSyntax?) -> (moduleName: Identifier, sourceLoc: SourceLoc) {
    let moduleName = self.self.generateIdentifierAndSourceLoc(node?.moduleName)
    return (moduleName: moduleName.identifier, sourceLoc: moduleName.sourceLoc)
  }

  func generateDeclNameRef(
    moduleSelector: ModuleSelectorSyntax?,
    baseName: TokenSyntax,
    arguments: DeclNameArgumentsSyntax? = nil
  ) -> (name: BridgedDeclNameRef, loc: BridgedDeclNameLoc) {
    let moduleSelectorLoc = self.generateModuleSelector(moduleSelector)
    let baseNameLoc = self.generateDeclBaseName(baseName)

    // Create the name itself.
    let nameRef: BridgedDeclNameRef
    if let arguments {
      let bridgedLabels: BridgedArrayRef
      if arguments.arguments.isEmpty {
        bridgedLabels = BridgedArrayRef()
      } else {
        for argument in arguments.arguments {
          self.diagnoseUnnecessarilyEscapedLabel(argument.name)
        }
        let labels = arguments.arguments.lazy.map {
          self.generateIdentifier($0.name)
        }
        bridgedLabels = labels.bridgedArray(in: self)
      }
      nameRef = .createParsed(
        self.ctx,
        moduleSelector: moduleSelectorLoc.moduleName,
        baseName: baseNameLoc.baseName,
        argumentLabels: bridgedLabels
      )
    } else {
      nameRef = .createParsed(self.ctx, moduleSelector: moduleSelectorLoc.moduleName, baseName: baseNameLoc.baseName)
    }

    // Create the location. Complication: if the argument list has no labels, the paren locs aren't provided either.
    // FIXME: This is silly but I'm pretty sure it's load-bearing.
    let nameLoc: BridgedDeclNameLoc
    if let arguments, !arguments.arguments.isEmpty {
      let labelLocs = arguments.arguments.lazy.map {
        self.generateSourceLoc($0.name)
      }
      let bridgedLabelLocs = labelLocs.bridgedArray(in: self)

      nameLoc = .createParsed(
        self.ctx,
        moduleSelectorLoc: moduleSelectorLoc.sourceLoc,
        baseNameLoc: baseNameLoc.sourceLoc,
        lParenLoc: self.generateSourceLoc(arguments.leftParen),
        argumentLabelLocs: bridgedLabelLocs,
        rParenLoc: self.generateSourceLoc(arguments.rightParen)
      )
    } else {
      nameLoc = .createParsed(
        self.ctx,
        moduleSelectorLoc: moduleSelectorLoc.sourceLoc,
        baseNameLoc: baseNameLoc.sourceLoc
      )
    }

    return (name: nameRef, loc: nameLoc)
  }

  /// Obtains a C++ source range from a pair of token nodes.
  @inline(__always)
  func generateSourceRange(start: TokenSyntax, end: TokenSyntax) -> SourceRange {
    .init(
      start: self.generateSourceLoc(start),
      end: self.generateSourceLoc(end)
    )
  }

  /// Obtains the C++ source range of a syntax node.
  @inline(__always)
  func generateSourceRange(_ node: some SyntaxProtocol) -> SourceRange {
    guard let start = node.firstToken(viewMode: .sourceAccurate) else {
      return .init()
    }
    return generateSourceRange(start: start, end: node.lastToken(viewMode: .sourceAccurate)!)
  }

  /// Obtains the C++ source range of a syntax node.
  @inline(__always)
  func generateSourceRange(_ node: (some SyntaxProtocol)?) -> SourceRange {
    guard let node = node else {
      return .init()
    }
    return generateSourceRange(node)
  }

  /// Obtains the C++ source range of a syntax node.
  /// Unlike `generateSourceRange(_:)`, this correctly emulates the string/regex literal token `SourceLoc` in AST.
  func generateImplicitBraceRange(_ node: some SyntaxProtocol) -> SourceRange {
    let loc = self.generateSourceLoc(node)
    if let endTok = node.lastToken(viewMode: .sourceAccurate) {
      switch endTok.parent?.kind {
      case .stringLiteralExpr, .regexLiteralExpr:
        // string/regex literal are single token in AST.
        return .init(start: loc, end: self.generateSourceLoc(endTok.parent))
      default:
        return .init(start: loc, end: self.generateSourceLoc(endTok))
      }
    } else {
      return .init(start:loc, end: loc)
    }
  }

  /// Obtains a C++ character source range.
  @inline(__always)
  func generateCharSourceRange(start: AbsolutePosition, length: SourceLength) -> CharSourceRange {
    .init(
      start: SourceLoc(at: start, in: self.base),
      byteLength: UInt32(length.utf8Length)
    )
  }

  /// Extract `SyntaxText` of the node.
  @inline(__always)
  func extractRawText(_ node: some SyntaxProtocol) -> SyntaxText {
    SyntaxText(
      baseAddress: self.base.baseAddress! + node.positionAfterSkippingLeadingTrivia.utf8Offset,
      count: node.trimmedLength.utf8Length
    )
  }
}

extension ASTGenVisitor {
  /// Replaces the current declaration context with `declContext` for the duration of its execution, and calls `body`.
  @inline(__always)
  func withDeclContext<T>(_ declContext: BridgedDeclContext, _ body: () -> T) -> T {
    let oldDeclContext = self.declContext
    self.declContext = declContext
    defer {
      self.declContext = oldDeclContext
    }
    return body()
  }

  /// Run `body` with top-level-code wrapping of variable declarations
  /// suppressed, e.g., for declarations in a generated buffer.
  func withTopLevelCodeSuppressed<T>(_ body: () -> T) -> T {
    let old = self.suppressTopLevelCode
    self.suppressTopLevelCode = true
    defer {
      self.suppressTopLevelCode = old
    }
    return body()
  }
}

// Forwarding overloads that take optional syntax nodes. These are defined on demand to achieve a consistent
// 'self.generate(foo: FooSyntax)' recursion pattern between optional and non-optional inputs.
extension ASTGenVisitor {
  @inline(__always)
  func generate(type node: TypeSyntax?) -> BridgedNullableTypeRepr {
    node.map(generate(type:)).asNullable
  }

  @inline(__always)
  func generate(expr node: ExprSyntax?) -> BridgedNullableExpr {
    node.map(generate(expr:)).asNullable
  }

  @inline(__always)
  func generate(pattern node: PatternSyntax?) -> BridgedNullablePattern {
    node.map(generate(pattern:)).asNullable
  }

  @inline(__always)
  func generate(genericParameterClause node: GenericParameterClauseSyntax?) -> BridgedNullableGenericParamList {
    // Drop an empty parameter list, e.g. the one recovery produces for
    // `struct S< {}`. The C++ parser yields no list at all in that case, and
    // downstream code asserts that a GenericParamList has at least one
    // parameter ("Parsed an empty generic parameter list?").
    guard let node, !node.parameters.isEmpty else {
      return nil
    }
    return Optional(self.generate(genericParameterClause: node)).asNullable
  }

  @inline(__always)
  func generate(genericWhereClause node: GenericWhereClauseSyntax?) -> BridgedNullableTrailingWhereClause {
    node.map(generate(genericWhereClause:)).asNullable
  }

  @inline(__always)
  func generate(enumCaseParameterClause node: EnumCaseParameterClauseSyntax?) -> BridgedNullableParameterList {
    node.map(generate(enumCaseParameterClause:)).asNullable
  }

  @inline(__always)
  func generate(accessorParameters node: AccessorParametersSyntax?) -> BridgedNullableParameterList {
    node.map(generate(accessorParameters:)).asNullable
  }

  @inline(__always)
  func generate(
    inheritedTypeList node: InheritedTypeListSyntax?,
    allowClassRequirement: Bool = false,
    allowAnyObject: Bool = false
  ) -> BridgedArrayRef {
    node.map {
      generate(inheritedTypeList: $0, allowClassRequirement: allowClassRequirement, allowAnyObject: allowAnyObject)
    } ?? .init()
  }

  @inline(__always)
  func generate(precedenceGroupNameList node: PrecedenceGroupNameListSyntax?) -> BridgedArrayRef {
    node.map(generate(precedenceGroupNameList:)) ?? .init()
  }
}

extension Collection {
  /// Like ``Sequence.compactMap(_:)``, but returns a `BridgedArrayRef` with a lifetime tied to that of `astgen`.
  ///
  /// - Note: The purpose of this method is to make up for the performance toll of calling ``Collection.bridgedArray``
  ///   on a ``LazyFilterSequence`` due to the `count` access.
  func compactMap<T>(in astgen: ASTGenVisitor, _ transform: (Element) -> T?) -> BridgedArrayRef {
    if self.isEmpty {
      return .init()
    }

    let baseAddress = astgen.allocator.allocate(T.self, count: self.count).baseAddress!
    var initializedCount = 0
    do {
      // A loop instead of `initialize(from: self.lazy.compactMap(transform))` because we aren't
      // doing a great job optimizing the latter.
      var currentAddress = baseAddress
      for element in self {
        guard let transformed = transform(element) else {
          continue
        }

        currentAddress.initialize(to: transformed)
        currentAddress += 1
        initializedCount += 1
      }
    }

    // Elements the transform dropped leave their slots uninitialized, so the
    // array is only as long as what was initialized.
    return .init(data: baseAddress, count: initializedCount)
  }
}

extension CollectionOfOne {
  /// Returns a single element as a `BridgedArrayRef` with a lifetime tied to that of `astgen`.
  func bridgedArray(in astgen: ASTGenVisitor) -> BridgedArrayRef {
    let buffer = astgen.allocator.allocate(Element.self, count: 1)
    _ = buffer.initialize(from: self)
    return .init(data: buffer.baseAddress, count: 1)
  }
}

extension LazyCollectionProtocol {
  /// Returns a copy of the collection's elements as a `BridgedArrayRef` with a lifetime tied to that of `astgen`.
  func bridgedArray(in astgen: ASTGenVisitor) -> BridgedArrayRef {
    if self.isEmpty {
      return .init()
    }

    let buffer = astgen.allocator.allocate(Element.self, count: self.count)
    _ = buffer.initialize(from: self)

    return .init(data: buffer.baseAddress, count: self.count)
  }
}

// 'ReversedCollection' does not conform to 'LazyCollectionProtocol', and cannot here because it only
// conditionally conforms to 'LazySequenceProtocol' in the standard library.
// FIXME: We could make it conform unconditionally
extension ReversedCollection {
  /// Returns a copy of the collection's elements as a `BridgedArrayRef` with a lifetime tied to that of `astgen`.
  @inline(__always)
  func bridgedArray(in astgen: ASTGenVisitor) -> BridgedArrayRef {
    self.lazy.bridgedArray(in: astgen)
  }
}

extension Optional where Wrapped: LazyCollectionProtocol {
  /// Returns a copy of the collection's elements as a `BridgedArrayRef` with a lifetime tied to that of `astgen`.
  @inline(__always)
  func bridgedArray(in astgen: ASTGenVisitor) -> BridgedArrayRef {
    guard let self else {
      return .init()
    }

    return self.bridgedArray(in: astgen)
  }
}

extension TokenSyntax {
  /// Get `Keyword` kind if the token is a keyword.
  var keywordKind: Keyword? {
    // Performance note:
    // This is faster than `token.tokenKind == .keyword(.true)` because
    // `TokenKind.tokenKind` may instantiate `Swift.String`.
    // That being said, `SwiftSyntax.Keyword` is a non-SPI public type, so it
    // cannot be `@frozen`. Also `Keyword(_:SyntaxText)` itself is heavier than
    // simple `token.rawText == "true"`.
    // We should ensure `token.keywordKind == .true` is optimized out to
    // a simple `cmp` instruction.
    guard rawTokenKind == .keyword else {
      return nil
    }
    return Keyword(self.rawText)
  }
}

/// Generate AST nodes for all top-level entities in the given source file.
@_cdecl("swift_ASTGen_buildTopLevelASTNodes")
public func buildTopLevelASTNodes(
  diagEngine: BridgedDiagnosticEngine,
  sourceFilePtr: UnsafeMutableRawPointer,
  dc: BridgedDeclContext,
  attachedDecl: BridgedNullableDecl,
  ctx: BridgedASTContext,
  delayFunctionBodies: CInt,
  outputContext: UnsafeMutableRawPointer,
  callback: @convention(c) (BridgedASTNode, UnsafeMutableRawPointer) -> Void
) {
  let sourceFile = sourceFilePtr.assumingMemoryBound(to: ExportedSourceFile.self)
  let visitor = ASTGenVisitor(
    diagnosticEngine: diagEngine,
    sourceBuffer: sourceFile.pointee.buffer,
    declContext: dc,
    astContext: ctx,
    configuredRegions: sourceFile.pointee.configuredRegions(astContext: ctx),
    delayedRegions: delayFunctionBodies != 0 ? sourceFile.pointee.delayedRegions : nil
  )

  // A generated buffer is never a script-mode main file, whatever the enclosing
  // declaration's file is, so a variable declaration in it is not top-level code.
  // The C++ parser gets this from `allowTopLevelCode()`, i.e. the kind of the
  // SourceFile it is parsing. Statements *are* still wrapped, matching the C++
  // parser's `IsTopLevel` handling, which does not consult `allowTopLevelCode()`.
  let isGeneratedBuffer = sourceFile.pointee.generatedKind != .none

  func generateTopLevelNodes(_ body: () -> Void) {
    if isGeneratedBuffer {
      visitor.withTopLevelCodeSuppressed(body)
    } else {
      body()
    }
  }

  switch sourceFile.pointee.syntax.as(SyntaxEnum.self) {
  case .sourceFile(let node):
    generateTopLevelNodes {
      for elem in visitor.generate(sourceFile: node) {
        callback(elem, outputContext)
      }
    }

  case .memberBlockItemListFile(let node):
    for elem in visitor.generate(memberBlockItemList: node.members) {
      callback(.decl(elem), outputContext)
    }

  case .codeBlockFile(let node):
    let block = visitor.generate(codeBlock: node.body)
    callback(.stmt(block.asStmt), outputContext)

  case .attributeClauseFile(let node):
    let decl = visitor.generate(generatedAttributeClauseFile: node)
    callback(.decl(decl), outputContext)

  case .accessorBlockFile(let node):
    // For 'accessor' macro, 'attachedDecl' must be a 'AbstractStorageDecl'.
    let storage = BridgedAbstractStorageDecl(raw: attachedDecl.raw!)

    for elem in visitor.generate(accessorBlockFile: node, for: storage) {
      callback(.decl(elem.asDecl), outputContext)
    }

  default:
    fatalError("invalid syntax for a source file")
  }

  // Diagnose any errors from evaluating #ifs. Those inside a body that is built
  // on demand are held back until the body is.
  // A `#if` without a condition is reported where the C++ parser does, for
  // every one of them: the evaluator only sees those that are not nested in a
  // region it has already given up on.
  func isMissingCondition(_ diagnostic: Diagnostic) -> Bool {
    diagnostic.node.is(MissingExprSyntax.self)
  }
  var configDiagnostics = visitor.configuredRegions.diagnostics.filter { !isMissingCondition($0) }
  if delayFunctionBodies != 0 {
    sourceFile.pointee.holdBackDelayedDiagnostics(&configDiagnostics)
  }
  visitor.diagnoseAll(configDiagnostics)
  visitor.diagnoseIncompleteConditions(in: Syntax(sourceFile.pointee.syntax))
}

private final class IncompleteConditionFinder: SyntaxVisitor {
  var directives: [TokenSyntax] = []

  override func visit(_ node: IfConfigClauseSyntax) -> SyntaxVisitorContinueKind {
    if node.condition?.is(MissingExprSyntax.self) == true, node.poundKeyword.presence == .present {
      directives.append(node.poundKeyword)
    }
    return .visitChildren
  }
}

extension ASTGenVisitor {
  /// Diagnose each `#if` or `#elseif` that has no condition.
  func diagnoseIncompleteConditions(in root: Syntax) {
    let finder = IncompleteConditionFinder(viewMode: .sourceAccurate)
    finder.walk(root)
    for directive in finder.directives {
      self.diagnose(
        .incompleteConditionalCompilationDirective,
        at: SourceLoc(at: directive.endPositionBeforeTrailingTrivia, in: self.base)
      )
    }
  }
}

/// Whether the given attribute list contains an '@main'-style attribute.
private func hasMainTypeAttr(
  _ attributes: AttributeListSyntax,
  configuredRegions: ConfiguredRegions
) -> Bool {
  attributes.contains { element in
    switch element {
    case .ifConfigDecl(let ifConfigDecl):
      guard let activeClause = configuredRegions.activeClause(for: ifConfigDecl),
        let activeElements = activeClause.elements?.as(AttributeListSyntax.self)
      else {
        return false
      }
      return hasMainTypeAttr(activeElements, configuredRegions: configuredRegions)

    case .attribute(let attribute):
      guard let identTy = attribute.attributeName.as(IdentifierTypeSyntax.self),
        identTy.moduleSelector == nil
      else {
        return false
      }
      let kind = BridgedOptionalDeclAttrKind(from: identTy.name.rawText.bridged)
      guard kind.hasValue else {
        return false
      }
      switch kind.value {
      case .MainType, .NSApplicationMain, .UIApplicationMain:
        return true
      default:
        return false
      }
    }
  }
}

private final class MainTypeDeclFinder: SyntaxAnyVisitor {
  let configuredRegions: ConfiguredRegions
  var foundMainTypeDecl = false

  init(configuredRegions: ConfiguredRegions) {
    self.configuredRegions = configuredRegions
    super.init(viewMode: .sourceAccurate)
  }

  override func visitAny(_ node: Syntax) -> SyntaxVisitorContinueKind {
    if foundMainTypeDecl {
      return .skipChildren
    }

    if let ifConfigDecl = node.as(IfConfigDeclSyntax.self) {
      if let activeElements = configuredRegions.activeClause(for: ifConfigDecl)?.elements {
        self.walk(activeElements)
      }
      return .skipChildren
    }

    if let declGroup = node.asProtocol(DeclGroupSyntax.self),
      hasMainTypeAttr(declGroup.attributes, configuredRegions: configuredRegions)
    {
      foundMainTypeDecl = true
      return .skipChildren
    }

    return .visitChildren
  }
}

/// Whether the given code block items declare a type annotated with an
/// '@main'-style attribute.
private func hasMainTypeDecl(
  _ items: CodeBlockItemListSyntax,
  configuredRegions: ConfiguredRegions
) -> Bool {
  let finder = MainTypeDeclFinder(configuredRegions: configuredRegions)
  finder.walk(items)
  return finder.foundMainTypeDecl
}

/// Determine whether the given source file declares a top-level type annotated
/// with an '@main'-style attribute.
@_cdecl("swift_ASTGen_sourceFileHasMainTypeDecl")
public func sourceFileHasMainTypeDecl(
  astContext: BridgedASTContext,
  sourceFilePtr: UnsafeMutableRawPointer
) -> Bool {
  let sourceFile = sourceFilePtr.bindMemory(to: ExportedSourceFile.self, capacity: 1)
  guard let node = sourceFile.pointee.syntax.as(SourceFileSyntax.self) else {
    return false
  }
  return hasMainTypeDecl(
    node.statements,
    configuredRegions: sourceFile.pointee.configuredRegions(astContext: astContext)
  )
}
