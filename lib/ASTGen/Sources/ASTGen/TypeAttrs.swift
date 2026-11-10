//===--- TypeAttrs.swift --------------------------------------------------===//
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
import SwiftDiagnostics
@_spi(Diagnostics) import SwiftParser
@_spi(ExperimentalLanguageFeatures) @_spi(RawSyntax) import SwiftSyntax

extension ASTGenVisitor {
  func generateTypeAttributes(_ node: some WithAttributesSyntax) -> [BridgedTypeOrCustomAttr] {
    var attrs: [BridgedTypeOrCustomAttr] = []
    visitIfConfigElements(node.attributes, of: AttributeSyntax.self) { element in
      switch element {
      case .ifConfigDecl(let ifConfigDecl):
        return .ifConfigDecl(ifConfigDecl)
      case .attribute(let attribute):
        return .underlying(attribute)
      }
    } body: { attribute in
      if let attr = self.generateTypeAttribute(attribute: attribute) {
        attrs.append(attr)
      }
    }
    return attrs
  }

  func generateTypeAttribute(attribute node: AttributeSyntax) -> BridgedTypeOrCustomAttr? {
    if let identTy = node.attributeName.as(IdentifierTypeSyntax.self) {
      let attrName = identTy.name.rawText
      let attrKind: swift.TypeAttrKind?
      do {
        let bridgedOptional = BridgedOptionalTypeAttrKind(from: attrName.bridged)
        attrKind = if bridgedOptional.hasValue {
          bridgedOptional.value
        } else {
          nil
        }
      }

      switch attrKind {
      // Simple type attributes.
      case .Autoclosure,
        .Addressable,
        .Concurrent,
        .Escaping,
        .NoEscape,
        .NoDerivative,
        .Async,
        .Sendable,
        .Retroactive,
        .Reparented,
        .Unchecked,
        .Unsafe,
        .Preconcurrency,
        .Local,
        .NoMetadata,
        .Nonisolated,
        .Once,
        .PackGuaranteed,
        .PackInout,
        .PackOut,
        .PackOwned,
        .Pseudogeneric,
        .Yields,
        .YieldMany,
        .YieldOnce,
        .YieldOnce2,
        .Thin,
        .Thick,
        .Unimplementable:
        return self.generateSimpleTypeAttr(attribute: node, kind: attrKind!)
          .map(BridgedTypeOrCustomAttr.typeAttr(_:))

      case .Convention:
        return (self.generateConventionTypeAttr(attribute: node)?.asTypeAttribute)
          .map(BridgedTypeOrCustomAttr.typeAttr(_:))
      case .Differentiable:
        return (self.generateDifferentiableTypeAttr(attribute: node)?.asTypeAttribute)
          .map(BridgedTypeOrCustomAttr.typeAttr(_:))
      case .Lifetime:
        return (self.generateLifetimeTypeAttr(attribute: node)?.asTypeAttribute)
          .map(BridgedTypeOrCustomAttr.typeAttr(_:))
      case .OpaqueReturnTypeOf:
        return (self.generateOpaqueReturnTypeOfTypeAttr(attribute: node)?.asTypeAttribute)
          .map(BridgedTypeOrCustomAttr.typeAttr(_:))
      case .Isolated:
        return (self.generateIsolatedTypeAttr(attribute: node)?.asTypeAttribute)
          .map(BridgedTypeOrCustomAttr.typeAttr(_:))
      case .Callable:
        return (self.generateCallableTypeAttr(attribute: node)?.asTypeAttribute)
          .map(BridgedTypeOrCustomAttr.typeAttr(_:))

      case .Scoped:
        return (self.generateScopedTypeAttr(attribute: node)?.asTypeAttribute)
          .map(BridgedTypeOrCustomAttr.typeAttr(_:))
      case .ScopeParams:
        return (self.generateScopeParamsTypeAttr(attribute: node)?.asTypeAttribute)
          .map(BridgedTypeOrCustomAttr.typeAttr(_:))
      case .AccessScope:
        return (self.generateAccessScopeTypeAttr(attribute: node)?.asTypeAttribute)
          .map(BridgedTypeOrCustomAttr.typeAttr(_:))

      // SIL type attributes are not supported.
      case .Autoreleased,
        .BlockStorage,
        .Box,
        .CalleeGuaranteed,
        .CalleeOwned,
        .CapturesGenerics,
        .Direct,
        .DynamicSelf,
        .Error,
        .ErrorIndirect,
        .ErrorUnowned,
        .Guaranteed,
        .GuaranteedAddress,
        .In,
        .InConstant,
        .InGuaranteed,
        .InCXX,
        .Inout,
        .InoutAliasable,
        .MoveOnly,
        .ObjCMetatype,
        .Opened,
        .Out,
        .Owned,
        .PackElement,
        .SILIsolated,
        .SILUnmanaged,
        .SILUnowned,
        .SILWeak,
        .SILSending,
        .SILImplicitLeadingParam,
        .CallerIsolated,
        .UnownedInnerPointer:
        // These spellings exist only in SIL, and ASTGen never parses a SIL file
        // (`shouldParseViaASTGen` refuses `SourceFileKind::SIL`), so reaching one
        // here means it was written in ordinary Swift. The C++ parser does not
        // recognize SIL-only type attributes outside SIL either, and reports them
        // as unknown at the '@'.
        self.diagnose(
          .unknown_attr_name(node.attributeName.trimmedDescription),
          at: node.atSign
        )
        return nil

      case nil:
        // A declaration attribute written in a type: the attribute belongs on the
        // declaration, which the C++ parser says, rather than reporting an
        // unknown type attribute or a missing custom attribute.
        if BridgedOptionalDeclAttrKind(from: attrName.bridged).hasValue {
          self.diagnose(
            .decl_attribute_applied_to_type,
            at: node.attributeName,
            fixIts: [self.tidyRemovalFixIt(node)]
          )
          return nil
        }
        // Not a builtin type attribute. Fall back to CustomAttr
        break;
      }
    }

    if let customAttr = self.generateCustomAttr(attribute: node) {
      return .customAttr(customAttr)
    }
    return nil
  }

  func generateSimpleTypeAttr(attribute node: AttributeSyntax, kind: swift.TypeAttrKind) -> BridgedTypeAttribute? {
    // TODO: Diagnose extraneous arguments.
    return BridgedTypeAttribute.createSimple(
      self.ctx,
      kind: kind,
      atLoc: self.generateSourceLoc(node.atSign),
      nameLoc: self.generateSourceLoc(node.attributeName)
    )
  }

  /// E.g.
  ///   ```
  ///   @convention(c)
  ///   @convention(c, cType: "int (*)(int)")
  ///   ```
  func generateConventionTypeAttr(attribute node: AttributeSyntax) -> BridgedConventionTypeAttr? {
    // `@convention(c, )` and `@convention(c, cType)` are accepted by the parser
    // but the C++ parser requires a `cType: "..."` argument after the comma.
    if let all = node.arguments?.as(LabeledExprListSyntax.self), let rightParen = node.rightParen {
      if all.count == 1, let comma = all.first?.trailingComma {
        let next = comma.nextToken(viewMode: .sourceAccurate) ?? rightParen
        self.diagnose(.convention_attribute_ctype_expected_label, at: next)
        return nil
      }
      if all.count == 2, let second = all.last, second.label == nil,
        second.expression.as(DeclReferenceExprSyntax.self)?.baseName.text == "cType"
      {
        self.diagnose(.convention_attribute_ctype_expected_colon, at: rightParen)
        return nil
      }
    }
    return self.generateWithLabeledExprListArguments(attribute: node) { args in
      let nameAndLoc: (name: _, loc: _)? =  self.generateConsumingPlainIdentifierAttrOption(args: &args) {
        (ctx.allocateCopy(string: $0.rawText.bridged), self.generateSourceLoc($0))
      }
      guard let nameAndLoc else {
        return nil
      }

      let typeNameLoc: SourceLoc
      let cTypeName: BridgedStringRef?
      if !args.isEmpty {
        typeNameLoc = self.generateSourceLoc(args.first?.expression)
        cTypeName = self.generateConsumingSimpleStringLiteralAttrOption(args: &args, label: "cType")
        guard cTypeName != nil else {
          return nil
        }
      } else {
        typeNameLoc = nil
        cTypeName = nil
      }

      // `@convention(witness_method: <protocol-name>)` is for SIL only.
      let witnessMethodProtocol: BridgedDeclNameRef = BridgedDeclNameRef()

      return .createParsed(
        self.ctx,
        atLoc: self.generateSourceLoc(node.atSign),
        nameLoc: self.generateSourceLoc(node.attributeName),
        parensRange: self.generateAttrParensRange(attribute: node),
        name: nameAndLoc.name,
        nameLoc: nameAndLoc.loc,
        witnessMethodProtocol: witnessMethodProtocol,
        clangType: cTypeName ?? BridgedStringRef(),
        clangTypeLoc: typeNameLoc
      )
    }
  }

  func generateDifferentiableTypeAttr(attribute node: AttributeSyntax) -> BridgedDifferentiableTypeAttr? {
    // Mirrors `parseDifferentiableTypeAttributeArgument` and its caller in
    // ParseDecl.cpp: an unknown or unsupported kind is an error, while omitting
    // the kind entirely is only a warning and means 'reverse'.
    var differentiability: BridgedDifferentiabilityKind = .normal
    var differentiabilityLoc: SourceLoc = nil

    if let args = node.arguments {
      guard let args = args.as(DifferentiableAttributeArgumentsSyntax.self),
        let kindSpecifier = args.kindSpecifier
      else {
        // Malformed argument clause; the parser has already diagnosed it.
        return nil
      }

      // The kind is the only argument: a comma, trailing or not, is not
      // expected.
      if let comma = args.kindSpecifierComma, !node.hasError {
        self.diagnose(.attr_expected_rparen(node.attributeName.trimmedDescription, false), at: comma)
        return nil
      }

      differentiability = self.generateDifferentiabilityKind(text: kindSpecifier.rawText)
      differentiabilityLoc = self.generateSourceLoc(kindSpecifier)
      let kindText = String(syntaxText: kindSpecifier.rawText)
      let replaceWithReverse = CompilerDiagnosticFixIt(
        replace: self.generateCharSourceRange(kindSpecifier),
        with: "reverse"
      )

      switch differentiability {
      case .nonDifferentiable:
        self.diagnose(
          .attr_differentiable_unknown_kind(kindText),
          at: kindSpecifier,
          fixIts: [replaceWithReverse]
        )
        return nil
      case .forward:
        // Only 'reverse' is formally supported today. '_linear' works for
        // testing purposes. '_forward' is rejected.
        self.diagnose(
          .attr_differentiable_kind_not_supported(kindText),
          at: kindSpecifier,
          fixIts: [replaceWithReverse]
        )
        return nil
      default:
        break
      }

      // Anything between the kind and the ')' is extra; the parser records it as
      // unexpected code and has already diagnosed it. The C++ parser likewise
      // builds the attribute and lets the surrounding parse report the leftovers.
    }

    if differentiability == .normal {
      // Bare '@differentiable' means 'reverse', with a deprecation warning.
      let insertReverse = CompilerDiagnosticFixIt(
        replace: self.generateCharSourceRange(
          start: node.attributeName.endPositionBeforeTrailingTrivia,
          length: SourceLength(utf8Length: 0)
        ),
        with: "(reverse)"
      )
      self.diagnose(
        .attr_differentiable_expected_reverse,
        at: node.attributeName,
        fixIts: [insertReverse]
      )
      differentiability = .reverse
    }

    return .createParsed(
      self.ctx,
      atLoc: self.generateSourceLoc(node.atSign),
      nameLoc: self.generateSourceLoc(node.attributeName),
      parensRange: self.generateAttrParensRange(attribute: node),
      kind: differentiability,
      kindLoc: differentiabilityLoc
    )
  }

  func generateLifetimeTypeAttr(attribute node: AttributeSyntax) -> BridgedLifetimeTypeAttr? {
    guard let entry = self.generateLifetimeEntry(attribute: node, allowIndices: true) else {
      return nil
    }

    return .createParsed(
      self.ctx,
      atLoc: self.generateSourceLoc(node.atSign),
      nameLoc: self.generateSourceLoc(node.attributeName),
      parensRange: self.generateAttrParensRange(attribute: node),
      entry: entry
    )
  }
  
  func generateIsolatedTypeAttr(attribute node: AttributeSyntax) -> BridgedIsolatedTypeAttr? {
    let isolationKindLoc = self.generateSourceLoc(node.arguments)
    let isolationKind: BridgedIsolatedTypeAttrIsolationKind? = self.generateSingleAttrOption(
      attribute: node,
      {
        switch $0.rawText {
        case "any": return .dynamicIsolation
        default:
          self.diagnose(
            .attr_isolated_expected_kind,
            at: $0,
            fixIts: [.init(replace: self.generateCharSourceRange($0), with: "any")]
          )
          return nil
        }
      }
    )
    guard let isolationKind else {
      return nil
    }

    return .createParsed(
      self.ctx,
      atLoc: self.generateSourceLoc(node.atSign),
      nameLoc: self.generateSourceLoc(node.attributeName),
      parensRange: self.generateAttrParensRange(attribute: node),
      isolationKind: isolationKind,
      isolationKindLoc: isolationKindLoc
    )
  }

  func generateCallableTypeAttr(attribute node: AttributeSyntax) -> BridgedCallableTypeAttr? {
    guard self.generateCallableAttrArgument(attribute: node) else {
      return nil
    }

    return .createParsed(
      self.ctx,
      atLoc: self.generateSourceLoc(node.atSign),
      nameLoc: self.generateSourceLoc(node.attributeName),
      parensRange: self.generateAttrParensRange(attribute: node)
    )
  }



  /// E.g.
  ///   ```
  ///   @_scoped(a)
  ///   @_scoped(left: &a, right: self)
  ///   @_scoped(immortal)
  ///   ```
  // TODO: If this feature will be available in production compilers with this
  // syntax, give '@_scoped' dedicated syntax in SwiftParser. This is icky.
  func generateScopedTypeAttr(attribute node: AttributeSyntax) -> BridgedScopedTypeAttr? {
    // SwiftParser has already diagnosed it.
    if node.hasError {
      return nil
    }
    guard let args = self.generateScopeAttrArguments(node, ifEmpty: .expectedScope("_scoped")) else {
      return nil
    }
    if let trailingComma = args.last?.trailingComma {
      self.diagnose(.invalidArgumentInAttribute(node, trailingComma))
      return nil
    }

    var restrictions: [BridgedScopeRestrictionRepr] = []
    for arg in args {
      guard let restriction = self.generateScopeRestriction(arg) else {
        self.diagnose(.invalidArgumentInAttribute(node, arg))
        return nil
      }
      restrictions.append(restriction)
    }

    return .createParsed(
      self.ctx,
      atLoc: self.generateSourceLoc(node.atSign),
      nameLoc: self.generateSourceLoc(node.attributeName),
      parensRange: self.generateAttrParensRange(attribute: node),
      restrictions: restrictions.lazy.bridgedArray(in: self)
    )
  }

  func generateScopeRestriction(_ arg: LabeledExprSyntax) -> BridgedScopeRestrictionRepr? {
    var label: Identifier = nil
    var labelLoc = SourceLoc()
    if let labelToken = arg.label {
      // SwiftParser remaps keyword labels to identifiers, but here they must be
      // escaped.
      let isKeyword = Keyword(labelToken.rawText).map { TokenKind.keyword($0).isLexerClassifiedKeyword } ?? false
      guard labelToken.rawTokenKind == .identifier, !isKeyword else {
        return nil
      }
      label = self.generateIdentifier(labelToken)
      labelLoc = self.generateSourceLoc(labelToken)
    }

    guard let scope = self.generateScope(arg.expression) else {
      return nil
    }
    return .create(label: label, labelLoc: labelLoc, scope: scope)
  }

  func generateScope(_ expr: ExprSyntax) -> BridgedScopeRepr? {
    var expr = expr
    var isAccess = false
    if let inOutExpr = expr.as(InOutExprSyntax.self) {
      isAccess = true
      expr = inOutExpr.expression
    }

    guard
      let declRefExpr = expr.as(DeclReferenceExprSyntax.self),
      declRefExpr.argumentNames == nil,
      declRefExpr.moduleSelector == nil
    else {
      return nil
    }

    let loc = self.generateSourceLoc(declRefExpr)
    let scope: BridgedScopeRepr
    switch declRefExpr.baseName.tokenKind {
    case .keyword(.`self`):
      scope = .forSelf(loc: loc, isAccess: isAccess)
    case .identifier("immortal"):
      guard !isAccess else {
        return nil
      }
      scope = .forImmortal(loc: loc)
    case .identifier:
      let name = self.generateIdentifier(declRefExpr.baseName)
      scope = isAccess ? .forAccessedValue(name, loc: loc) : .forScopeName(name, loc: loc)
    default:
      return nil
    }
    return scope
  }

  /// E.g.
  ///   ```
  ///   @_accessScope(s)
  ///   @_accessScope(&self)
  ///   ```
  func generateAccessScopeTypeAttr(attribute node: AttributeSyntax) -> BridgedAccessScopeTypeAttr? {
    // SwiftParser has already diagnosed it.
    if node.hasError {
      return nil
    }
    guard let args = self.generateScopeAttrArguments(node, ifEmpty: .expectedScope("_accessScope")),
      let arg = args.first
    else {
      return nil
    }
    guard args.count == 1, arg.label == nil, arg.trailingComma == nil,
      let scope = self.generateScope(arg.expression)
    else {
      self.diagnose(.invalidArgumentInAttribute(node, arg))
      return nil
    }
    return .createParsed(
      self.ctx,
      atLoc: self.generateSourceLoc(node.atSign),
      nameLoc: self.generateSourceLoc(node.attributeName),
      parensRange: self.generateAttrParensRange(attribute: node),
      scope: scope
    )
  }

  /// E.g.
  ///   ```
  ///   @_scopeParams(a, b) (@_scoped(a) Ref) -> @_scoped(a) Ref
  ///   ```
  func generateScopeParamsTypeAttr(attribute node: AttributeSyntax) -> BridgedScopeParamsTypeAttr? {
    guard let params = self.generateScopeParams(attribute: node) else {
      return nil
    }
    return .createParsed(
      self.ctx,
      atLoc: self.generateSourceLoc(node.atSign),
      nameLoc: self.generateSourceLoc(node.attributeName),
      parensRange: self.generateAttrParensRange(attribute: node),
      params: params.lazy.bridgedArray(in: self)
    )
  }

  /// The argument list of a `@_scoped`, `@_accessScope`, or `@_scopeParams`
  /// attribute, or nil after diagnosing it as missing or empty.
  ///
  /// The diagnostics match the C++ parser, which points at the token where it
  /// expected the '(' when the argument clause is missing, and reports
  /// `emptyDiagnostic` at the ')' when it's empty.
  func generateScopeAttrArguments(
    _ node: AttributeSyntax,
    ifEmpty emptyDiagnostic: CompilerDiagnostic
  ) -> LabeledExprListSyntax? {
    switch node.arguments {
    case nil:
      self.diagnoseExpectedAttributeLParen(
        node,
        at: self.generateSourceLoc(node.attributeName.nextToken(viewMode: .sourceAccurate))
      )
      return nil
    case .argumentList(let args) where args.isEmpty:
      self.diagnose(emptyDiagnostic, at: self.generateSourceLoc(node.rightParen))
      return nil
    case .argumentList(let args):
      return args
    default:
      self.diagnose(.expectedArgumentsInAttribute(node))
      return nil
    }
  }

  /// The arguments of the `@_scopeParams` decl and type attributes.
  func generateScopeParams(attribute node: AttributeSyntax) -> [BridgedLocatedIdentifier]? {
    // SwiftParser has already diagnosed it.
    if node.hasError {
      return nil
    }
    guard let args = self.generateScopeAttrArguments(node, ifEmpty: .expectedScopeParam) else {
      return nil
    }
    if let trailingComma = args.last?.trailingComma {
      self.diagnose(.invalidArgumentInAttribute(node, trailingComma))
      return nil
    }

    var params: [BridgedLocatedIdentifier] = []
    for arg in args {
      guard
        arg.label == nil,
        let declRefExpr = arg.expression.as(DeclReferenceExprSyntax.self),
        declRefExpr.argumentNames == nil,
        declRefExpr.moduleSelector == nil,
        case .identifier(let text) = declRefExpr.baseName.tokenKind,
        text != "immortal"
      else {
        if arg.expression.as(DeclReferenceExprSyntax.self)?.baseName.text == "immortal" {
          self.diagnose(.immortal_scope_param, at: arg.expression)
        } else {
          self.diagnose(.expected_scope_param, at: arg)
        }
        return nil
      }
      params.append(self.generateLocatedIdentifier(declRefExpr.baseName))
    }
    return params
  }

  /// E.g.
  ///   ```
  ///   @_opaqueReturnTypeOf("$sMangledName", 4)
  ///   ```
  func generateOpaqueReturnTypeOfTypeAttr(attribute node: AttributeSyntax) -> BridgedOpaqueReturnTypeOfTypeAttr? {
    self.generateWithLabeledExprListArguments(attribute: node) { args in
      let mangledLoc = self.generateSourceLoc(args.first?.expression)
      let mangledName = self.generateConsumingSimpleStringLiteralAttrOption(args: &args)
      guard let mangledName else {
        return nil
      }

      let indexLoc = self.generateSourceLoc(args.first?.expression)
      let index: Int? = self.generateConsumingAttrOption(args: &args, label: nil) { expr in
        guard let intExpr = expr.as(IntegerLiteralExprSyntax.self) else {
          // TODO: Diagnostics.
          fatalError("expected integer literal")
          // return nil
        }
        return intExpr.representedLiteralValue
      }
      guard let index else {
        return nil
      }

      return .createParsed(
        self.ctx,
        atLoc: self.generateSourceLoc(node.atSign),
        nameLoc: self.generateSourceLoc(node.attributeName),
        parensRange: self.generateAttrParensRange(attribute: node),
        mangled: mangledName,
        mangledLoc: mangledLoc,
        index: index,
        indexLoc: indexLoc
      )
    }

  }
  
  func generateAttrParensRange(attribute node: AttributeSyntax) -> SourceRange {
    guard let lParen = node.leftParen else {
      return .init()
    }
    return self.generateSourceRange(start: lParen, end: node.lastToken(viewMode: .sourceAccurate)!)
  }
}
