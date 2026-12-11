//===--- MutationCollector.swift - Find mutation points in a source file --===//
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
import SwiftOperators

/// Collects all possible mutations in a source file.
///
/// Code which does not contribute to the behavior of an optimization is skipped, e.g.
/// assertions, logging, `description` properties and `FunctionTest` closures.
/// Also code is skipped where the instrumented mutation (see `Instrumenter`) would not compile,
/// e.g. literals in patterns or enum raw values.
public final class MutationCollector: SyntaxVisitor {

  /// Calls whose arguments (and trailing closures) are not mutated.
  static let ignoredCallees: Set<String> = [
    "assert", "assertionFailure", "precondition", "preconditionFailure", "fatalError",
    "log", "print", "debugPrint",
    "FunctionTest", "ModuleTest",
  ]

  /// Calls which are not removed by `removeCall`.
  static let nonRemovableCallees: Set<String> = [
    "init",
  ]

  /// Properties which are not mutated.
  static let ignoredProperties: Set<String> = [
    "description", "debugDescription", "customMirror",
  ]

  /// Functions which are not mutated.
  static let ignoredFunctions: Set<String> = [
    "verify",
  ]

  /// Declarations with these attributes are not mutated, because they cannot reference the
  /// internal `mutationTest()` function.
  static let ignoredAttributes: Set<String> = [
    "inlinable", "_alwaysEmitIntoClient",
  ]

  /// Binary operator replacements.
  static let operatorReplacements: [String: [String]] = [
    "<": ["<=", ">"],
    "<=": ["<", ">"],
    ">": [">=", "<"],
    ">=": [">", "<"],
    "==": ["!="],
    "!=": ["=="],
    "===": ["!=="],
    "!==": ["==="],
    "&&": ["||"],
    "||": ["&&"],
    "+": ["-"],
    "-": ["+"],
    "*": ["/"],
    "/": ["*"],
    "&+": ["&-"],
    "&-": ["&+"],
    "&": ["|"],
    "|": ["&"],
    "<<": [">>"],
    ">>": ["<<"],
    "+=": ["-="],
    "-=": ["+="],
    "..<": ["..."],
    "...": ["..<"],
  ]

  private let file: String
  private let sourceBytes: [UInt8]
  private let kinds: Set<MutationKind>
  private let converter: SourceLocationConverter
  private var mutations: [Mutation] = []

  private init(file: String, source: String, tree: some SyntaxProtocol, kinds: Set<MutationKind>) {
    self.file = file
    self.sourceBytes = Array(source.utf8)
    self.kinds = kinds
    self.converter = SourceLocationConverter(fileName: file, tree: tree)
    super.init(viewMode: .sourceAccurate)
  }

  /// Returns all mutations of `kinds` in `source`.
  /// The `id`s of the returned mutations are not set (zero).
  public static func collect(in source: String, file: String,
                             kinds: Set<MutationKind> = Set(MutationKind.allCases)) -> [Mutation] {
    let tree = Parser.parse(source: source)

    // Fold sequence expressions into a proper operator tree to get access to the
    // conditions of ternary expressions and operands of binary operators.
    // Folding does not change the source text and therefore keeps all source positions intact.
    let folded = OperatorTable.standardOperators.foldAll(tree, errorHandler: { _ in })

    let collector = MutationCollector(file: file, source: source, tree: folded, kinds: kinds)
    collector.walk(folded)
    return collector.mutations
  }

  // MARK: - Skipped code

  public override func visit(_ node: FunctionCallExprSyntax) -> SyntaxVisitorContinueKind {
    if let callee = node.calleeName, Self.ignoredCallees.contains(callee) {
      return .skipChildren
    }
    return .visitChildren
  }

  public override func visit(_ node: MacroExpansionExprSyntax) -> SyntaxVisitorContinueKind {
    return .skipChildren
  }

  public override func visit(_ node: VariableDeclSyntax) -> SyntaxVisitorContinueKind {
    if hasIgnoredAttribute(node.attributes) {
      return .skipChildren
    }
    for binding in node.bindings {
      if let id = binding.pattern.as(IdentifierPatternSyntax.self),
         Self.ignoredProperties.contains(id.identifier.text) {
        return .skipChildren
      }
    }
    return .visitChildren
  }

  public override func visit(_ node: FunctionDeclSyntax) -> SyntaxVisitorContinueKind {
    if Self.ignoredFunctions.contains(node.name.text) || hasIgnoredAttribute(node.attributes) {
      return .skipChildren
    }
    return .visitChildren
  }

  public override func visit(_ node: InitializerDeclSyntax) -> SyntaxVisitorContinueKind {
    return hasIgnoredAttribute(node.attributes) ? .skipChildren : .visitChildren
  }

  public override func visit(_ node: SubscriptDeclSyntax) -> SyntaxVisitorContinueKind {
    return hasIgnoredAttribute(node.attributes) ? .skipChildren : .visitChildren
  }

  public override func visit(_ node: AttributeSyntax) -> SyntaxVisitorContinueKind {
    return .skipChildren
  }

  public override func visit(_ node: IfConfigDeclSyntax) -> SyntaxVisitorContinueKind {
    // We don't know which clause is active. Mutations in inactive code would always "survive".
    return .skipChildren
  }

  public override func visit(_ node: ExpressionPatternSyntax) -> SyntaxVisitorContinueKind {
    // E.g. `case 0:` or `case true:`. Patterns must be literals (or, a conditional expression
    // would break the exhaustiveness check of a switch).
    return .skipChildren
  }

  public override func visit(_ node: EnumCaseDeclSyntax) -> SyntaxVisitorContinueKind {
    // Raw values must be literals.
    return .skipChildren
  }

  public override func visit(_ node: GenericArgumentClauseSyntax) -> SyntaxVisitorContinueKind {
    // E.g. integer generic parameters.
    return .skipChildren
  }

  private func hasIgnoredAttribute(_ attributes: AttributeListSyntax) -> Bool {
    return attributes.contains {
      if case .attribute(let attr) = $0,
         let name = attr.attributeName.as(IdentifierTypeSyntax.self)?.name.text {
        return Self.ignoredAttributes.contains(name)
      }
      return false
    }
  }

  // MARK: - Conditions

  public override func visit(_ node: ConditionElementSyntax) -> SyntaxVisitorContinueKind {
    if case .expression(let condition) = node.condition {
      addNegation(of: condition)
    }
    return .visitChildren
  }

  public override func visit(_ node: RepeatStmtSyntax) -> SyntaxVisitorContinueKind {
    addNegation(of: node.condition)
    return .visitChildren
  }

  public override func visit(_ node: TernaryExprSyntax) -> SyntaxVisitorContinueKind {
    addNegation(of: node.condition)
    return .visitChildren
  }

  private func addNegation(of condition: ExprSyntax) {
    if let prefix = condition.as(PrefixOperatorExprSyntax.self), prefix.operator.text == "!" {
      // Handled by `removeNegation`.
      return
    }
    if condition.is(TryExprSyntax.self) || condition.is(AwaitExprSyntax.self) {
      // `try` cannot appear in a ternary expression.
      return
    }
    add(.negateCondition, condition, replacement: "!(\(condition.trimmedDescription))")
  }

  public override func visit(_ node: PrefixOperatorExprSyntax) -> SyntaxVisitorContinueKind {
    if node.operator.text == "!" {
      add(.removeNegation, node, replacement: node.expression.trimmedDescription)
    }
    return .visitChildren
  }

  // MARK: - Literals

  public override func visit(_ node: BooleanLiteralExprSyntax) -> SyntaxVisitorContinueKind {
    let isTrue = node.literal.tokenKind == .keyword(.true)
    add(.flipBooleanLiteral, node, replacement: isTrue ? "false" : "true")
    return .visitChildren
  }

  public override func visit(_ node: IntegerLiteralExprSyntax) -> SyntaxVisitorContinueKind {
    guard let value = Self.integerValue(of: node.literal.text) else {
      return .visitChildren
    }
    let newValues: [Int]
    switch value {
      case 0:  newValues = [1]
      case 1:  newValues = [0, 2]
      default: newValues = [value + 1, value - 1]
    }
    for newValue in newValues {
      add(.changeIntegerLiteral, node, replacement: String(newValue))
    }
    return .visitChildren
  }

  static func integerValue(of literal: String) -> Int? {
    let text = literal.replacing("_", with: "")
    for (prefix, radix) in [("0x", 16), ("0o", 8), ("0b", 2)] where text.hasPrefix(prefix) {
      return Int(text.dropFirst(2), radix: radix)
    }
    return Int(text)
  }

  // MARK: - Operators

  public override func visit(_ node: InfixOperatorExprSyntax) -> SyntaxVisitorContinueKind {
    guard let opExpr = node.operator.as(BinaryOperatorExprSyntax.self) else {
      return .visitChildren
    }
    let op = opExpr.operator.text
    guard let replacements = Self.operatorReplacements[op] else {
      return .visitChildren
    }
    if (op == "+" || op == "+=") && hasStringOrCollectionOperand(node) {
      // `+` is also used for string and array concatenation, which cannot be mutated to `-`.
      return .visitChildren
    }
    // The whole infix expression is replaced, using the original text of the operands.
    let start = node.positionAfterSkippingLeadingTrivia.utf8Offset
    let end = node.endPositionBeforeTrailingTrivia.utf8Offset
    let opStart = opExpr.operator.positionAfterSkippingLeadingTrivia.utf8Offset
    let opEnd = opExpr.operator.endPositionBeforeTrailingTrivia.utf8Offset
    let prefix = String(decoding: sourceBytes[start..<opStart], as: UTF8.self)
    let suffix = String(decoding: sourceBytes[opEnd..<end], as: UTF8.self)
    for replacement in replacements {
      add(.replaceBinaryOperator, node, replacement: prefix + replacement + suffix,
          location: opExpr.operator.positionAfterSkippingLeadingTrivia)
    }
    return .visitChildren
  }

  private func hasStringOrCollectionOperand(_ infix: InfixOperatorExprSyntax) -> Bool {
    return [infix.leftOperand, infix.rightOperand].contains {
      $0.is(StringLiteralExprSyntax.self) || $0.is(ArrayExprSyntax.self)
    }
  }

  // MARK: - Statements

  public override func visit(_ node: CodeBlockItemSyntax) -> SyntaxVisitorContinueKind {
    guard case .expr(let item) = node.item else {
      return .visitChildren
    }
    var expr = item
    while true {
      if let tryExpr = expr.as(TryExprSyntax.self) {
        expr = tryExpr.expression
      } else if let awaitExpr = expr.as(AwaitExprSyntax.self) {
        expr = awaitExpr.expression
      } else {
        break
      }
    }
    guard let call = expr.as(FunctionCallExprSyntax.self) else {
      return .visitChildren
    }
    if let callee = call.calleeName,
       Self.ignoredCallees.contains(callee) || Self.nonRemovableCallees.contains(callee) {
      return .visitChildren
    }
    // A single expression in a closure or function body is likely an implicit return value.
    if let items = node.parent?.as(CodeBlockItemListSyntax.self), items.count == 1 {
      return .visitChildren
    }
    add(.removeCall, item, replacement: "")
    return .visitChildren
  }

  // MARK: - Switch statements

  public override func visit(_ node: SwitchExprSyntax) -> SyntaxVisitorContinueKind {
    addCaseRotation(of: node)
    return .visitChildren
  }

  /// Rotates the labels of all payload-less cases. For example, the body of the first case is
  /// executed for the values of the second case, and so on.
  /// Cases with payloads cannot be rotated, because their bodies use the payload bindings.
  private func addCaseRotation(of node: SwitchExprSyntax) {
    guard kinds.contains(.rotateSwitchCases), Self.isStatement(node) else {
      return
    }
    var labels: [SwitchCaseItemListSyntax] = []
    for element in node.cases {
      guard case .switchCase(let switchCase) = element else {
        // An `#if` in the case list.
        return
      }
      if case .case(let label) = switchCase.label, label.caseItems.allSatisfy(Self.isPayloadLess) {
        labels.append(label.caseItems)
      }
    }
    guard labels.count >= 2 else {
      return
    }
    // Replace each label with the label of the next rotated case.
    let start = node.positionAfterSkippingLeadingTrivia.utf8Offset
    let end = node.endPositionBeforeTrailingTrivia.utf8Offset
    var replacement: [UInt8] = []
    var pos = start
    for (index, label) in labels.enumerated() {
      let next = labels[(index + 1) % labels.count]
      replacement += sourceBytes[pos..<label.positionAfterSkippingLeadingTrivia.utf8Offset]
      replacement += Array(next.trimmedDescription.utf8)
      pos = label.endPositionBeforeTrailingTrivia.utf8Offset
    }
    replacement += sourceBytes[pos..<end]

    let mapping = labels.indices.map {
      "`\(abbreviated(labels[($0 + 1) % labels.count].trimmedDescription, maxLength: 30))` -> " +
      "body of `\(abbreviated(labels[$0].trimmedDescription, maxLength: 30))`"
    }
    let details = "rotate cases of `switch \(abbreviated(node.subject.trimmedDescription, maxLength: 40))`: " +
                  mapping.joined(separator: ", ")
    add(.rotateSwitchCases, node, replacement: String(decoding: replacement, as: UTF8.self), details: details,
        location: node.switchKeyword.positionAfterSkippingLeadingTrivia)
  }

  /// True for a case item like `.someCase`, `SomeEnum.someCase`, `someConstant` or a literal.
  private static func isPayloadLess(_ item: SwitchCaseItemSyntax) -> Bool {
    guard item.whereClause == nil, let pattern = item.pattern.as(ExpressionPatternSyntax.self) else {
      return false
    }
    return isConstant(pattern.expression)
  }

  private static func isConstant(_ expr: ExprSyntax) -> Bool {
    if let memberAccess = expr.as(MemberAccessExprSyntax.self) {
      return memberAccess.declName.argumentNames == nil && (memberAccess.base.map(isConstant) ?? true)
    }
    if let declRef = expr.as(DeclReferenceExprSyntax.self) {
      return declRef.argumentNames == nil
    }
    if let string = expr.as(StringLiteralExprSyntax.self) {
      return string.segments.allSatisfy { $0.is(StringSegmentSyntax.self) }
    }
    if let prefix = expr.as(PrefixOperatorExprSyntax.self), prefix.operator.text == "-" {
      return isConstant(prefix.expression)
    }
    return expr.is(IntegerLiteralExprSyntax.self) || expr.is(BooleanLiteralExprSyntax.self) ||
           expr.is(FloatLiteralExprSyntax.self) || expr.is(NilLiteralExprSyntax.self)
  }

  /// True if the switch is used as a statement and not as an expression (e.g. `let x = switch ...`).
  /// The instrumented mutation (see `Instrumenter`) replaces the switch with an `if`-statement.
  private static func isStatement(_ node: some ExprSyntaxProtocol) -> Bool {
    guard var stmt = node.parent?.as(ExpressionStmtSyntax.self).map(Syntax.init) else {
      return false
    }
    if let labeled = stmt.parent?.as(LabeledStmtSyntax.self) {
      stmt = Syntax(labeled)
    }
    guard let item = stmt.parent?.as(CodeBlockItemSyntax.self),
          let items = item.parent?.as(CodeBlockItemListSyntax.self) else {
      return false
    }
    if items.count > 1 {
      return true
    }
    // A single statement in a body can be the implicit return value.
    guard let context = items.parent else {
      return false
    }
    if let switchCase = context.as(SwitchCaseSyntax.self) {
      return switchCase.parent?.parent?.as(SwitchExprSyntax.self).map(isStatement) ?? false
    }
    guard let codeBlock = context.as(CodeBlockSyntax.self), let owner = codeBlock.parent else {
      return false
    }
    if let function = owner.as(FunctionDeclSyntax.self) {
      return function.signature.returnClause == nil
    }
    if let accessor = owner.as(AccessorDeclSyntax.self) {
      return accessor.accessorSpecifier.tokenKind != .keyword(.get)
    }
    if var ifExpr = owner.as(IfExprSyntax.self) {
      while let outer = ifExpr.parent?.as(IfExprSyntax.self) {
        ifExpr = outer
      }
      return isStatement(ifExpr)
    }
    return owner.is(InitializerDeclSyntax.self) || owner.is(DeinitializerDeclSyntax.self) ||
           owner.is(ForStmtSyntax.self) || owner.is(WhileStmtSyntax.self) || owner.is(RepeatStmtSyntax.self) ||
           owner.is(GuardStmtSyntax.self) || owner.is(DoStmtSyntax.self) || owner.is(DeferStmtSyntax.self)
  }

  // MARK: - Utilities

  private func add(_ kind: MutationKind, _ node: some SyntaxProtocol, replacement: String,
                   details: String? = nil, location: AbsolutePosition? = nil) {
    guard kinds.contains(kind) else {
      return
    }
    let start = node.positionAfterSkippingLeadingTrivia
    let end = node.endPositionBeforeTrailingTrivia
    let loc = converter.location(for: location ?? start)
    mutations.append(Mutation(file: file, kind: kind, utf8Range: start.utf8Offset..<end.utf8Offset,
                              original: node.trimmedDescription, replacement: replacement, details: details,
                              line: loc.line, column: loc.column))
  }
}

extension FunctionCallExprSyntax {
  /// The base name of the called function, e.g. `bar` for `foo.bar(x)`.
  var calleeName: String? {
    if let declRef = calledExpression.as(DeclReferenceExprSyntax.self) {
      return declRef.baseName.text
    }
    if let memberAccess = calledExpression.as(MemberAccessExprSyntax.self) {
      return memberAccess.declName.baseName.text
    }
    return nil
  }
}
