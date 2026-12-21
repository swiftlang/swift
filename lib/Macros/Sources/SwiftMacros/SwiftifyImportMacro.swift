//===----------------------------------------------------------------------===//
//
// This source file is part of the Swift.org open source project
//
// Copyright (c) 2024-2026 Apple Inc. and the Swift project authors
// Licensed under Apache License v2.0 with Runtime Library Exception
//
// See https://swift.org/LICENSE.txt for license information
// See https://swift.org/CONTRIBUTORS.txt for the list of Swift project authors
//
//===----------------------------------------------------------------------===//

import SwiftDiagnostics
import SwiftParser
import SwiftSyntax
import SwiftSyntaxBuilder
import SwiftSyntaxMacros

// avoids depending on SwiftifyImport.swift
// all instances are reparsed and reinstantiated by the macro anyways,
// so linking is irrelevant
enum SwiftifyExpr: Hashable {
  case param(_ index: Int)
  case `return`
  case `self`
}

extension SwiftifyExpr: CustomStringConvertible {
  var description: String {
    switch self {
    case .param(let index): return ".param(\(index))"
    case .return: return ".return"
    case .self: return ".self"
    }
  }
}

enum DependenceType {
  case borrow, copy
}

struct LifetimeDependence {
  let dependsOn: SwiftifyExpr
  let type: DependenceType
}

protocol ParamInfo: CustomStringConvertible {
  var description: String { get }
  var original: SyntaxProtocol { get }
  var pointerIndex: SwiftifyExpr { get }
  var nonescaping: Bool { get set }
  var dependencies: [LifetimeDependence] { get set }

  func getBoundsCheckedThunkBuilder(
    _ base: BoundsCheckedThunkBuilder, _ funcDecl: FunctionParts
  ) -> BoundsCheckedThunkBuilder
}

func tryGetParamName(_ funcDecl: FunctionParts, _ expr: SwiftifyExpr) -> TokenSyntax? {
  switch expr {
  case .param(let i):
    let funcParam = getParam(funcDecl, i - 1)
    return funcParam.name
  case .`self`:
    return .keyword(.self)
  default: return nil
  }
}

func getSwiftifyExprType(_ funcDecl: FunctionParts, _ expr: SwiftifyExpr) -> TypeSyntax {
  switch expr {
  case .param(let i):
    let funcParam = getParam(funcDecl, i - 1)
    return funcParam.type
  case .return:
    return funcDecl.signature.returnClause!.type
  case .self:
    let isMutating = funcDecl.modifiers.contains(where: { mod in
      return mod.name.text == "mutating"
    })
    if isMutating {
      return TypeSyntax("inout Self")
    }
    return TypeSyntax(IdentifierTypeSyntax(name: TokenSyntax("Self")))
  }
}

struct CxxSpan: ParamInfo {
  var pointerIndex: SwiftifyExpr
  var nonescaping: Bool
  var dependencies: [LifetimeDependence]
  var typeMappings: [String: String]
  var original: SyntaxProtocol
  // Set by setCellSpanReturn and setCellSpanParams.
  var cellSpan: Bool = false

  var description: String {
    return "std::span(pointer: \(pointerIndex), nonescaping: \(nonescaping))"
  }

  func getBoundsCheckedThunkBuilder(
    _ base: BoundsCheckedThunkBuilder, _ funcDecl: FunctionParts
  ) -> BoundsCheckedThunkBuilder {
    switch pointerIndex {
    case .param(let i):
      return CxxSpanThunkBuilder(
        base: base, index: i - 1, funcDecl: funcDecl,
        typeMappings: typeMappings, node: original, nonescaping: nonescaping,
        cellSpan: cellSpan)
    case .return:
      if dependencies.isEmpty {
        return base
      }
      return CxxSpanReturnThunkBuilder(
        base: base, funcDecl: funcDecl,
        typeMappings: typeMappings, node: original, cellSpan: cellSpan)
    case .self:
      return base
    }
  }
}

struct CountedBy: ParamInfo {
  var pointerIndex: SwiftifyExpr
  var count: ExprSyntax
  var sizedBy: Bool
  var isOrNull: Bool
  var nonescaping: Bool
  var dependencies: [LifetimeDependence]
  var original: SyntaxProtocol
  var emitBoundCheck: Bool = false
  // When true, non-`*OrNull` Optional pointers are exposed as
  // non-Optional Spans/UBPs (with a runtime check that null pointers only
  // appear when count == 0). When false, Optional pointer parameters /
  // return values are preserved as Optional Spans/buffer pointers in the
  // generated wrapper, matching the original SafeInteropWrappers signature.
  // `*OrNull` variants always propagate Optional regardless of this flag.
  // This flag affects only `_Nullable` (normal-Optional) pointers, not
  // `_Null_unspecified` (IUO) pointers, which always follow the
  // empty-Span convention.
  var nullableAsEmptySpan: Bool = false
  // Set by setCellSpanReturn and setCellSpanParams.
  var cellSpan: Bool = false

  var description: String {
    let name: String
    switch (sizedBy, isOrNull) {
    case (true, true):  name = "sizedByOrNull"
    case (true, false): name = "sizedBy"
    case (false, true): name = "countedByOrNull"
    case (false, false): name = "countedBy"
    }
    let label = sizedBy ? "size" : "count"
    return ".\(name)(pointer: \(pointerIndex), \(label): \"\(count)\", nonescaping: \(nonescaping))"
  }

  func getBoundsCheckedThunkBuilder(
    _ base: BoundsCheckedThunkBuilder, _ funcDecl: FunctionParts
  ) -> BoundsCheckedThunkBuilder {
    switch pointerIndex {
    case .param(let i):
      return CountedOrSizedPointerThunkBuilder(
        base: base, index: i - 1, countExpr: count,
        funcDecl: funcDecl,
        nonescaping: nonescaping, isSizedBy: sizedBy, isOrNull: isOrNull,
        nullableAsEmptySpan: nullableAsEmptySpan,
        emitBoundCheck: emitBoundCheck, cellSpan: cellSpan)
    case .return:
      return CountedOrSizedReturnPointerThunkBuilder(
        base: base, countExpr: count,
        funcDecl: funcDecl,
        nonescaping: nonescaping, isSizedBy: sizedBy, isOrNull: isOrNull,
        nullableAsEmptySpan: nullableAsEmptySpan,
        dependencies: dependencies, cellSpan: cellSpan)
    case .self:
      return base
    }
  }
}

/// A C++ lvalue reference or C `__single` pointer, imported as `Unsafe[Mutable]Pointer<T>[?]`.
/// When the value has lifetime info, it is exposed as `Ref<MutableCell<T>>` (or `Ref<Cell<T>>`
/// for const pointees), which is Optional if the pointer is.
struct CxxReference: ParamInfo {
  var pointerIndex: SwiftifyExpr
  // Required by ParamInfo, but unused: it only applies to parameters.
  var nonescaping: Bool = false
  var dependencies: [LifetimeDependence] = []
  var typeMappings: [String: String]?
  var original: SyntaxProtocol

  var description: String {
    return ".reference(pointer: \(pointerIndex))"
  }

  func getBoundsCheckedThunkBuilder(
    _ base: BoundsCheckedThunkBuilder, _ funcDecl: FunctionParts
  ) -> BoundsCheckedThunkBuilder {
    // Only return values are supported, which parseReference enforces. A
    // reference without lifetime info is rejected by checkArgs.
    return CxxReferenceReturnThunkBuilder(
      base: base, funcDecl: funcDecl, typeMappings: typeMappings, node: original)
  }
}

struct RuntimeError: Error {
  let description: String

  init(_ description: String) {
    self.description = description
  }
}

struct DiagnosticError: Error {
  let description: String
  let node: SyntaxProtocol
  let notes: [Note]

  init(_ description: String, node: SyntaxProtocol, notes: [Note] = []) {
    self.description = description
    self.node = node
    self.notes = notes
  }
}

enum Mutability {
  case Immutable
  case Mutable
}

func getUnattributedType(_ type: TypeSyntax) -> TypeSyntax {
  if let attributedType = type.as(AttributedTypeSyntax.self) {
    return attributedType.baseType.trimmed
  }
  return type.trimmed
}

func getTypeName(_ type: TypeSyntax) throws -> TokenSyntax {
  switch type.kind {
  case .memberType:
    let memberType = type.as(MemberTypeSyntax.self)!
    if !memberType.baseType.isSwiftCoreModule {
      throw DiagnosticError(
        "expected pointer type in Swift core module, got type \(type) with base type \(memberType.baseType)",
        node: type)
    }
    return memberType.name
  case .identifierType:
    return type.as(IdentifierTypeSyntax.self)!.name
  case .attributedType:
    return try getTypeName(type.as(AttributedTypeSyntax.self)!.baseType)
  default:
    throw DiagnosticError("expected pointer type, got \(type) with kind \(type.kind)", node: type)
  }
}

func replaceTypeName(_ type: TypeSyntax, _ name: TokenSyntax) throws -> TypeSyntax {
  if let memberType = type.as(MemberTypeSyntax.self) {
    return TypeSyntax(memberType.with(\.name, name))
  }
  guard let idType = type.as(IdentifierTypeSyntax.self) else {
    throw DiagnosticError("unexpected type \(type) with kind \(type.kind)", node: type)
  }
  return TypeSyntax(idType.with(\.name, name))
}

func replaceBaseType(_ type: TypeSyntax, _ base: TypeSyntax) -> TypeSyntax {
  if let attributedType = type.as(AttributedTypeSyntax.self) {
    return TypeSyntax(attributedType.with(\.baseType, base))
  }
  return base
}

// C++ type qualifiers, `const T` and `volatile T`, are encoded as fake generic
// types, `__cxxConst<T>` and `__cxxVolatile<T>` respectively. Remove those.
// Second return value is true if __cxxConst was stripped.
func dropQualifierGenerics(_ type: TypeSyntax) -> (TypeSyntax, Bool) {
  guard let identifier = type.as(IdentifierTypeSyntax.self) else { return (type, false) }
  guard let generic = identifier.genericArgumentClause else { return (type, false) }
  guard let genericArg = generic.arguments.first else { return (type, false) }
  guard case .type(let argType) = genericArg.argument else { return (type, false) }
  switch identifier.name.text {
  case "__cxxConst":
    let (retType, _) = dropQualifierGenerics(argType)
    return (retType, true)
  case "__cxxVolatile":
    return dropQualifierGenerics(argType)
  default:
    return (type, false)
  }
}

// The generated type names for template instantiations sometimes contain
// encoded qualifiers for disambiguation purposes. We need to remove those.
func dropCxxQualifiers(_ type: TypeSyntax) -> (TypeSyntax, Bool) {
  if let attributed = type.as(AttributedTypeSyntax.self) {
    return dropCxxQualifiers(attributed.baseType)
  }
  return dropQualifierGenerics(type)
}

func getPointerMutability(text: String) -> Mutability? {
  switch text {
  case "UnsafePointer": return .Immutable
  case "UnsafeMutablePointer": return .Mutable
  case "UnsafeRawPointer": return .Immutable
  case "UnsafeMutableRawPointer": return .Mutable
  case "OpaquePointer": return .Immutable
  default:
    return nil
  }
}

func isRawPointerType(text: String) -> Bool {
  switch text {
  case "UnsafeRawPointer": return true
  case "UnsafeMutableRawPointer": return true
  case "OpaquePointer": return true
  default:
    return false
  }
}

// Remove std. or std.__1. prefix
func getUnqualifiedStdName(_ type: String) -> String? {
  let prefixes = ["std.__1.", "std.__ndk1.", "std."]
  for prefix in prefixes {
    if type.hasPrefix(prefix) {
      return String(type.dropFirst(prefix.count))
    }
  }
  return nil
}

func getSafePointerName(mut: Mutability, generateSpan: Bool, isRaw: Bool) -> TokenSyntax {
  switch (mut, generateSpan, isRaw) {
  case (.Immutable, true, true): return "RawSpan"
  case (.Mutable, true, true): return "MutableRawSpan"
  case (.Immutable, false, true): return "UnsafeRawBufferPointer"
  case (.Mutable, false, true): return "UnsafeMutableRawBufferPointer"

  case (.Immutable, true, false): return "Span"
  case (.Mutable, true, false): return "MutableSpan"
  case (.Immutable, false, false): return "UnsafeBufferPointer"
  case (.Mutable, false, false): return "UnsafeMutableBufferPointer"
  }
}

func hasOwnershipSpecifier(_ attrType: AttributedTypeSyntax) -> Bool {
  return attrType.specifiers.contains(where: { e in
    guard let simpleSpec = e.as(SimpleTypeSpecifierSyntax.self) else {
      return false
    }
    let specifierText = simpleSpec.specifier.text
    switch specifierText {
    case "borrowing":
      return true
    case "inout":
      return true
    case "consuming":
      return true
    default:
      return false
    }
  })
}

func transformType(
  _ prev: TypeSyntax, _ generateSpan: Bool, _ isSizedBy: Bool, _ setMutableSpanInout: Bool
) throws -> TypeSyntax {
  if let optType = prev.as(OptionalTypeSyntax.self) {
    return TypeSyntax(
      optType.with(
        \.wrappedType,
        try transformType(optType.wrappedType, generateSpan, isSizedBy, setMutableSpanInout)))
  }
  if let impOptType = prev.as(ImplicitlyUnwrappedOptionalTypeSyntax.self) {
    return try transformType(impOptType.wrappedType, generateSpan, isSizedBy, setMutableSpanInout)
  }
  if let attrType = prev.as(AttributedTypeSyntax.self) {
    // We insert 'inout' by default for MutableSpan, but it shouldn't override existing ownership
    let setMutableSpanInoutNext = setMutableSpanInout && !hasOwnershipSpecifier(attrType)
    return TypeSyntax(
      attrType.with(
        \.baseType,
        try transformType(attrType.baseType, generateSpan, isSizedBy, setMutableSpanInoutNext)))
  }
  let name = try getTypeName(prev)
  let text = name.text
  let isRaw = isRawPointerType(text: text)
  if isRaw && !isSizedBy {
    throw DiagnosticError("void pointers not supported for countedBy", node: name)
  }

  guard let kind: Mutability = getPointerMutability(text: text) else {
    throw DiagnosticError(
      "expected Unsafe[Mutable][Raw]Pointer type for type \(prev)"
        + " - first type token is '\(text)'", node: name)
  }
  let token = getSafePointerName(mut: kind, generateSpan: generateSpan, isRaw: isSizedBy)
  let mainType =
    if isSizedBy {
      TypeSyntax(IdentifierTypeSyntax(name: token))
    } else {
      try replaceTypeName(prev, token)
    }
  if setMutableSpanInout && generateSpan && kind == .Mutable {
    return TypeSyntax("inout \(mainType)")
  }
  return mainType
}

func peelOptionalType(_ type: TypeSyntax) -> TypeSyntax {
  if let optType = type.as(OptionalTypeSyntax.self) {
    return optType.wrappedType
  }
  if let impOptType = type.as(ImplicitlyUnwrappedOptionalTypeSyntax.self) {
    return impOptType.wrappedType
  }
  return type
}

// Recursively peel Optional, IUO and ownership/attribute wrappers off `type`.
func peelTypeWrappers(_ type: TypeSyntax) -> TypeSyntax {
  if let optType = type.as(OptionalTypeSyntax.self) {
    return peelTypeWrappers(optType.wrappedType)
  }
  if let impOptType = type.as(ImplicitlyUnwrappedOptionalTypeSyntax.self) {
    return peelTypeWrappers(impOptType.wrappedType)
  }
  if let attrType = type.as(AttributedTypeSyntax.self) {
    return peelTypeWrappers(attrType.baseType)
  }
  return type
}

// Name of `type` after peeling wrappers, if it is spelled unqualified.
func peeledIdentifierName(_ type: TypeSyntax) -> String? {
  return peelTypeWrappers(type).as(IdentifierTypeSyntax.self)?.name.text
}

func isMutablePointerType(_ type: TypeSyntax) -> Bool {
  guard let name = try? getTypeName(peelTypeWrappers(type)) else {
    return false
  }
  return getPointerMutability(text: name.text) == .Mutable
}

func getPointeeType(_ type: TypeSyntax) -> TypeSyntax? {
  guard let idType = peelTypeWrappers(type).as(IdentifierTypeSyntax.self) else {
    return nil
  }
  let text = idType.name.text
  if text != "UnsafePointer" && text != "UnsafeMutablePointer" {
    return nil
  }
  guard let firstArg = idType.genericArgumentClause?.arguments.first else {
    return nil
  }
  return firstArg.argument.as(TypeSyntax.self)
}

// `Swift::MutableCell<T>`, or `Swift::Cell<T>` if not mutable. The stdlib types use a module
// selector, because `Cell` is a common name for C++ types too, and a type named `Swift` would
// shadow the module in `Swift.Cell`.
func getCellType(pointee: TypeSyntax, mutable: Bool) -> TypeSyntax {
  return TypeSyntax("Swift::\(raw: mutable ? "MutableCell" : "Cell")<\(pointee.trimmed)>")
}

// `Swift::MutableCell<T>` for `UnsafeMutablePointer<T>`, `Swift::Cell<T>` for `UnsafePointer<T>`,
// looking through Optional, implicitly unwrapped Optional and attributes.
func getCellType(_ pointerType: TypeSyntax) -> TypeSyntax? {
  guard let pointee = getPointeeType(pointerType) else {
    return nil
  }
  return getCellType(pointee: pointee, mutable: isMutablePointerType(pointerType))
}

// Rebinds `expr`, a pointer to the elements of a `Span<[Mutable]Cell<T>>`, to
// `Unsafe[Mutable]Pointer<T>`. The cells have the same layout as `T`.
func castCellPointer(
  _ expr: ExprSyntax, pointee: TypeSyntax, mutable: Bool, optional: Bool
) -> ExprSyntax {
  let raw: ExprSyntax =
    mutable ? "UnsafeMutableRawPointer(mutating: \(expr))" : "UnsafeRawPointer(\(expr))"
  // Function types like `@convention(c) () -> Void` need parentheses before `.self`.
  let pointee = pointee.trimmed
  let metatypeBase: TypeSyntax =
    pointee.is(IdentifierTypeSyntax.self) || pointee.is(MemberTypeSyntax.self)
    ? pointee : "(\(pointee))"
  return "\(raw)\(raw: optional ? "?" : "").assumingMemoryBound(to: \(metatypeBase).self)"
}

protocol BoundsCheckedThunkBuilder {
  func buildFunctionCall(_ pointerArgs: [Int: ExprSyntax]) throws -> ExprSyntax
  // `let <count> = ...` bindings that extract the length of a buffer to compare the rest to.
  func buildBasicBoundsExtractions() throws -> [CodeBlockItemSyntax.Item]
  // Compare counts against ones extracted from buildBasicBoundsExtractions to make sure
  // all buffers sharing a count use the same count.
  func buildBasicBoundsChecks() throws -> [CodeBlockItemSyntax.Item]
  // buildCompoundBoundsChecks performs bounds checks of count expressions that contain operations.
  // It may refer to names constructed in buildBasicBoundsExtractions (in the case of shared variables),
  // so those must come before this in the function body.
  func buildCompoundBoundsChecks() throws -> [CodeBlockItemSyntax.Item]
  // Extracts the inner bufferpointer from spans, so that the rest of the code is not nested in
  // closures, which is not allowed for calls to delegated initializers.
  func buildSpanUnwraps() throws -> [CodeBlockItemSyntax.Item]
  // Statements emitted between the span unwraps and the return statement. Used to bind
  // intermediate values (e.g. the underlying call result) and to emit early returns. The
  // expression returned by `buildFunctionCall` may reference identifiers introduced here.
  func buildPreReturnStatements() throws -> [CodeBlockItemSyntax.Item]
  // The second component of the return value is true when only the return type of the
  // function signature was changed.
  func buildFunctionSignature(_ argTypes: [Int: TypeSyntax?], _ returnType: TypeSyntax?) throws
    -> FunctionSignatureSyntax
  // Build the `name1?.count ?? name2?.count ?? ... ?? 0` extraction expression
  // for an all-Optional group of parameters sharing the same count.
  // Called on the extractor, which the pre-pass picks to be the outermost
  // sharer so that `self.base.base...` reaches every other builder in the same group.
  func chainedNullableCount(name: TokenSyntax, isUnsafe: inout Bool) -> ExprSyntax
}

// Wraps another builder, implementing only the phases it contributes to and
// forwarding the rest to `base`. New phases need a forwarding default here too.
protocol ForwardingThunkBuilder: BoundsCheckedThunkBuilder {
  var base: BoundsCheckedThunkBuilder { get }
}

extension ForwardingThunkBuilder {
  func buildBasicBoundsExtractions() throws -> [CodeBlockItemSyntax.Item] {
    return try base.buildBasicBoundsExtractions()
  }
  func buildBasicBoundsChecks() throws -> [CodeBlockItemSyntax.Item] {
    return try base.buildBasicBoundsChecks()
  }
  func buildCompoundBoundsChecks() throws -> [CodeBlockItemSyntax.Item] {
    return try base.buildCompoundBoundsChecks()
  }
  func buildSpanUnwraps() throws -> [CodeBlockItemSyntax.Item] {
    return try base.buildSpanUnwraps()
  }
  func buildPreReturnStatements() throws -> [CodeBlockItemSyntax.Item] {
    return try base.buildPreReturnStatements()
  }
  func buildFunctionSignature(_ argTypes: [Int: TypeSyntax?], _ returnType: TypeSyntax?) throws
    -> FunctionSignatureSyntax
  {
    return try base.buildFunctionSignature(argTypes, returnType)
  }
  func chainedNullableCount(name: TokenSyntax, isUnsafe: inout Bool) -> ExprSyntax {
    return base.chainedNullableCount(name: name, isUnsafe: &isUnsafe)
  }
}

func getParam(_ signature: FunctionSignatureSyntax, _ paramIndex: Int) -> FunctionParameterSyntax {
  let params = signature.parameterClause.parameters
  return params[params.index(params.startIndex, offsetBy: paramIndex)]
}

func getParam(_ funcDecl: FunctionParts, _ paramIndex: Int) -> FunctionParameterSyntax {
  return getParam(funcDecl.signature, paramIndex)
}

/// Extend lifetime of ~Escapable return value that DOES NOT have bounds info.
struct NonescapableReturnThunkBuilder: ForwardingThunkBuilder {
  public let base: BoundsCheckedThunkBuilder

  func buildFunctionCall(_ pointerArgs: [Int: ExprSyntax]) throws -> ExprSyntax {
    let call = try base.buildFunctionCall(pointerArgs)
    return "unsafe _swiftifyOverrideLifetime(\(call), copying: ())"
  }
}

struct FunctionCallBuilder: BoundsCheckedThunkBuilder {
  let base: FunctionParts

  init(_ function: FunctionParts) {
    base = function
  }

  func buildBasicBoundsExtractions() throws -> [CodeBlockItemSyntax.Item] {
    return []
  }
  func buildBasicBoundsChecks() throws -> [CodeBlockItemSyntax.Item] {
    return []
  }
  func buildCompoundBoundsChecks() throws -> [CodeBlockItemSyntax.Item] {
    return []
  }
  func buildSpanUnwraps() throws -> [CodeBlockItemSyntax.Item] {
    return []
  }
  func buildPreReturnStatements() throws -> [CodeBlockItemSyntax.Item] {
    return []
  }
  func chainedNullableCount(name: TokenSyntax, isUnsafe: inout Bool) -> ExprSyntax {
    return ExprSyntax("0") // close the `?? ... ?? 0` chain with `0`
  }

  func buildFunctionSignature(_ argTypes: [Int: TypeSyntax?], _ returnType: TypeSyntax?) throws
    -> FunctionSignatureSyntax
  {
    var newParams = base.signature.parameterClause.parameters.enumerated().filter {
      let type = argTypes[$0.offset]
      // filter out deleted parameters, i.e. ones where argTypes[i] _contains_ nil
      return type == nil || type! != nil
    }.map { (i: Int, e: FunctionParameterSyntax) in
      e.with(\.type, (argTypes[i] ?? e.type)!)
    }
    if let last = newParams.popLast() {
      newParams.append(last.with(\.trailingComma, nil))
    }

    var sig = base.signature.with(
      \.parameterClause.parameters, FunctionParameterListSyntax(newParams))
    if returnType != nil {
      sig = sig.with(\.returnClause!.type, returnType!)
    }
    return sig
  }

  func buildFunctionCall(_ pointerArgs: [Int: ExprSyntax]) throws -> ExprSyntax {
    let params = base.signature.parameterClause.parameters
    let labeledArgs: [LabeledExprSyntax] = params.enumerated().map { (i, param) in
      let arg: ExprSyntax
      if let overrideArg = pointerArgs[i] {
        arg = overrideArg
      } else if isInout(param.type) {
        arg = ExprSyntax("&\(param.name)")
      } else {
        arg = ExprSyntax("\(param.name)")
      }
      // The compiler emits warnings if you unnecessarily escape labels in function calls
      let firstName = param.firstName.trimmed
      let label: TokenSyntax? = firstName.text == "_" ? nil : firstName.withoutBackticks
      return LabeledExprSyntax(
        label: label, colon: label != nil ? .colonToken() : nil, expression: arg,
        trailingComma: i < params.count - 1 ? .commaToken() : nil)
    }
    let call = ExprSyntax(
      FunctionCallExprSyntax(
        calledExpression: DeclReferenceExprSyntax(baseName: base.name),
        leftParen: .leftParenToken(),
        arguments: LabeledExprListSyntax(labeledArgs), rightParen: .rightParenToken()))
    if base.name.tokenKind == .keyword(.`init`) {
      return "unsafe self.\(call)"
    }
    return "unsafe \(call)"
  }
}

struct CxxSpanThunkBuilder: SpanBoundsThunkBuilder, ParamBoundsThunkBuilder {
  public let base: BoundsCheckedThunkBuilder
  public let index: Int
  public let funcDecl: FunctionParts
  public let typeMappings: [String: String]
  public let node: SyntaxProtocol
  public let nonescaping: Bool
  // Exposes the parameter as Span<[Mutable]Cell<T>> instead of [inout Mutable]Span<T>.
  public let cellSpan: Bool
  let isSizedBy: Bool = false
  let isParameter: Bool = true

  func buildFunctionSignature(_ argTypes: [Int: TypeSyntax?], _ returnType: TypeSyntax?) throws
    -> FunctionSignatureSyntax
  {
    var types = argTypes
    types[index] = try newType
    return try base.buildFunctionSignature(types, returnType)
  }

  func buildSpanUnwraps() throws -> [CodeBlockItemSyntax.Item] {
    var res = try base.buildSpanUnwraps()
    if cellSpan {
      res.append(CodeBlockItemSyntax.Item(try VariableDeclSyntax(
        "let \(unwrappedName) = \(name).withUnsafeBufferPointer { unsafe $0 }")))
      res.append(CodeBlockItemSyntax.Item(StmtSyntax("defer { _fixLifetime(\(name)) }")))
    }
    return res
  }

  func buildFunctionCall(_ pointerArgs: [Int: ExprSyntax]) throws -> ExprSyntax {
    var args = pointerArgs
    let typeName = getUnattributedType(oldType).description
    let castName =
      if typeMappings[typeName] == typeName {
        ".init"  // std::span is not hidden behind any type alias, can't name it using Swift syntax
      } else {
        typeName // use the concrete type for readability, and to be polite to the typechecker
      }
    assert(args[index] == nil)

    let (element, isConst) = dropCxxQualifiers(try genericArg)
    if cellSpan {
      // The span has been unwrapped by `buildSpanUnwraps`. Rebind the cells to their elements.
      let start = castCellPointer(
        "\(unwrappedName).baseAddress", pointee: element, mutable: !isConst, optional: true)
      let buffer = isConst ? "UnsafeBufferPointer" : "UnsafeMutableBufferPointer"
      args[index] = ExprSyntax(
        "\(raw: castName)(\(raw: buffer)<\(element.trimmed)>(start: \(start), count: \(unwrappedName).count))")
      return try base.buildFunctionCall(args)
    }
    if isConst {
      args[index] = ExprSyntax("\(raw: castName)(\(raw: name))")
      return try base.buildFunctionCall(args)
    } else {
      args[index] = ExprSyntax("\(raw: castName)(\(unwrappedName))")
      let call = try base.buildFunctionCall(args)

      // MutableSpan - unlike Span - cannot be bitcast to std::span due to being ~Copyable,
      // so unwrap it to an UnsafeMutableBufferPointer that we can cast
      let unwrappedCall = ExprSyntax(
        """
        \(name).withUnsafeMutableBufferPointer { \(unwrappedName) in
          return \(call)
        }
        """)
      return unwrappedCall
    }
  }
}

struct CxxSpanReturnThunkBuilder: SpanBoundsThunkBuilder {
  public let base: BoundsCheckedThunkBuilder
  public let funcDecl: FunctionParts
  public let typeMappings: [String: String]
  public let node: SyntaxProtocol
  public let cellSpan: Bool
  let isParameter: Bool = false

  var oldType: TypeSyntax {
    return signature.returnClause!.type
  }

  func buildFunctionSignature(_ argTypes: [Int: TypeSyntax?], _ returnType: TypeSyntax?) throws
    -> FunctionSignatureSyntax
  {
    assert(returnType == nil)
    return try base.buildFunctionSignature(argTypes, newType)
  }

  func buildPreReturnStatements() throws -> [CodeBlockItemSyntax.Item] {
    var res = try base.buildPreReturnStatements()
    if cellSpan {
      let call = try base.buildFunctionCall([:])
      res.append(CodeBlockItemSyntax.Item(try VariableDeclSyntax(
        "let _resultValue = \(call)")))
    }
    return res
  }

  func buildFunctionCall(_ pointerArgs: [Int: ExprSyntax]) throws -> ExprSyntax {
    let (element, isConst) = dropCxxQualifiers(try genericArg)
    if cellSpan {
      // The call has already been bound to `_resultValue` by `buildPreReturnStatements`. data()
      // is imported as an implicitly unwrapped Optional, and may be null for an empty span.
      assert(pointerArgs.isEmpty)
      let dataPointer = isConst ? "UnsafePointer" : "UnsafeMutablePointer"
      let cell = getCellType(pointee: element, mutable: !isConst)
      return """
        unsafe _swiftifyOverrideLifetime(Span(_unsafeElements: UnsafeBufferPointer(start: UnsafeRawPointer(_resultValue.data() as \(raw: dataPointer)<\(element.trimmed)>?)?.assumingMemoryBound(to: \(cell).self), count: Int(_resultValue.size()))), copying: ())
        """
    }
    let call = try base.buildFunctionCall(pointerArgs)
    let cast =
      if isConst {
        "Span"
      } else {
        "MutableSpan"
      }
    return "unsafe _swiftifyOverrideLifetime(\(raw: cast)(_unsafeCxxSpan: \(call)), copying: ())"
  }
}

/// Wraps a C++ reference or `__single` pointer return value, imported as
/// `Unsafe[Mutable]Pointer<T>`, in a `Ref<MutableCell<T>>` (or `Ref<Cell<T>>`
/// for const pointees). A nullable pointer, imported as an Optional or
/// implicitly unwrapped Optional, is wrapped in an Optional `Ref`.
/// `MutableCell` and `Cell` have the same layout as
/// `T`, so the pointer can be rebound. The cells give interior mutability, so
/// the `Ref` stays sound even when C++ mutates the referenced value while it
/// is alive. The stdlib types are qualified, because `Ref` and `Cell` are
/// common names for C++ types too.
struct CxxReferenceReturnThunkBuilder: ForwardingThunkBuilder {
  public let base: BoundsCheckedThunkBuilder
  public let funcDecl: FunctionParts
  public let typeMappings: [String: String]?
  public let node: SyntaxProtocol

  var returnType: TypeSyntax {
    getUnattributedType(getSwiftifyExprType(funcDecl, .return))
  }

  var isOptional: Bool {
    returnType.is(OptionalTypeSyntax.self)
      || returnType.is(ImplicitlyUnwrappedOptionalTypeSyntax.self)
  }

  // The non-optional pointer type, looking through typedefs like
  // `using reference = value_type &`, which ClangImporter desugars for us.
  var pointerType: TypeSyntax {
    let type = peelOptionalType(returnType).trimmed
    if let desugared = typeMappings?[type.description] {
      return TypeSyntax("\(raw: desugared)")
    }
    return type
  }

  var cellType: TypeSyntax {
    get throws {
      // getCellType also looks through Optional, so make sure there is only one.
      guard pointerType.is(IdentifierTypeSyntax.self), let cell = getCellType(pointerType) else {
        throw DiagnosticError(
          "expected Unsafe[Mutable]Pointer<T> type for reference, got '\(returnType)'",
          node: node)
      }
      return cell
    }
  }

  func buildFunctionSignature(_ argTypes: [Int: TypeSyntax?], _ returnType: TypeSyntax?) throws
    -> FunctionSignatureSyntax
  {
    assert(returnType == nil)
    let ref = TypeSyntax("Swift::Ref<\(try cellType)>")
    return try base.buildFunctionSignature(argTypes, isOptional ? TypeSyntax("\(ref)?") : ref)
  }

  func buildPreReturnStatements() throws -> [CodeBlockItemSyntax.Item] {
    var res = try base.buildPreReturnStatements()
    // Bind the non-nil result to `_resultValue` so that the return expression
    // below can unconditionally construct the `Ref`. The call is parenthesized,
    // since it may end in a trailing closure (e.g. to unwrap a MutableSpan),
    // which is not allowed in a `guard` condition.
    if isOptional {
      let call = try base.buildFunctionCall([:])
      res.append(
        CodeBlockItemSyntax.Item(
          StmtSyntax(
            """
            guard let _resultValue = (\(call)) else {
              return nil
            }
            """)))
    }
    return res
  }

  func buildFunctionCall(_ pointerArgs: [Int: ExprSyntax]) throws -> ExprSyntax {
    // The call was already made by buildPreReturnStatements if the result is optional.
    assert(!isOptional || pointerArgs.isEmpty)
    let pointer = isOptional ? "_resultValue" : try base.buildFunctionCall(pointerArgs)
    let cell = try cellType
    return """
      unsafe _swiftifyOverrideLifetime(Swift::Ref(unsafeAddress: UnsafeRawPointer(\(pointer)).assumingMemoryBound(to: \(cell).self), borrowing: ()), copying: ())
      """
  }
}

protocol BoundsThunkBuilder: ForwardingThunkBuilder {
  var oldType: TypeSyntax { get }
  var newType: TypeSyntax { get throws }
  var funcDecl: FunctionParts { get }
}

extension BoundsThunkBuilder {
  var signature: FunctionSignatureSyntax {
    funcDecl.signature
  }
}

protocol SpanBoundsThunkBuilder: BoundsThunkBuilder {
  var typeMappings: [String: String] { get }
  var node: SyntaxProtocol { get }
  var isParameter: Bool { get }
  // Exposes the std::span as Span<[Mutable]Cell<T>> instead of [inout Mutable]Span<T>.
  var cellSpan: Bool { get }
}
extension SpanBoundsThunkBuilder {
  var desugaredType: TypeSyntax {
    get throws {
      let typeName = getUnattributedType(oldType).description
      guard let desugaredTypeName = typeMappings[typeName] else {
        throw DiagnosticError(
          "unable to desugar type with name '\(typeName)'", node: node)
      }
      return TypeSyntax("\(raw: getUnqualifiedStdName(desugaredTypeName)!)")
    }
  }
  var genericArg: TypeSyntax {
    get throws {
      guard let idType = try desugaredType.as(IdentifierTypeSyntax.self) else {
        throw DiagnosticError(
          "unexpected non-identifier type '\(try desugaredType)', expected a std::span type",
          node: try desugaredType)
      }
      guard let genericArgumentClause = idType.genericArgumentClause else {
        throw DiagnosticError(
          "missing generic type argument clause expected after \(idType)", node: idType)
      }
      guard let firstArg = genericArgumentClause.arguments.first else {
        throw DiagnosticError(
          "expected at least 1 generic type argument for std::span type '\(idType)', found '\(genericArgumentClause)'",
          node: genericArgumentClause.arguments)
      }
      guard let arg = TypeSyntax(firstArg.argument) else {
        throw DiagnosticError(
          "invalid generic type argument '\(firstArg.argument)'",
          node: firstArg.argument)
      }
      return arg
    }
  }
  var newType: TypeSyntax {
    get throws {
      let (strippedArg, isConst) = dropCxxQualifiers(try genericArg)
      if cellSpan {
        return replaceBaseType(
          oldType, TypeSyntax("Span<\(getCellType(pointee: strippedArg, mutable: !isConst))>"))
      }
      let mutablePrefix =
        if isConst {
          ""
        } else {
          "Mutable"
        }
      let mainType = replaceBaseType(
        oldType,
        TypeSyntax("\(raw: mutablePrefix)Span<\(raw: strippedArg)>"))
      if !isConst && isParameter {
        return TypeSyntax("inout \(mainType)")
      }
      return mainType
    }
  }
}

protocol PointerBoundsThunkBuilder: BoundsThunkBuilder {
  var nullable: Bool { get }
  var isSizedBy: Bool { get }
  var isOrNull: Bool { get }
  var nullableAsEmptySpan: Bool { get }
  var generateSpan: Bool { get }
  var isParameter: Bool { get }
  // Exposes the buffer as Span<[Mutable]Cell<T>> instead of [inout Mutable]Span<T>.
  var cellSpan: Bool { get }
}

extension PointerBoundsThunkBuilder {
  // Whether the wrapper exposes the buffer parameter / return value as an
  // Optional. Only the `*OrNull` variants propagate the underlying nullability;
  // the plain variants always produce a non-Optional Span/buffer pointer
  // (except for projects using the legacy signature).
  var nullable: Bool {
    return (!nullableAsEmptySpan || isOrNull) && oldTypeIsNormalOptional
  }

  var oldTypeIsNormalOptional: Bool { return oldType.is(OptionalTypeSyntax.self) }
  var oldTypeIsAnyOptional: Bool { return oldType.is(OptionalTypeSyntax.self) ||
    oldType.is(ImplicitlyUnwrappedOptionalTypeSyntax.self) }

  // `T` in `Span<[Mutable]Cell<T>>`.
  var cellElementType: TypeSyntax {
    get throws {
      assert(cellSpan && generateSpan && !isSizedBy)
      guard let pointee = getPointeeType(oldType) else {
        throw DiagnosticError(
          "expected Unsafe[Mutable]Pointer<T> type for countedBy, got '\(oldType.trimmed)'",
          node: oldType)
      }
      return pointee
    }
  }

  var newType: TypeSyntax {
    get throws {
      if cellSpan {
        let cell = getCellType(pointee: try cellElementType, mutable: isMutablePointerType(oldType))
        let span = TypeSyntax("Span<\(cell)>")
        return nullable ? TypeSyntax("\(span)?") : span
      }
      if !nullable, let optType = oldType.as(OptionalTypeSyntax.self) {
        return try transformType(optType.wrappedType, generateSpan, isSizedBy, isParameter)
      }
      return try transformType(oldType, generateSpan, isSizedBy, isParameter)
    }
  }

  var countLabel: String {
    return isSizedBy && generateSpan ? "byteCount" : "count"
  }
}

protocol ParamBoundsThunkBuilder: BoundsThunkBuilder {
  var index: Int { get }
  var nonescaping: Bool { get }
}

extension ParamBoundsThunkBuilder {
  var param: FunctionParameterSyntax {
    return getParam(signature, index)
  }

  var oldType: TypeSyntax {
    return param.type
  }

  var name: TokenSyntax {
    param.name
  }

  // The local holding the buffer pointer that a span parameter is unwrapped to.
  var unwrappedName: TokenSyntax {
    TokenSyntax("_\(name.withoutBackticks)Ptr").escapeIfNeeded
  }
}

struct CountedOrSizedReturnPointerThunkBuilder: PointerBoundsThunkBuilder {
  public let base: BoundsCheckedThunkBuilder
  public let countExpr: ExprSyntax
  public let funcDecl: FunctionParts
  public let nonescaping: Bool
  public let isSizedBy: Bool
  public let isOrNull: Bool
  public let nullableAsEmptySpan: Bool
  public let dependencies: [LifetimeDependence]
  public let cellSpan: Bool
  let isParameter: Bool = false

  var generateSpan: Bool { !dependencies.isEmpty }

  var oldType: TypeSyntax {
    return signature.returnClause!.type
  }

  func buildFunctionSignature(_ argTypes: [Int: TypeSyntax?], _ returnType: TypeSyntax?) throws
    -> FunctionSignatureSyntax
  {
    assert(returnType == nil)
    return try base.buildFunctionSignature(argTypes, newType)
  }

  func buildPreReturnStatements() throws -> [CodeBlockItemSyntax.Item] {
    var res = try base.buildPreReturnStatements()
    // For a nullable underlying return, bind the call result to `_resultValue`
    // and emit an early `return nil` so the actual return expression below
    // can be a single, unconditional Span/UBP construction.
    if nullable {
      let call = try base.buildFunctionCall([:])
      res.append(CodeBlockItemSyntax.Item(try VariableDeclSyntax(
        "let _resultValue = \(call)")))
      res.append(CodeBlockItemSyntax.Item(StmtSyntax(
        """
        if unsafe _resultValue == nil {
          return nil
        }
        """)))
    } else if oldTypeIsAnyOptional && generateSpan {
      // Span's `_unsafeStart` requires a non-nil pointer; the underlying
      // function promises to only return null if count is 0, we can handle
      // that by returning a default constructed Span. The precondition helps
      // guard Span's invariants against misbehaving functions. UBP accepts
      // null pointers in its initializer, and does not promise safety, so
      // it doesn't require this check.
      let call = try base.buildFunctionCall([:])
      let cast = try newType
      let attrName = isSizedBy ? "sized_by" : "counted_by"
      let valueName = isSizedBy ? "size" : "count"
      var castToNormalOptional = ""
      if !oldTypeIsNormalOptional {
        let IUOType = oldType.as(ImplicitlyUnwrappedOptionalTypeSyntax.self)!
        // Immediatiely casting to a normal optional guarantees that we don't
        // accidentally unwrap it implicitly
        castToNormalOptional = ": \(IUOType.wrappedType)?"
      }
      res.append(CodeBlockItemSyntax.Item(try VariableDeclSyntax(
        "let _resultValue\(raw: castToNormalOptional) = \(call)")))
      res.append(CodeBlockItemSyntax.Item(StmtSyntax(
        """
        if unsafe _resultValue == nil {
          precondition(\(countExpr) == 0, "\(raw: attrName) may only be null if \(raw: valueName) is 0 (unlike \(raw: attrName)_or_null)")
          return \(raw: cast)()
        }
        """)))
    }
    return res
  }

  func buildFunctionCall(_ pointerArgs: [Int: ExprSyntax]) throws -> ExprSyntax {
    let startLabel =
      if generateSpan {
        "_unsafeStart"
      } else {
        "start"
      }
    var cast = try newType
    var expr: ExprSyntax
    if nullable || (oldTypeIsAnyOptional && generateSpan) {
      // The call has already been bound to `_resultValue` (and the empty
      // case handled with an early return) by `buildPreReturnStatements`.
      if let optType = cast.as(OptionalTypeSyntax.self) {
        cast = optType.wrappedType
      }
      expr =
        """
        \(raw: cast)(\(raw: startLabel): \(raw: try startPointer("_resultValue!")), \(raw: countLabel): Int(\(countExpr)))
        """
    } else {
      // Either input is non-Optional, or output is an UnsafeBufferPointer
      // (whose initializer accepts a nullable start).
      let call = try base.buildFunctionCall(pointerArgs)
      expr =
        """
        \(raw: cast)(\(raw: startLabel): \(try startPointer(call)), \(raw: countLabel): Int(\(countExpr)))
        """
    }
    if generateSpan {
      expr = "_swiftifyOverrideLifetime(\(expr), copying: ())"
    }
    return "unsafe \(expr)"
  }

  func startPointer(_ expr: ExprSyntax) throws -> ExprSyntax {
    if cellSpan {
      let cell = getCellType(pointee: try cellElementType, mutable: isMutablePointerType(oldType))
      return "UnsafeRawPointer(\(expr)).assumingMemoryBound(to: \(cell).self)"
    }
    return castOpaquePointerToRawPointer(expr)
  }

  func castOpaquePointerToRawPointer(_ expr: ExprSyntax) -> ExprSyntax {
    let type = peelOptionalType(oldType)
    if type.canRepresentBasicType(type: OpaquePointer.self) {
      return ExprSyntax("unsafe UnsafeRawPointer(\(expr))")
    }
    return expr
  }

}

struct CountedOrSizedPointerThunkBuilder: ParamBoundsThunkBuilder, PointerBoundsThunkBuilder {
  public let base: BoundsCheckedThunkBuilder
  public let index: Int
  public let countExpr: ExprSyntax
  public let funcDecl: FunctionParts
  public let nonescaping: Bool
  public let isSizedBy: Bool
  public let isOrNull: Bool
  public let nullableAsEmptySpan: Bool
  public let emitBoundCheck: Bool
  // Exposes the parameter as Span<[Mutable]Cell<T>> instead of [inout Mutable]Span<T>.
  public let cellSpan: Bool
  let isParameter: Bool = true

  var generateSpan: Bool { nonescaping }

  func buildFunctionSignature(_ argTypes: [Int: TypeSyntax?], _ returnType: TypeSyntax?) throws
    -> FunctionSignatureSyntax
  {
    var types = argTypes
    types[index] = try newType
    if let countVar = countExpr.as(DeclReferenceExprSyntax.self) {
      let i = try getParameterIndexForDeclRef(signature.parameterClause.parameters, countVar)
      types[i] = nil as TypeSyntax?
    }
    return try base.buildFunctionSignature(types, returnType)
  }

  // We shouldn't need this for any case, but UnsafeBufferPointer?.count is
  // currently seen as unsafe.
  var nullableCountAccessNeedsUnsafe: Bool { !generateSpan }

  func checkBound() -> StmtSyntax {
    let actual: ExprSyntax
    let condition: String
    if nullable {
      let local = TokenSyntax("_\(name.withoutBackticks)Count").escapeIfNeeded
      let unsafeKw = nullableCountAccessNeedsUnsafe ? "unsafe " : ""
      actual = ExprSyntax("\(local)")
      condition = "let \(local) = \(unsafeKw)\(name)?.\(countLabel), \(local) != \(countExpr)"
    } else {
      actual = ExprSyntax("\(name).\(raw: countLabel)")
      condition = "\(actual) != \(countExpr)"
    }
    // Build the message in a local function that is never inlined: this keeps
    // the wrapper small enough to be inlined, and its fast path frame-less.
    // `_fail` takes the function name as an argument so that its body is the
    // same in every wrapper, which lets optimized builds merge them.
    return
      """
      if \(raw: condition) {
        @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {
          @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {
            fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")
          }
          _fail("\(raw: funcDecl.name.withoutBackticks.text)", expected, actual)
        }
        _boundsCheckFailure(\(countExpr), \(actual))
      }
      """
  }

  func buildBasicBoundsExtractions() throws -> [CodeBlockItemSyntax.Item] {
    var res = try base.buildBasicBoundsExtractions()
    if emitBoundCheck {
      return res
    }
    if let countVar = countExpr.as(DeclReferenceExprSyntax.self) {
      let i = try getParameterIndexForDeclRef(signature.parameterClause.parameters, countVar)
      let expr = makeCount()
      let count = castIntToTargetType(expr: expr, type: getParam(signature, i).type)
      res.append(CodeBlockItemSyntax.Item(try VariableDeclSyntax(
        "let \(countVar.baseName) = \(count)")))
    }
    return res
  }
  func buildBasicBoundsChecks() throws -> [CodeBlockItemSyntax.Item] {
    var res = try base.buildBasicBoundsChecks()
    if countExpr.is(DeclReferenceExprSyntax.self),
       emitBoundCheck {
      // Compare this sharer's count against the value bound in
      // buildBasicBoundsExtractions by the chosen extractor.
      res.append(CodeBlockItemSyntax.Item(checkBound()))
    }
    return res
  }
  func buildCompoundBoundsChecks() throws -> [CodeBlockItemSyntax.Item] {
    var res = try base.buildCompoundBoundsChecks()

    if !countExpr.is(DeclReferenceExprSyntax.self) {
      res.append(CodeBlockItemSyntax.Item(checkBound()))
    }
    return res
  }

  func buildSpanUnwraps() throws -> [CodeBlockItemSyntax.Item] {
    var res = try base.buildSpanUnwraps()

    if generateSpan {
      assert(nonescaping)
      let questionMark = if nullable { "?" } else { "" }

      let funcName =
        switch (isSizedBy, isMutablePointerType(oldType) && !cellSpan) {
        case (true, true): "withUnsafeMutableBytes"
        case (true, false): "withUnsafeBytes"
        case (false, true): "withUnsafeMutableBufferPointer"
        case (false, false): "withUnsafeBufferPointer"
        }
      let unwrappedCall = ExprSyntax(
        """
        \(raw: name)\(raw: questionMark).\(raw: funcName) { unsafe $0 }
        """)
      res.append(CodeBlockItemSyntax.Item(try VariableDeclSyntax("let \(unwrappedName) = \(unwrappedCall)")))
      let lifetimeFix = ExprSyntax("_fixLifetime(\(raw: name))")
      let deferLifetime = StmtSyntax("defer { \(lifetimeFix) }")
      res.append(CodeBlockItemSyntax.Item(deferLifetime))
    }

    return res
  }

  func unwrapIfNonnullable(_ expr: ExprSyntax) -> ExprSyntax {
    if !oldTypeIsAnyOptional {
      return ExprSyntax(ForceUnwrapExprSyntax(expression: expr))
    }
    return expr
  }

  func castIntToTargetType(expr: ExprSyntax, type: TypeSyntax) -> ExprSyntax {
    if type.canRepresentBasicType(type: Int.self) {
      return expr
    }
    return ExprSyntax("\(type)(exactly: \(expr))!")
  }

  func makeCount() -> ExprSyntax {
    if nullable, let countVar = countExpr.as(DeclReferenceExprSyntax.self) {
      var isUnsafe = false
      let chain = chainedNullableCount(name: countVar.baseName, isUnsafe: &isUnsafe)
      let unsafeKw = isUnsafe ? "unsafe " : ""
      return ExprSyntax("\(raw: unsafeKw)\(chain)")
    }
    return ExprSyntax("\(name).\(raw: countLabel)")
  }

  func chainedNullableCount(name: TokenSyntax, isUnsafe: inout Bool) -> ExprSyntax {
    guard nullable,
          let myCountVar = countExpr.as(DeclReferenceExprSyntax.self),
          myCountVar.baseName.text == name.text else {
      return base.chainedNullableCount(name: name, isUnsafe: &isUnsafe)
    }
    isUnsafe = isUnsafe || nullableCountAccessNeedsUnsafe
    let rest = base.chainedNullableCount(name: name, isUnsafe: &isUnsafe)
    return ExprSyntax("\(self.name)?.\(raw: countLabel) ?? \(rest)")
  }

  func castPointerToTargetType(_ baseAddress: ExprSyntax) throws -> ExprSyntax {
    let type = peelOptionalType(oldType)
    if type.canRepresentBasicType(type: OpaquePointer.self) {
      return ExprSyntax("OpaquePointer(\(baseAddress))")
    }
    if isSizedBy {
      if let pointeeType = getPointeeType(type) {
        let unwrap = oldTypeIsAnyOptional ? "?" : "" // already unwrapped with "!" otherwise
        return "\(baseAddress)\(raw: unwrap).assumingMemoryBound(to: \(pointeeType).self)"
      }
    }
    return baseAddress
  }

  func getPointerArg() throws -> ExprSyntax {
    let qMark = nullable ? "?" : ""
    return unwrapIfNonnullable("\(name)\(raw: qMark).baseAddress")
  }

  func buildFunctionCall(_ argOverrides: [Int: ExprSyntax]) throws -> ExprSyntax {
    var args = argOverrides
    assert(args[index] == nil)
    if generateSpan {
      assert(nonescaping)
      let questionMark = if nullable { "?" } else { "" }
      let argExpr = ExprSyntax("\(unwrappedName)\(raw: questionMark).baseAddress")
      if cellSpan {
        // Rebind the cells to their elements.
        args[index] = castCellPointer(
          unwrapIfNonnullable(argExpr), pointee: try cellElementType,
          mutable: isMutablePointerType(oldType), optional: oldTypeIsAnyOptional)
        return try base.buildFunctionCall(args)
      }
      args[index] = try castPointerToTargetType(unwrapIfNonnullable(argExpr))
      return try base.buildFunctionCall(args)
    }

    args[index] = try castPointerToTargetType(getPointerArg())
    return try base.buildFunctionCall(args)
  }
}

func getArgumentByName(_ argumentList: LabeledExprListSyntax, _ name: String) throws -> ExprSyntax {
  guard
    let arg = argumentList.first(where: {
      return $0.label?.text == name
    })
  else {
    throw DiagnosticError(
      "no argument with name '\(name)' in '\(argumentList)'", node: argumentList)
  }
  return arg.expression
}

func getOptionalArgumentByName(_ argumentList: LabeledExprListSyntax, _ name: String) -> ExprSyntax?
{
  return argumentList.first(where: {
    $0.label?.text == name
  })?.expression
}

func getParameterIndexForParamName(
  _ parameterList: FunctionParameterListSyntax, _ name: String
) -> Int? {
  return
    parameterList.enumerated().first(where: {
      (_: Int, param: FunctionParameterSyntax) in
      let paramenterName = param.secondName ?? param.firstName
      return paramenterName.trimmed.text == name
    })?.offset
}

func getParameterIndexForParamName(
  _ parameterList: FunctionParameterListSyntax, _ tok: TokenSyntax
) throws -> Int {
  let name = tok.text
  guard
    let index = getParameterIndexForParamName(parameterList, name)
  else {
    throw DiagnosticError("no parameter with name '\(name)' in '\(parameterList)'", node: tok)
  }
  return index
}

func getParameterIndexForDeclRef(
  _ parameterList: FunctionParameterListSyntax, _ ref: DeclReferenceExprSyntax
) throws -> Int {
  return try getParameterIndexForParamName(parameterList, ref.baseName)
}

func parseEnumName(_ expr: ExprSyntax) throws -> String {
  var exprLocal = expr
  if let callExpr = expr.as(FunctionCallExprSyntax.self) {
    exprLocal = callExpr.calledExpression
  }
  guard let dotExpr = exprLocal.as(MemberAccessExprSyntax.self) else {
    throw DiagnosticError(
      "expected enum literal as argument, got '\(expr)'",
      node: expr)
  }
  return dotExpr.declName.baseName.text
}

func parseEnumArgs(_ expr: ExprSyntax) throws -> LabeledExprListSyntax {
  guard let callExpr = expr.as(FunctionCallExprSyntax.self) else {
    throw DiagnosticError(
      "expected call to enum constructor, got '\(expr)'",
      node: expr)
  }
  return callExpr.arguments
}

func getIntLiteralValue(_ expr: ExprSyntax) throws -> Int {
  guard let intLiteral = expr.as(IntegerLiteralExprSyntax.self) else {
    throw DiagnosticError("expected integer literal, got '\(expr)'", node: expr)
  }
  guard let res = intLiteral.representedLiteralValue else {
    throw DiagnosticError("expected integer literal, got '\(expr)'", node: expr)
  }
  return res
}

func getBoolLiteralValue(_ expr: ExprSyntax) throws -> Bool {
  guard let boolLiteral = expr.as(BooleanLiteralExprSyntax.self) else {
    throw DiagnosticError("expected boolean literal, got '\(expr)'", node: expr)
  }
  switch boolLiteral.literal.tokenKind {
  case .keyword(.true):
    return true
  case .keyword(.false):
    return false
  default:
    throw DiagnosticError("expected bool literal, got '\(expr)'", node: expr)
  }
}

func parseSwiftifyExpr(_ expr: ExprSyntax) throws -> SwiftifyExpr {
  let enumName = try parseEnumName(expr)
  switch enumName {
  case "param":
    let argumentList = try parseEnumArgs(expr)
    if argumentList.count != 1 {
      throw DiagnosticError(
        "expected single argument to _SwiftifyExpr.param, got \(argumentList.count) arguments",
        node: expr)
    }
    let pointerParamIndexArg = argumentList[argumentList.startIndex]
    let pointerParamIndex: Int = try getIntLiteralValue(pointerParamIndexArg.expression)
    return .param(pointerParamIndex)
  case "return": return .return
  case "self": return .`self`
  default:
    throw DiagnosticError(
      "expected 'param', 'return', or 'self', got '\(enumName)'",
      node: expr)
  }
}

func parseCountedByEnum(
  _ enumConstructorExpr: FunctionCallExprSyntax, _ signature: FunctionSignatureSyntax,
  _ rewriter: CountExprRewriter, isOrNull: Bool, nullableAsEmptySpan: Bool
) throws -> ParamInfo {
  let argumentList = enumConstructorExpr.arguments
  let pointerExprArg = try getArgumentByName(argumentList, "pointer")
  let pointerExpr: SwiftifyExpr = try parseSwiftifyExpr(pointerExprArg)
  let countExprArg = try getArgumentByName(argumentList, "count")
  guard let countExprStringLit = countExprArg.as(StringLiteralExprSyntax.self) else {
    throw DiagnosticError(
      "expected string literal for 'count' parameter, got \(countExprArg)", node: countExprArg)
  }
  let unwrappedCountExpr = ExprSyntax(stringLiteral: countExprStringLit.representedLiteralValue!)
  let rewrittenCountExpr = rewriter.visit(unwrappedCountExpr)
  if let countVar = rewrittenCountExpr.as(DeclReferenceExprSyntax.self) {
    // Perform this lookup here so we can override the position to point to the string literal
    // instead of line 1, column 1
    do {
      _ = try getParameterIndexForDeclRef(signature.parameterClause.parameters, countVar)
    } catch let error as DiagnosticError {
      throw DiagnosticError(error.description, node: countExprStringLit, notes: error.notes)
    }
  }
  return CountedBy(
    pointerIndex: pointerExpr, count: rewrittenCountExpr, sizedBy: false, isOrNull: isOrNull,
    nonescaping: false, dependencies: [], original: ExprSyntax(enumConstructorExpr),
    nullableAsEmptySpan: nullableAsEmptySpan)
}

func parseSizedByEnum(
  _ enumConstructorExpr: FunctionCallExprSyntax, _ rewriter: CountExprRewriter, isOrNull: Bool,
  nullableAsEmptySpan: Bool
) throws -> ParamInfo {
  let argumentList = enumConstructorExpr.arguments
  let pointerExprArg = try getArgumentByName(argumentList, "pointer")
  let pointerExpr: SwiftifyExpr = try parseSwiftifyExpr(pointerExprArg)
  let sizeExprArg = try getArgumentByName(argumentList, "size")
  guard let sizeExprStringLit = sizeExprArg.as(StringLiteralExprSyntax.self) else {
    throw DiagnosticError(
      "expected string literal for 'size' parameter, got \(sizeExprArg)", node: sizeExprArg)
  }
  let unwrappedCountExpr = ExprSyntax(stringLiteral: sizeExprStringLit.representedLiteralValue!)
  let rewrittenCountExpr = rewriter.visit(unwrappedCountExpr)
  return CountedBy(
    pointerIndex: pointerExpr, count: rewrittenCountExpr, sizedBy: true, isOrNull: isOrNull,
    nonescaping: false, dependencies: [], original: ExprSyntax(enumConstructorExpr),
    nullableAsEmptySpan: nullableAsEmptySpan)
}

func parseEndedByEnum(_ enumConstructorExpr: FunctionCallExprSyntax) throws -> ParamInfo {
  throw DiagnosticError("endedBy support not yet implemented", node: enumConstructorExpr)
}

func parseCellSpan(_ enumConstructorExpr: FunctionCallExprSyntax) throws -> SwiftifyExpr {
  let pointerExprArg = try getArgumentByName(enumConstructorExpr.arguments, "pointer")
  let pointerExpr = try parseSwiftifyExpr(pointerExprArg)
  switch pointerExpr {
  case .param:
    return pointerExpr
  case .return:
    throw DiagnosticError(
      "cellSpan is not supported for the return value", node: pointerExprArg)
  case .self:
    throw DiagnosticError("cellSpan is not supported for 'self'", node: pointerExprArg)
  }
}

func parseNonEscaping(_ enumConstructorExpr: FunctionCallExprSyntax) throws -> Int {
  let argumentList = enumConstructorExpr.arguments
  let pointerExprArg = try getArgumentByName(argumentList, "pointer")
  let pointerExpr: SwiftifyExpr = try parseSwiftifyExpr(pointerExprArg)
  let pointerParamIndex: Int = paramOrReturnIndex(pointerExpr)
  return pointerParamIndex
}

func parseReference(
  _ enumConstructorExpr: FunctionCallExprSyntax, _ signature: FunctionSignatureSyntax,
  _ typeMappings: [String: String]?
) throws -> ParamInfo {
  let argumentList = enumConstructorExpr.arguments
  let pointerExprArg = try getArgumentByName(argumentList, "pointer")
  let pointerExpr: SwiftifyExpr = try parseSwiftifyExpr(pointerExprArg)
  if pointerExpr != .return {
    throw DiagnosticError(
      "reference is currently only supported for the return value", node: pointerExprArg)
  }
  if signature.returnClause == nil {
    throw DiagnosticError("reference requires a return value", node: pointerExprArg)
  }
  return CxxReference(
    pointerIndex: pointerExpr, typeMappings: typeMappings,
    original: ExprSyntax(enumConstructorExpr))
}

func parseLifetimeDependence(_ enumConstructorExpr: FunctionCallExprSyntax) throws -> (
  SwiftifyExpr, LifetimeDependence
) {
  let argumentList = enumConstructorExpr.arguments
  let pointer: SwiftifyExpr = try parseSwiftifyExpr(try getArgumentByName(argumentList, "pointer"))
  let dependsOnArg = try getArgumentByName(argumentList, "dependsOn")
  let dependsOn: SwiftifyExpr = try parseSwiftifyExpr(dependsOnArg)
  if dependsOn == .`return` {
    throw DiagnosticError("lifetime cannot depend on the return value", node: dependsOnArg)
  }
  let type = try getArgumentByName(argumentList, "type")
  let depType: DependenceType
  switch try parseEnumName(type) {
  case "borrow":
    depType = .borrow
  case "copy":
    depType = .copy
  default:
    throw DiagnosticError("expected '.copy' or '.borrow', got '\(type)'", node: type)
  }
  let dependence = LifetimeDependence(dependsOn: dependsOn, type: depType)
  return (pointer, dependence)
}

func parseStringLiteralDict(_ dictExpr: DictionaryExprSyntax) throws -> [String: String] {
  var dict: [String: String] = [:]
  switch dictExpr.content {
  case .colon(_):
    return dict
  case .elements(let types):
    for element in types {
      guard let key = element.key.as(StringLiteralExprSyntax.self) else {
        throw DiagnosticError("expected a string literal, got '\(element.key)'", node: element.key)
      }
      guard let value = element.value.as(StringLiteralExprSyntax.self) else {
        throw DiagnosticError(
          "expected a string literal, got '\(element.value)'", node: element.value)
      }
      dict[key.representedLiteralValue!] = value.representedLiteralValue!
    }
  @unknown default:
    throw DiagnosticError("unknown dictionary literal", node: dictExpr)
  }
  return dict
}

// The trailing labeled parameters follow the variadic _SwiftifyInfo list, so
// they are peeled off the end one at a time, in reverse declaration order.
func takeTrailingArg(_ arguments: inout [LabeledExprSyntax], labeled label: String) -> ExprSyntax? {
  guard let last = arguments.last, last.label?.trimmed.text == label else {
    return nil
  }
  arguments.removeLast()
  return last.expression
}

func parseTypeMappingDict(_ expr: ExprSyntax) throws -> [String: String] {
  guard let dictExpr = expr.as(DictionaryExprSyntax.self) else {
    throw DiagnosticError("expected a dictionary literal, got '\(expr)'", node: expr)
  }
  return try parseStringLiteralDict(dictExpr)
}

func parseStringLiteralValue(_ expr: ExprSyntax) throws -> String? {
  guard let stringLitExpr = expr.as(StringLiteralExprSyntax.self) else {
    throw DiagnosticError("expected a string literal, got '\(expr)'", node: expr)
  }
  return stringLitExpr.representedLiteralValue
}

func parseCxxSpansInSignature(
  _ signature: FunctionSignatureSyntax,
  _ typeMappings: [String: String]?
) throws -> [ParamInfo] {
  guard let typeMappings else {
    return []
  }
  var result: [ParamInfo] = []
  let process: (TypeSyntax, SwiftifyExpr, SyntaxProtocol) throws -> Void = { type, expr, orig in
    let typeName = getUnattributedType(type).description
    if let desugaredType = typeMappings[typeName] {
      if let unqualifiedDesugaredType = getUnqualifiedStdName(desugaredType) {
        if unqualifiedDesugaredType.starts(with: "span<") {
          result.append(
            CxxSpan(
              pointerIndex: expr, nonescaping: false,
              dependencies: [], typeMappings: typeMappings, original: orig))
        }
      }
    }
  }
  for (idx, param) in signature.parameterClause.parameters.enumerated() {
    try process(param.type, .param(idx + 1), param)
  }
  if let retClause = signature.returnClause {
    try process(retClause.type, .`return`, retClause)
  }
  return result
}

func parseMacroParam(
  _ paramExpr: ExprSyntax, _ signature: FunctionSignatureSyntax, _ rewriter: CountExprRewriter,
  nonescapingPointers: inout Set<Int>,
  cellSpanPointers: inout [(pointer: SwiftifyExpr, node: SyntaxProtocol)],
  lifetimeDependencies: inout [SwiftifyExpr: [LifetimeDependence]],
  nullableAsEmptySpan: Bool,
  typeMappings: [String: String]?
) throws -> ParamInfo? {
  guard let enumConstructorExpr = paramExpr.as(FunctionCallExprSyntax.self) else {
    throw DiagnosticError(
      "expected _SwiftifyInfo enum literal as argument, got '\(paramExpr)'", node: paramExpr)
  }
  let enumName = try parseEnumName(paramExpr)
  switch enumName {
  case "countedBy":
    return try parseCountedByEnum(
      enumConstructorExpr, signature, rewriter, isOrNull: false,
      nullableAsEmptySpan: nullableAsEmptySpan)
  case "countedByOrNull":
    return try parseCountedByEnum(
      enumConstructorExpr, signature, rewriter, isOrNull: true,
      nullableAsEmptySpan: nullableAsEmptySpan)
  case "sizedBy":
    return try parseSizedByEnum(
      enumConstructorExpr, rewriter, isOrNull: false,
      nullableAsEmptySpan: nullableAsEmptySpan)
  case "sizedByOrNull":
    return try parseSizedByEnum(
      enumConstructorExpr, rewriter, isOrNull: true,
      nullableAsEmptySpan: nullableAsEmptySpan)
  case "endedBy": return try parseEndedByEnum(enumConstructorExpr)
  case "nonescaping":
    let index = try parseNonEscaping(enumConstructorExpr)
    nonescapingPointers.insert(index)
    return nil
  case "lifetimeDependence":
    let (expr, dependence) = try parseLifetimeDependence(enumConstructorExpr)
    lifetimeDependencies[expr, default: []].append(dependence)
    // We assume pointers annotated with lifetimebound do not escape.
    let fromIdx = paramOrReturnIndex(dependence.dependsOn)
    if dependence.type == DependenceType.copy && fromIdx != 0 {
      nonescapingPointers.insert(fromIdx)
    }
    // The escaping is controlled when a parameter is the target of a lifetimebound.
    // So we want to do the transformation to Swift's Span.
    let idx = paramOrReturnIndex(expr)
    if idx != -1 {
      nonescapingPointers.insert(idx)
    }
    return nil
  case "reference":
    return try parseReference(enumConstructorExpr, signature, typeMappings)
  case "cellSpan":
    let pointerExpr = try parseCellSpan(enumConstructorExpr)
    if cellSpanPointers.contains(where: { $0.pointer == pointerExpr }) {
      throw DiagnosticError(
        "multiple cellSpan entries for \(pointerExpr)", node: enumConstructorExpr)
    }
    cellSpanPointers.append((pointerExpr, enumConstructorExpr))
    return nil
  default:
    throw DiagnosticError(
      "expected 'countedBy', 'countedByOrNull', 'sizedBy', 'sizedByOrNull', 'endedBy', 'nonescaping', 'lifetimeDependence', 'reference' or 'cellSpan', got '\(enumName)'",
      node: enumConstructorExpr)
  }
}

func checkArgs(_ args: [ParamInfo], _ funcComponents: FunctionParts) throws {
  var argByIndex: [Int: ParamInfo] = [:]
  var ret: ParamInfo? = nil
  let paramCount = funcComponents.signature.parameterClause.parameters.count
  for pointerInfo in args {
    if pointerInfo is CxxReference && pointerInfo.dependencies.isEmpty {
      // Without lifetime info there is nothing to transform, and the overload
      // would have the same signature as the original.
      throw DiagnosticError(
        "reference requires a lifetimeDependence on the same value", node: pointerInfo.original)
    }
    switch pointerInfo.pointerIndex {
    case .param(let i):
      if i < 1 || i > paramCount {
        let noteMessage =
          paramCount > 0
          ? "function \(funcComponents.name) has parameter indices 1..\(paramCount)"
          : "function \(funcComponents.name) has no parameters"
        throw DiagnosticError(
          "pointer index out of bounds", node: pointerInfo.original,
          notes: [
            Note(node: Syntax(funcComponents.name), message: MacroExpansionNoteMessage(noteMessage))
          ])
      }
      if argByIndex[i] != nil {
        throw DiagnosticError(
          "multiple _SwiftifyInfos referring to parameter with index "
            + "\(i): \(pointerInfo) and \(argByIndex[i]!)", node: pointerInfo.original)
      }
      argByIndex[i] = pointerInfo
    case .return:
      if ret != nil {
        throw DiagnosticError(
          "multiple _SwiftifyInfos referring to return value: \(pointerInfo) and \(ret!)",
          node: pointerInfo.original)
      }
      ret = pointerInfo
    case .self:
      throw DiagnosticError("do not annotate self", node: pointerInfo.original)
    }
  }
}

func paramOrReturnIndex(_ expr: SwiftifyExpr) -> Int {
  switch expr {
  case .param(let i): return i
  case .`self`: return 0
  case .return: return -1
  }
}

func setNonescapingPointers(_ args: inout [ParamInfo], _ nonescapingPointers: Set<Int>) {
  for i in args.indices
  where nonescapingPointers.contains(paramOrReturnIndex(args[i].pointerIndex)) {
    args[i].nonescaping = true
  }
}

func setLifetimeDependencies(
  _ args: inout [ParamInfo], _ lifetimeDependencies: [SwiftifyExpr: [LifetimeDependence]]
) {
  for i in args.indices {
    if let dependencies = lifetimeDependencies[args[i].pointerIndex] {
      args[i].dependencies = dependencies
    }
  }
}

// Exposes a lifetime-dependent std::span or countedBy return value as Span<[Mutable]Cell<T>>
// rather than MutableSpan<T> (or Span<T>). MutableCell and Cell have the same layout as T, so the
// elements can be rebound. Returns whether there is such a return value.
func setCellSpanReturn(_ args: inout [ParamInfo]) -> Bool {
  for i in args.indices where args[i].pointerIndex == .return && !args[i].dependencies.isEmpty {
    if var countedBy = args[i] as? CountedBy, !countedBy.sizedBy {
      countedBy.cellSpan = true
      args[i] = countedBy
      return true
    }
    if var span = args[i] as? CxxSpan {
      span.cellSpan = true
      args[i] = span
      return true
    }
  }
  return false
}

// Exposes the parameters in `cellSpanPointers` as Span<[Mutable]Cell<T>> rather than
// inout MutableSpan<T> (or Span<T>), so that callers can pass aliased buffers. Only non-escaping
// countedBy and std::span parameters without lifetime dependencies are supported. Returns whether
// there is such a parameter.
func setCellSpanParams(
  _ args: inout [ParamInfo], _ cellSpanPointers: [(pointer: SwiftifyExpr, node: SyntaxProtocol)],
  _ lifetimeDependencies: [SwiftifyExpr: [LifetimeDependence]]
) throws -> Bool {
  let dependedOn = Set(lifetimeDependencies.values.joined().map(\.dependsOn))
  for (pointer, node) in cellSpanPointers {
    guard let i = args.firstIndex(where: { $0.pointerIndex == pointer }) else {
      throw DiagnosticError(
        "cellSpan requires a countedBy, countedByOrNull or std::span parameter", node: node)
    }
    if !args[i].nonescaping {
      throw DiagnosticError("cellSpan requires a nonescaping parameter", node: node)
    }
    if dependedOn.contains(pointer) || !args[i].dependencies.isEmpty {
      throw DiagnosticError(
        "cellSpan is not supported for a parameter with a lifetimeDependence", node: node)
    }
    if var countedBy = args[i] as? CountedBy, !countedBy.sizedBy {
      countedBy.cellSpan = true
      args[i] = countedBy
    } else if var span = args[i] as? CxxSpan {
      span.cellSpan = true
      args[i] = span
    } else {
      throw DiagnosticError(
        "cellSpan requires a countedBy, countedByOrNull or std::span parameter", node: node)
    }
  }
  return !cellSpanPointers.isEmpty
}

// For each count parameter shared by two or more `CountedBy` parameter
// entries, pick one entry to be the count extractor and mark the rest as
// checkers. The extractor binds `let <count> = <param>.count`. The checkers
// emit a bounds-check against <count>.
// If all entries have an Optional type, the extractor will involve all of them,
// like so: `let <count> = p1?.count ?? p2?.count ?? p3?.count ?? 0`. However
// `p1` in this case is still marked as the extractor while the others are
// checkers: if `p1` is non-nil, `count` is equal to `p1!.count`, but if `p1`
// is nil, it shouldn't be bounds checked anyways. So we can always skip that
// bounds check.
func assignSharedCountExtraction(_ args: inout [ParamInfo], _ funcDecl: FunctionParts) {
  // key: index of count parameter (compound expressions not handled here)
  // value: index of pointer parameter
  var sharers: [Int: [Int]] = [:]
  for (argIdx, arg) in args.enumerated() {
    guard let countedBy = arg as? CountedBy,
          case .param = countedBy.pointerIndex,
          let countVar = countedBy.count.as(DeclReferenceExprSyntax.self),
          let countParamIdx = try? getParameterIndexForDeclRef(
            funcDecl.signature.parameterClause.parameters, countVar)
    else { continue }
    sharers[countParamIdx, default: []].append(argIdx)
  }

  for (_, argIndices) in sharers where argIndices.count >= 2 {
    let sharerIsNullable: [(argIdx: Int, isNullable: Bool)] = argIndices.compactMap { argIdx in
      let countedBy = args[argIdx] as! CountedBy
      guard case .param(let pi) = countedBy.pointerIndex else { return nil }
      let param = getParam(funcDecl, pi - 1)
      return (argIdx, countedBy.isOrNull && param.type.is(OptionalTypeSyntax.self))
    }

    // Prefer a non-Optional pointer so the extraction can skip the optional
    // chain. Otherwise pick the last sharer, so it becomes the outermost
    // builder and the recursive chainedNullableCount calls reach the rest.
    let extractor = sharerIsNullable.last(where: { !$0.isNullable }) ?? sharerIsNullable.last!

    for sharer in sharerIsNullable where sharer.argIdx != extractor.argIdx {
      var cb = args[sharer.argIdx] as! CountedBy
      cb.emitBoundCheck = true
      args[sharer.argIdx] = cb
    }
  }
}

func hasTypeSpecifier(_ attrType: AttributedTypeSyntax, _ specifier: String) -> Bool {
  return attrType.specifiers.contains(where: { e in
    guard let simpleSpec = e.as(SimpleTypeSpecifierSyntax.self) else {
      return false
    }
    return simpleSpec.specifier.text == specifier
  })
}

func isInout(_ type: TypeSyntax) -> Bool {
  guard let attrType = type.as(AttributedTypeSyntax.self) else {
    return false
  }
  return hasTypeSpecifier(attrType, "inout")
}

func getReturnLifetimes(
  _ funcDecl: FunctionParts,
  _ dependencies: [SwiftifyExpr: [LifetimeDependence]]
) -> [LabeledExprSyntax] {
  let returnDependencies = dependencies[.`return`, default: []]
  if returnDependencies.isEmpty {
    return []
  }
  var args: [LabeledExprSyntax] = []
  for dependence in returnDependencies {
    let dependent = DeclReferenceExprSyntax(
      baseName: TokenSyntax(tryGetParamName(funcDecl, dependence.dependsOn))!)
    switch dependence.type {
    case .borrow:
      if isInout(getSwiftifyExprType(funcDecl, dependence.dependsOn)) {
        args.append(
          LabeledExprSyntax(
            expression: InOutExprSyntax(expression: dependent), trailingComma: .commaToken()))
      } else {
        args.append(
          LabeledExprSyntax(
            expression: BorrowExprSyntax(borrowKeyword: .keyword(.borrow), expression: dependent),
            trailingComma: .commaToken()))
      }
    case .copy:
      args.append(
        LabeledExprSyntax(
          expression: CopyExprSyntax(expression: dependent), trailingComma: .commaToken()))
    }
  }
  return args
}

// The values that the return value borrows from. ClangImporter imports C++
// references with lifetime info as `borrowing` parameters or a `borrowing`
// self, and makes them addressable so that the C++ function sees the caller's
// value rather than a copy. The wrapper has to keep them addressable too:
// otherwise it passes the address of its own temporary copy to C++, and the
// returned value outlives that copy.
func borrowedReturnDependencies(
  _ dependencies: [SwiftifyExpr: [LifetimeDependence]]
) -> [SwiftifyExpr] {
  return dependencies[.return, default: []].filter { $0.type == .borrow }.map(\.dependsOn)
}

func hasAttribute(_ attributes: AttributeListSyntax, named name: String) -> Bool {
  return attributes.contains(where: {
    $0.as(AttributeSyntax.self)?.attributeName.trimmedDescription == name
  })
}

func makeBorrowedParamsAddressable(
  _ signature: FunctionSignatureSyntax, _ funcDecl: FunctionParts,
  _ dependencies: [SwiftifyExpr: [LifetimeDependence]]
) -> FunctionSignatureSyntax {
  // `self` is never a parameter name, so `.self` dependencies drop out here.
  let borrowedNames = Set(borrowedReturnDependencies(dependencies).compactMap {
    tryGetParamName(funcDecl, $0)?.trimmed.text
  })
  if borrowedNames.isEmpty {
    return signature
  }
  let params = signature.parameterClause.parameters.map { param in
    guard borrowedNames.contains(param.name.trimmed.text),
          let attrType = param.type.as(AttributedTypeSyntax.self),
          hasTypeSpecifier(attrType, "borrowing"),
          !hasAttribute(attrType.attributes, named: "_addressable")
    else {
      return param
    }
    let addressable = AttributeListSyntax.Element.attribute(
      AttributeSyntax("@_addressable").with(\.trailingTrivia, .space))
    return param.with(\.type, TypeSyntax(attrType.with(\.attributes, attrType.attributes + [addressable])))
  }
  return signature.with(\.parameterClause.parameters, FunctionParameterListSyntax(params))
}

func needsAddressableSelf(
  _ funcDecl: FunctionParts, _ dependencies: [SwiftifyExpr: [LifetimeDependence]]
) -> Bool {
  return borrowedReturnDependencies(dependencies).contains(.`self`)
    && funcDecl.modifiers.contains(where: { $0.name.text == "borrowing" })
    && !hasAttribute(funcDecl.attributes, named: "_addressableSelf")
}

func isMutableSpan(_ type: TypeSyntax) -> Bool {
  guard let name = peeledIdentifierName(type) else {
    return false
  }
  return name == "MutableSpan" || name == "MutableRawSpan"
}

func isAnySpan(_ type: TypeSyntax) -> Bool {
  guard let name = peeledIdentifierName(type) else {
    return false
  }
  return name == "Span" || name == "RawSpan" || name == "MutableSpan"
    || name == "MutableRawSpan"
}

// `refAvailability` is the availability of Ref<[Mutable]Cell<T>> or
// Span<[Mutable]Cell<T>>, if the wrapper returns or takes one. It is empty when there
// is no availability info.
func getAvailability(
  _ newSignature: FunctionSignatureSyntax, _ spanAvailability: String?,
  _ refAvailability: String?
) throws -> [AttributeListSyntax.Element] {
  // Ref<[Mutable]Cell<T>> is newer than Span, and Span<[Mutable]Cell<T>> is as
  // new as Span, so its availability also covers any Span parameters.
  if let refAvailability {
    if refAvailability.isEmpty {
      return []
    }
    return [.attribute(AttributeSyntax("@available(\(raw: refAvailability), *)"))]
  }
  guard let spanAvailability else {
    return []
  }
  let returnIsSpan = newSignature.returnClause.map { isAnySpan($0.type) } ?? false
  if !returnIsSpan,
     !newSignature.parameterClause.parameters.contains(where: { isAnySpan($0.type) }) {
    return []
  }
  return [.attribute(AttributeSyntax("@available(\(raw: spanAvailability), *)"))]
}

// Mutable[Raw]Span parameters need explicit @_lifetime annotations since they are inout
func paramLifetimes(_ newSignature: FunctionSignatureSyntax) -> [LabeledExprSyntax] {
  var defaultLifetimes: [LabeledExprSyntax] = []
  for param in newSignature.parameterClause.parameters {
    if !isMutableSpan(param.type) {
      continue
    }
    let paramName = param.name
    defaultLifetimes.append(
      LabeledExprSyntax(
        label: paramName, colon: .colonToken(),
        expression: CopyExprSyntax(expression: DeclReferenceExprSyntax(baseName: paramName)),
        trailingComma: .commaToken()))
  }
  return defaultLifetimes
}

// Whether two dependences have the same kind (`copy x`, `borrow x`, `&x` or a
// bare `x`) and depend on the same value. Compared structurally, because the
// generated expressions carry no trivia.
func isSameDependence(_ a: ExprSyntax, _ b: ExprSyntax) -> Bool {
  func dependedValue(_ expr: ExprSyntax) -> String {
    let value = expr.as(BorrowExprSyntax.self)?.expression
      ?? expr.as(CopyExprSyntax.self)?.expression
      ?? expr.as(InOutExprSyntax.self)?.expression
      ?? expr
    return value.trimmed.description
  }
  return a.kind == b.kind && dependedValue(a) == dependedValue(b)
}

// Order lifetime attributes by dependent: return value first, then self, then
// parameters in declaration order. Names that are neither (which would be
// invalid in the generated code anyway) sort last instead of trapping.
func lifetimeDependentRank(
  _ parameterList: FunctionParameterListSyntax, _ dependent: String?
) -> Int {
  guard let dependent else {
    return -2  // the return value, spelled without a label
  }
  if dependent == "self" {
    return -1
  }
  return getParameterIndexForParamName(parameterList, dependent) ?? Int.max
}

func mergeLifetimeAttrs(
  _ oldAttrs: AttributeListSyntax, _ addedArgs: [LabeledExprSyntax],
  _ parameterList: FunctionParameterListSyntax, _ renamedParams: [String: String]
) -> [AttributeListSyntax.Element] {
  // Hand-written attributes refer to the parameter names as spelled in the
  // original declaration, so they have to follow renameParameterNamesIfNeeded.
  let renamer = ParamRenamer(renamedParams)
  var dependentsToDependencies: [String?:[ExprSyntax]] = [:]
  for attr in oldAttrs {
    guard let attr = attr.as(AttributeSyntax.self) else {
      continue
    }
    let name = attr.attributeName.trimmed.description
    if name != "_lifetime" && name != "lifetime" {
      continue
    }
    guard case let .argumentList(args) = attr.arguments else {
      continue
    }
    guard let first = args.first else {
      continue
    }

    let oldDependent = first.label?.trimmed.text
    let dependent = oldDependent.map { renamedParams[$0] ?? $0 }
    let dependencies = args.map { renamer.visit($0.expression) }
    dependentsToDependencies[dependent, default: []] += dependencies
  }

  for addedArg in addedArgs {
    // Hand-written dependences are never removed. A generated one is added
    // unless an identical one is already there, so a conflicting pair, like
    // `borrow b` next to a generated `copy b`, is rejected by the compiler.
    let label = addedArg.label?.trimmed.text
    if !dependentsToDependencies[label, default: []].contains(where: {
      isSameDependence($0, addedArg.expression)
    }) {
      dependentsToDependencies[label, default: []].append(addedArg.expression)
    }
  }

  // Ties are only possible between dependents that aren't in the signature.
  // Dictionary iteration order varies per process, so break ties by name to
  // keep expansions reproducible.
  let sorted = dependentsToDependencies.sorted {
    (lifetimeDependentRank(parameterList, $0.key), $0.key ?? "")
      < (lifetimeDependentRank(parameterList, $1.key), $1.key ?? "")
  }

  var newLifetimes: [AttributeListSyntax.Element] = []
  for (dependent, dependencies) in sorted {
    var args = dependencies.map {
      LabeledExprSyntax(label: nil, expression: $0, trailingComma: .commaToken())
    }
    if let dependent = dependent {
      args[0] = args[0].with(\.label, TokenSyntax(stringLiteral: dependent)).with(
        \.colon, .colonToken())
    }
    args[args.count - 1] = args[args.count-1].with(\.trailingComma, nil)
    let lifetimeAttr = AttributeSyntax(
      atSign: .atSignToken(),
      attributeName: IdentifierTypeSyntax(name: "_lifetime"),
      leftParen: .leftParenToken(),
      arguments: .argumentList(LabeledExprListSyntax(args)),
      rightParen: .rightParenToken())
    newLifetimes.append(.attribute(lifetimeAttr))
  }

  return newLifetimes
}

// Renames parameter references to match renameParameterNamesIfNeeded, leaving
// everything else (`self`, `immortal`, ...) untouched.
class ParamRenamer: SyntaxRewriter {
  public let nameMap: [String: String]

  init(_ renamedParams: [String: String]) {
    nameMap = renamedParams
  }

  override func visit(_ node: DeclReferenceExprSyntax) -> ExprSyntax {
    if let newName = nameMap[node.baseName.trimmed.text] {
      return ExprSyntax(
        node.with(
          \.baseName,
          .identifier(
            newName, leadingTrivia: node.baseName.leadingTrivia,
            trailingTrivia: node.baseName.trailingTrivia)))
    }
    return ExprSyntax(node)
  }
}

// Like ParamRenamer, but also backtick-escapes references that need it, for use
// in the count expressions parsed out of the macro's string literals.
class CountExprRewriter: ParamRenamer {
  override func visit(_ node: DeclReferenceExprSyntax) -> ExprSyntax {
    if nameMap[node.baseName.trimmed.text] != nil {
      return super.visit(node)
    }
    return escapeIfNeeded(node)
  }
}

func renameParameterNamesIfNeeded(_ funcComponents: FunctionParts) -> (FunctionParts, CountExprRewriter) {
  let params = funcComponents.signature.parameterClause.parameters
  let funcName = funcComponents.name.withoutBackticks.trimmed.text
  let shouldRename = params.contains(where: { param in
    let paramName = param.name.trimmed.text
    return paramName == "_" || paramName == funcName || "`\(paramName)`" == funcName
  })
  var renamedParams: [String: String] = [:]
  let newParams = params.enumerated().map { (i, param) in
    let secondName = if shouldRename {
      // Including funcName in name prevents clash with function name.
      // Renaming all parameters if one requires renaming guarantees that other parameters don't clash with the renamed one.
      TokenSyntax("_\(raw: funcName)_param\(raw: i)")
    } else {
      param.secondName?.escapeIfNeeded
    }
    let firstName = param.firstName.escapeIfNeeded
    let newParam = param.with(\.secondName, secondName)
      .with(\.firstName, firstName)
    let newName = newParam.name.trimmed.text
    let oldName = param.name.trimmed.text
    if newName != oldName {
      renamedParams[oldName] = newName
    }
    return newParam
  }
  let newSig = if renamedParams.count > 0 {
    funcComponents.signature.with(\.parameterClause.parameters, FunctionParameterListSyntax(newParams))
  } else {
    // Keeps source locations for diagnostics, in the common case where nothing was renamed
    funcComponents.signature
  }
  return (
    FunctionParts(
      signature: newSig, name: funcComponents.name, attributes: funcComponents.attributes,
      modifiers: funcComponents.modifiers),
    CountExprRewriter(renamedParams)
  )
}

struct FunctionParts {
  let signature: FunctionSignatureSyntax
  let name: TokenSyntax
  let attributes: AttributeListSyntax
  let modifiers: DeclModifierListSyntax
}

func deconstructFunction(_ declaration: some DeclSyntaxProtocol) throws -> FunctionParts {
  if let origFuncDecl = declaration.as(FunctionDeclSyntax.self) {
    return FunctionParts(signature: origFuncDecl.signature, name: origFuncDecl.name,
                         attributes: origFuncDecl.attributes, modifiers: origFuncDecl.modifiers)
  }
  if let origInitDecl = declaration.as(InitializerDeclSyntax.self) {
    return FunctionParts(signature: origInitDecl.signature, name: origInitDecl.initKeyword,
                         attributes: origInitDecl.attributes, modifiers: origInitDecl.modifiers)
  }
  throw DiagnosticError("@_SwiftifyImport only works on functions and initializers", node: declaration)
}

func constructOverloadFunction(forDecl declaration: some DeclSyntaxProtocol, leadingTrivia: Trivia,
                               args arguments: [ExprSyntax], spanAvailability: String?,
                               refAvailability: String? = nil,
                               typeMappings: [String: String]?,
                               nullableAsEmptySpan: Bool,
                               parentNode: Syntax?) throws -> DeclSyntax {
  let origFuncComponents = try deconstructFunction(declaration)
  let (funcComponents, rewriter) = renameParameterNamesIfNeeded(origFuncComponents)

  var nonescapingPointers = Set<Int>()
  var cellSpanPointers: [(pointer: SwiftifyExpr, node: SyntaxProtocol)] = []
  var lifetimeDependencies: [SwiftifyExpr: [LifetimeDependence]] = [:]
  var parsedArgs = try arguments.compactMap {
    try parseMacroParam(
      $0, funcComponents.signature, rewriter, nonescapingPointers: &nonescapingPointers,
      cellSpanPointers: &cellSpanPointers,
      lifetimeDependencies: &lifetimeDependencies,
      nullableAsEmptySpan: nullableAsEmptySpan, typeMappings: typeMappings)
  }
  parsedArgs.append(
    contentsOf: try parseCxxSpansInSignature(funcComponents.signature, typeMappings))
  setNonescapingPointers(&parsedArgs, nonescapingPointers)
  setLifetimeDependencies(&parsedArgs, lifetimeDependencies)
  // Passing refAvailability opts into Cell-based return values.
  let returnsCellSpan = refAvailability != nil && setCellSpanReturn(&parsedArgs)
  let takesCellSpans = try setCellSpanParams(&parsedArgs, cellSpanPointers, lifetimeDependencies)
  // We only transform non-escaping spans.
  parsedArgs = parsedArgs.filter {
    if let cxxSpanArg = $0 as? CxxSpan {
      return cxxSpanArg.nonescaping || cxxSpanArg.pointerIndex == .return
    } else {
      return true
    }
  }
  try checkArgs(parsedArgs, funcComponents)
  parsedArgs.sort { a, b in
    // make sure return value cast to Span happens last so that withUnsafeBufferPointer
    // doesn't return a ~Escapable type
    if a.pointerIndex != .return && b.pointerIndex == .return {
      return true
    }
    if a.pointerIndex == .return && b.pointerIndex != .return {
      return false
    }
    return paramOrReturnIndex(a.pointerIndex) < paramOrReturnIndex(b.pointerIndex)
  }
  assignSharedCountExtraction(&parsedArgs, funcComponents)
  let baseBuilder = FunctionCallBuilder(funcComponents)

  var builder: BoundsCheckedThunkBuilder = parsedArgs.reduce(
    baseBuilder,
    { (prev, parsedArg) in
      parsedArg.getBoundsCheckedThunkBuilder(prev, funcComponents)
    })
  if let lastArg = parsedArgs.last, !lifetimeDependencies.isEmpty,
     lastArg.pointerIndex != .return {
    // return value of underlying function is ~Escapable
    builder = NonescapableReturnThunkBuilder(base: builder)
  }
  let newSignature = makeBorrowedParamsAddressable(
    try builder.buildFunctionSignature([:], nil), funcComponents, lifetimeDependencies)
  let basicExtractions = try builder.buildBasicBoundsExtractions()
  let basicChecks = try builder.buildBasicBoundsChecks()
  let compoundChecks = try builder.buildCompoundBoundsChecks()
  let unwraps = try builder.buildSpanUnwraps()
  let preReturn = try builder.buildPreReturnStatements()
  let checks = (basicExtractions + basicChecks + compoundChecks + unwraps + preReturn).map { e in
    CodeBlockItemSyntax(leadingTrivia: "\n", item: e)
  }
  let call: CodeBlockItemSyntax =
    if declaration.is(InitializerDeclSyntax.self) {
      CodeBlockItemSyntax(
        item: CodeBlockItemSyntax.Item(
          try builder.buildFunctionCall([:])))
    } else {
      CodeBlockItemSyntax(
        item: CodeBlockItemSyntax.Item(
          ReturnStmtSyntax(
            returnKeyword: .keyword(.return, trailingTrivia: " "),
            expression: try builder.buildFunctionCall([:]))))
    }
  let body = CodeBlockSyntax(statements: CodeBlockItemListSyntax(checks + [call]))
  let returnLifetimeAttribute = getReturnLifetimes(funcComponents, lifetimeDependencies)
  let lifetimes = returnLifetimeAttribute + paramLifetimes(newSignature)
  let newLifetimeAttr = mergeLifetimeAttrs(
    funcComponents.attributes, lifetimes, funcComponents.signature.parameterClause.parameters,
    rewriter.nameMap)
  let usesCells =
    returnsCellSpan || takesCellSpans || parsedArgs.contains { $0 is CxxReference }
  let availabilityAttr = try getAvailability(
    newSignature, spanAvailability, usesCells ? refAvailability : nil)
  let addressableSelfAttr: [AttributeListSyntax.Element] =
    needsAddressableSelf(funcComponents, lifetimeDependencies)
    ? [.attribute(AttributeSyntax("@_addressableSelf"))] : []
  let disfavoredOverload: [AttributeListSyntax.Element] =
    [
      .attribute(
        AttributeSyntax(
          atSign: .atSignToken(),
          attributeName: IdentifierTypeSyntax(name: "_disfavoredOverload")))
    ]
  // don't apply this macro recursively, and avoid dupe _alwaysEmitIntoClient
  let droppedAttrs: Set<String> = [
    "_SwiftifyImport", "_alwaysEmitIntoClient", "inline", "_lifetime", "lifetime",
  ]
  var attributes =
    funcComponents.attributes.filter { e in
      guard case .attribute(let attr) = e,
            let name = attr.attributeName.as(IdentifierTypeSyntax.self)?.name.text
      else { return true }
      return !droppedAttrs.contains(name)
    } + [
      .attribute(
        AttributeSyntax(
          atSign: .atSignToken(),
          attributeName: IdentifierTypeSyntax(name: "_alwaysEmitIntoClient"))),
      // Wrappers are thin shims around the unsafe call: inlining them lets the
      // bounds checks fold into the caller and removes the extra call.
      .attribute(AttributeSyntax("@inline(always)"))
    ]
  attributes +=
    (availabilityAttr
    + addressableSelfAttr
    + newLifetimeAttr
    + disfavoredOverload)
  let trivia =
    leadingTrivia + .docLineComment("/// This is an auto-generated wrapper for safer interop\n")
  var modifiers = funcComponents.modifiers
  if parentNode?.as(ClassDeclSyntax.self) != nil {
    if let openIdx = modifiers.firstIndex(where: { mod in mod.name.tokenKind == .keyword(.open)}) {
      // "open final" is not allowed in Swift
      modifiers[openIdx] = DeclModifierSyntax(name: .keyword(.public))
    }
    modifiers.append(DeclModifierSyntax(name: .keyword(.final)))
  }
  if let origFuncDecl = declaration.as(FunctionDeclSyntax.self) {
    return DeclSyntax(
      origFuncDecl
        .with(\.signature, newSignature)
        .with(\.body, body)
        .with(\.attributes, attributes)
        .with(\.modifiers, modifiers)
        .with(\.leadingTrivia, trivia))
  }
  if let origInitDecl = declaration.as(InitializerDeclSyntax.self) {
    if parentNode?.as(ClassDeclSyntax.self) != nil { // convenience inits are forbidden in structs
      let alreadyConvenienceInit = modifiers.contains(where: { mod in
        mod.name.text == "convenience"
      })
      if !alreadyConvenienceInit {
        modifiers.append(DeclModifierSyntax(name: TokenSyntax(stringLiteral: "convenience")))
      }
    }
    return DeclSyntax(
      origInitDecl
        .with(\.signature, newSignature)
        .with(\.body, body)
        .with(\.attributes, attributes)
        .with(\.modifiers, modifiers)
        .with(\.leadingTrivia, trivia))
  }
  throw DiagnosticError(
    "Expected function decl or initializer decl, found: \(declaration.kind)", node: declaration)
}

/// A macro that adds safe(r) wrappers for functions with unsafe pointer types.
/// Depends on bounds, escapability and lifetime information for each pointer.
/// Intended to map to C attributes like __counted_by, __ended_by and __no_escape,
/// for automatic application by ClangImporter when the C declaration is annotated
/// appropriately. Moreover, it can wrap C++ APIs using unsafe C++ types like
/// std::span with APIs that use their safer Swift equivalents.
public struct SwiftifyImportMacro: PeerMacro {
  public static func expansion(
    of node: AttributeSyntax,
    providingPeersOf declaration: some DeclSyntaxProtocol,
    in context: some MacroExpansionContext
  ) throws -> [DeclSyntax] {
    do {
      let argumentList = node.arguments!.as(LabeledExprListSyntax.self)!
      var arguments = [LabeledExprSyntax](argumentList)
      let refAvailability = try takeTrailingArg(&arguments, labeled: "refAvailability")
        .flatMap(parseStringLiteralValue)
      let nullableAsEmptySpan =
        try takeTrailingArg(&arguments, labeled: "nullableAsEmptySpan")
          .map(getBoolLiteralValue) ?? false
      let typeMappings = try takeTrailingArg(&arguments, labeled: "typeMappings")
        .map(parseTypeMappingDict)
      let spanAvailability = try takeTrailingArg(&arguments, labeled: "spanAvailability")
        .flatMap(parseStringLiteralValue)
      let args = arguments.map { $0.expression }
      return [
        try constructOverloadFunction(
          forDecl: declaration, leadingTrivia: node.leadingTrivia, args: args,
          spanAvailability: spanAvailability,
          refAvailability: refAvailability,
          typeMappings: typeMappings,
          nullableAsEmptySpan: nullableAsEmptySpan,
          parentNode: context.lexicalContext.first)]
    } catch let error as DiagnosticError {
      context.diagnose(
        Diagnostic(
          node: error.node, message: MacroExpansionErrorMessage(error.description),
          notes: error.notes))
      return []
    }
  }
}

func parseProtocolMacroParam(
  _ paramAST: LabeledExprSyntax,
  methods: [String: FunctionDeclSyntax]
) throws -> (FunctionDeclSyntax, [ExprSyntax]) {
  let paramExpr = paramAST.expression
  guard let enumConstructorExpr = paramExpr.as(FunctionCallExprSyntax.self) else {
    throw DiagnosticError(
      "expected _SwiftifyProtocolMethodInfo enum literal as argument, got '\(paramExpr)'", node: paramExpr)
  }
  let enumName = try parseEnumName(paramExpr)
  if enumName != "method" {
    throw DiagnosticError(
      "expected 'method', got '\(enumName)'",
      node: enumConstructorExpr)
  }
  let argumentList = enumConstructorExpr.arguments
  let methodSignatureArg = try getArgumentByName(argumentList, "signature")
  guard let methodSignatureStringLit = methodSignatureArg.as(StringLiteralExprSyntax.self) else {
    throw DiagnosticError(
      "expected string literal for 'signature' parameter, got \(methodSignatureArg)", node: methodSignatureArg)
  }
  let methodSignature = methodSignatureStringLit.representedLiteralValue!
  guard let methodSyntax = methods[methodSignature] else {
    var notes: [Note] = []
    var name = methodSignature
    if let methodSyntax = DeclSyntax("\(raw: methodSignature)").as(FunctionDeclSyntax.self) {
      name = methodSyntax.name.trimmed.text
    }
    for (_, method) in methods where method.name.trimmed.text == name {
      notes.append(Note(node: Syntax(method.name), message: MacroExpansionNoteMessage("did you mean '\(method.trimmed.description)'?")))
    }
    throw DiagnosticError(
      "method with signature '\(methodSignature)' not found in protocol", node: methodSignatureArg, notes: notes)
  }
  let paramInfoArg = try getArgumentByName(argumentList, "paramInfo")
  guard let paramInfoArgList = paramInfoArg.as(ArrayExprSyntax.self) else {
    throw DiagnosticError("expected array literal for 'paramInfo' parameter, got \(paramInfoArg)", node: paramInfoArg)
  }
  return (methodSyntax, paramInfoArgList.elements.map { ExprSyntax($0.expression) })
}

/// Similar to SwiftifyImportMacro, but for providing overloads to methods in
/// protocols using an extension, rather than in the same scope as the original.
public struct SwiftifyImportProtocolMacro: ExtensionMacro {
  public static func expansion(
    of node: AttributeSyntax,
    attachedTo declaration: some DeclGroupSyntax,
    providingExtensionsOf type: some TypeSyntaxProtocol,
    conformingTo protocols: [TypeSyntax],
    in context: some MacroExpansionContext
  ) throws -> [ExtensionDeclSyntax] {
    do {
      guard let protocolDecl = declaration.as(ProtocolDeclSyntax.self) else {
        throw DiagnosticError("@_SwiftifyImportProtocol only works on protocols", node: declaration)
      }
      let argumentList = node.arguments!.as(LabeledExprListSyntax.self)!
      var arguments = [LabeledExprSyntax](argumentList)
      let typeMappings = try takeTrailingArg(&arguments, labeled: "typeMappings")
        .map(parseTypeMappingDict)
      let spanAvailability = try takeTrailingArg(&arguments, labeled: "spanAvailability")
        .flatMap(parseStringLiteralValue)

      var methods: [String: FunctionDeclSyntax] = [:]
      for member in protocolDecl.memberBlock.members {
        guard let methodDecl = member.decl.as(FunctionDeclSyntax.self) else {
          continue
        }
        let trimmedDecl = methodDecl.with(\.body, nil)
                                    .with(\.attributes, [])
                                    .trimmed
        methods[trimmedDecl.description] = methodDecl
      }
      let overloads = try arguments.map {
        let (method, args) = try parseProtocolMacroParam($0, methods: methods)
        let hasVisibilityModifier = method.modifiers.contains {
          return switch $0.name.trimmed.text {
          case "open", "public", "package", "internal", "fileprivate", "private": true
          default: false
          }
        }
        let result = try constructOverloadFunction(
          forDecl: method, leadingTrivia: Trivia(), args: args,
          spanAvailability: spanAvailability,
          typeMappings: typeMappings,
          nullableAsEmptySpan: false,
          parentNode: context.lexicalContext.first)
        guard let resultFunc = result.as(FunctionDeclSyntax.self) else {
          throw RuntimeError("expected FunctionDeclSyntax but got \(result.kind) for \(method.description)")
        }
        let newMethod = resultFunc
          .with(\.modifiers, resultFunc.modifiers
              + (hasVisibilityModifier ? [] : [DeclModifierSyntax(name: .identifier("public"))]))
        return MemberBlockItemSyntax(decl: newMethod)
      }

      return [ExtensionDeclSyntax(extensionKeyword: .identifier("extension"), extendedType: type,
                                  memberBlock: MemberBlockSyntax(leftBrace: .leftBraceToken(),
                                                                 members: MemberBlockItemListSyntax(overloads),
                                                                 rightBrace: .rightBraceToken())
      )]
    } catch let error as DiagnosticError {
      context.diagnose(
        Diagnostic(
          node: error.node, message: MacroExpansionErrorMessage(error.description),
          notes: error.notes))
      return []
    }
  }
}

// MARK: syntax utils
extension TypeSyntaxProtocol {
  public var isSwiftCoreModule: Bool {
    guard let identifierType = self.as(IdentifierTypeSyntax.self) else {
      return false
    }
    return identifierType.name.text == "Swift"
  }

  /// Check if this syntax could resolve to the type passed. Only supports types where the canonical type
  /// can be named using only IdentifierTypeSyntax and MemberTypeSyntax. A non-exhaustive list of unsupported
  /// types includes:
  /// * array types
  /// * function types
  /// * optional types
  /// * tuple types (including Void!)
  /// The type syntax is allowed to use any level of qualified name for the type, e.g. Swift.Int.self
  /// will match against both "Swift.Int" and "Int".
  ///
  /// - Parameter type: Type to check against. NB: if passing a type alias, the canonical type will be used.
  /// - Returns: true if `self` spells out some suffix of the fully qualified name of `type`, otherwise false
  public func canRepresentBasicType(type: Any.Type) -> Bool {
    let qualifiedTypeName = String(reflecting: type)
    var typeNames = qualifiedTypeName.split(separator: ".")
    var currType: TypeSyntaxProtocol = self

    while !typeNames.isEmpty {
      let typeName = typeNames.popLast()!
      if let identifierType = currType.as(IdentifierTypeSyntax.self) {
        // It doesn't matter whether this is the final element of typeNames, because we don't know
        // surrounding context - the Foo.Bar.Baz type can be referred to as `Baz` inside Foo.Bar
        return identifierType.name.text == typeName
      } else if let memberType = currType.as(MemberTypeSyntax.self) {
        if memberType.name.text != typeName {
          return false
        }
        currType = memberType.baseType
      } else {
        return false
      }
    }

    return false
  }
}

extension FunctionParameterSyntax {
  var name: TokenSyntax {
    self.secondName ?? self.firstName
  }
}

extension TokenSyntax {
  public var withoutBackticks: TokenSyntax {
    if self.identifier == nil {
      return self
    }
    return .identifier(self.identifier!.name)
  }

  public var escapeIfNeeded: TokenSyntax {
    var parser = Parser("let \(self)")
    let decl = DeclSyntax.parse(from: &parser)
    if !decl.hasError {
      return self
    } else {
      return self.copyTrivia(to: "`\(raw: self.trimmed.text)`")
    }
  }

  public func copyTrivia(to other: TokenSyntax) -> TokenSyntax {
    return .identifier(other.text, leadingTrivia: self.leadingTrivia, trailingTrivia: self.trailingTrivia)
  }
}

func escapeIfNeeded(_ identifier: DeclReferenceExprSyntax) -> ExprSyntax {
  return "\(identifier.baseName.escapeIfNeeded)"
}
