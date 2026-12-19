//===----------------------------------------------------------------------===//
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

import SwiftDiagnostics
import SwiftParser
import SwiftSyntax
import SwiftSyntaxBuilder
import SwiftSyntaxMacros

/// Implementation of `@Pimpl`, which moves the stored-property-shaped members
/// of an extension into out-of-line storage reached through a raw pointer.
///
/// Two roles do the work:
/// - `memberAttribute` tags each of those members with `@_PimplAccessors`,
///   which turns it into a computed property that projects its field in place.
/// - `member` adds the storage class those accessors address, and the static
///   functions that create, copy and destroy it.
public enum PimplMacro {
  /// The templates below are formatted already, and reformatting them would
  /// also reflow the initial values that become parameter defaults.
  public static var formatMode: FormatMode { .disabled }
}

/// Implementation of `@_PimplAccessors`, which `@Pimpl` attaches to each of
/// the properties it moves into out-of-line storage.
public enum _PimplAccessorsMacro {}

extension PimplMacro: MemberAttributeMacro {
  public static func expansion(
    of node: AttributeSyntax,
    attachedTo declaration: some DeclGroupSyntax,
    providingAttributesFor member: some DeclSyntaxProtocol,
    in context: some MacroExpansionContext
  ) throws -> [AttributeSyntax] {
    // The `member` role reports a non-extension, bad arguments and invalid
    // properties, once each.
    guard let extensionDecl = declaration.as(ExtensionDeclSyntax.self),
      case .valid(let arguments) = PimplArguments.parse(node),
      let variable = member.as(VariableDeclSyntax.self),
      looksLikePimplProperty(variable),
      case .valid = PimplProperty.validate(variable),
      isTopLevelMember(variable, of: extensionDecl)
    else { return [] }

    return [
      """
      @_PimplAccessors(pointer: "\(raw: arguments.pointer.text)", storage: "\(raw: storageTypeName)")
      """
    ]
  }

  /// Whether `variable` is a direct member of `extensionDecl`, rather than one
  /// inside an active `#if`, which this role sees too but which gets no field.
  ///
  /// The two come from separately parsed trees, so they are compared by text.
  private static func isTopLevelMember(
    _ variable: VariableDeclSyntax, of extensionDecl: ExtensionDeclSyntax
  ) -> Bool {
    let text = variable.trimmedDescription
    return extensionDecl.memberBlock.members.contains {
      $0.decl.is(VariableDeclSyntax.self) && $0.decl.trimmedDescription == text
    }
  }
}

extension PimplMacro: MemberMacro {
  public static func expansion(
    of node: AttributeSyntax,
    providingMembersOf declaration: some DeclGroupSyntax,
    conformingTo protocols: [TypeSyntax],
    in context: some MacroExpansionContext
  ) throws -> [DeclSyntax] {
    guard let extensionDecl = declaration.as(ExtensionDeclSyntax.self) else {
      context.diagnose(Diagnostic(node: node, message: PimplDiagnostic.notAnExtension))
      return []
    }

    let arguments: PimplArguments
    switch PimplArguments.parse(node) {
    case .valid(let valid):
      arguments = valid
    case .invalid(let diagnostic):
      context.diagnose(diagnostic)
      return []
    }

    let properties = pimplProperties(of: extensionDecl, in: context)
    let storage: TokenSyntax = .identifier(storageTypeName)

    // In a `public` or `package` extension the generated functions would
    // otherwise be API of the extended type, and the static ones would take
    // and return raw pointers. In any other extension an explicit `internal`
    // would conflict with the extension's access level.
    let isPublicExtension = extensionDecl.modifiers.contains {
      $0.name.tokenKind == .keyword(.public) || $0.name.tokenKind == .keyword(.package)
    }
    let access = isPublicExtension ? "internal " : ""

    // As in a memberwise initializer (SE-0502), a private property with an
    // initial value isn't a parameter. Any other private one narrows
    // `allocatePimpl` to its access, since its type may be private.
    let parameterProperties = properties.filter(\.isParameter)
    let parameterAccess =
      if parameterProperties.contains(where: { $0.privacy == .private }) {
        "private "
      } else if parameterProperties.contains(where: { $0.privacy == .fileprivate }) {
        "fileprivate "
      } else {
        access
      }

    // Performance hints about the generated code aren't actionable by the
    // adopter. The whole group, as not every compiler knows its subgroups.
    let ignoreHints = #"@diagnose(PerformanceHints, as: ignored, reason: "generated by @Pimpl")"#

    // `private` keeps the layout of the out-of-line properties out of the
    // type's interface even when the extension is public.
    //
    // A `final class`, so that the accessors' accesses are class
    // stored-property accesses, which the compiler checks for exclusivity like
    // any other, and so that it can hold noncopyable properties. The accessors
    // reach it through a strong reference, which keeps it alive until the
    // access ends. `@unsafe` because its fields may have unsafe types; it is
    // only reached through a raw pointer anyway.
    let fields = properties.map { "  \($0.storedDeclaration)" }
    let initParameters = properties.map(\.parameterWithoutDefault).joined(separator: ", ")
    let initBody = properties.map { "    unsafe self.\($0.name) = \($0.name)" }
    let storageClass: DeclSyntax = """
      \(raw: ignoreHints)
      @unsafe private final class \(storage) {
      \(raw: (fields + ["  init(\(initParameters)) {"] + initBody + ["  }"]).joined(separator: "\n"))
      }
      """

    let parameters = parameterProperties.map(\.parameter).joined(separator: ", ")
    let storageArguments = properties.map(\.storageArgument).joined(separator: ", ")

    // These take or return the pointer rather than reading it out of `self`,
    // so they work wherever the owner keeps it, including code that only has
    // the pointer.
    let allocator: DeclSyntax = """
      /// Allocates out-of-line storage holding the given values and returns a \
      pointer
      /// to it.
      ///
      /// The caller takes ownership of the result, which must eventually be \
      passed
      /// to `destroyPimpl(_:)`.
      \(raw: ignoreHints)
      @unsafe \(raw: parameterAccess)static func allocatePimpl(\(raw: parameters)) -> UnsafeMutableRawPointer {
        unsafe UnsafeMutableRawPointer(Unmanaged.passRetained(\(storage)(\(raw: storageArguments))).toOpaque())
      }
      """

    // An access in progress holds its own reference to the storage, so
    // destroying the storage during one frees it when the access ends.
    //
    // `nonisolated`, unlike the other functions, so that an owner isolated to
    // an actor can call it from a nonisolated `deinit`; it only reaches the
    // storage, through the pointer it's given. `allocatePimpl` stays isolated,
    // since its defaults may call isolated code.
    let destructor: DeclSyntax = """
      /// Destroys the out-of-line storage at `pointer`, or does nothing if it \
      is `nil`.
      \(raw: ignoreHints)
      @unsafe \(raw: access)nonisolated static func destroyPimpl(_ pointer: UnsafeMutableRawPointer?) {
        guard let pointer = unsafe pointer else { return }
        unsafe Unmanaged<\(storage)>.fromOpaque(pointer).release()
      }
      """

    guard arguments.copyable else {
      return [storageClass, allocator, destructor]
    }

    // Field by field, into a new storage object. A noncopyable property makes
    // `_pimplCopy` fail to type-check, naming its type, which is why it is
    // opt-in. The object is created directly rather than by `allocatePimpl`,
    // which doesn't take every field.
    let fieldCopies = properties.map { "\($0.label): _pimplCopy(source.\($0.name))" }
      .joined(separator: ", ")
    let copyStatements =
      (properties.isEmpty
        ? ["guard unsafe pointer != nil else { return nil }"]
        : [
          "guard let pointer = unsafe pointer else { return nil }",
          "let source = unsafe _pimplObject(pointer, \(storageTypeName).self)",
        ])
      + [
        "return unsafe UnsafeMutableRawPointer(Unmanaged.passRetained(\(storageTypeName)(\(fieldCopies))).toOpaque())"
      ]
    let copier: DeclSyntax = """
      /// Returns new storage holding a copy of the out-of-line storage at \
      `pointer`,
      /// or `nil` if it is `nil`.
      ///
      /// The caller takes ownership of the result, which must eventually be \
      passed
      /// to `destroyPimpl(_:)`.
      \(raw: ignoreHints)
      @unsafe \(raw: access)static func copyPimpl(_ pointer: UnsafeMutableRawPointer?) \
      -> UnsafeMutableRawPointer? {
      \(raw: copyStatements.map { "  \($0)" }.joined(separator: "\n"))
      }
      """

    return [storageClass, allocator, copier, destructor]
  }
}

extension _PimplAccessorsMacro: AccessorMacro {
  public static func expansion(
    of node: AttributeSyntax,
    providingAccessorsOf declaration: some DeclSyntaxProtocol,
    in context: some MacroExpansionContext
  ) throws -> [AccessorDeclSyntax] {
    // `@Pimpl` only attaches this to properties it has validated, and always
    // supplies both arguments.
    guard let variable = declaration.as(VariableDeclSyntax.self),
      case .valid(let property) = PimplProperty.validate(variable),
      let arguments = node.arguments?.as(LabeledExprListSyntax.self),
      let pointer = arguments.first(labeled: "pointer")?.expression.plainStringLiteral,
      let storage = arguments.first(labeled: "storage")?.expression.plainStringLiteral
    else { return [] }

    // `_pimplObject` traps if the pointer is `nil`: before the storage is
    // created, or after it is destroyed. The field is a stored property of the
    // storage object, so it is yielded in place: reads borrow it, `&property`
    // is its address, and it may be noncopyable.
    let field: ExprSyntax = """
      _pimplObject(\(raw: pointer), \(raw: storage).self).\(property.name)
      """

    // A `weak` or `unowned` field can only be yielded as a strong copy, so
    // `_modify` would gain nothing, and would read the old value before an
    // assignment, which traps for an `unowned` reference to a freed object.
    if property.ownership != nil {
      return [
        "get { unsafe \(field) }",
        "set { unsafe \(field) = newValue }",
      ]
    }

    return [
      "_read { yield unsafe \(field) }",
      "_modify { yield unsafe &\(field) }",
    ]
  }
}

// MARK: - Arguments

/// The name of the generated class holding the out-of-line properties.
private let storageTypeName = "PimplStorage"

/// The pointer property name assumed when `@Pimpl` is written without one.
private let defaultPointerName = "pImpl"

/// The arguments written on `@Pimpl`.
private struct PimplArguments {
  /// The name of the stored raw pointer property that holds the storage.
  var pointer: TokenSyntax

  /// Whether to generate `copyPimpl`.
  var copyable: Bool

  enum Parsed {
    case valid(PimplArguments)
    case invalid(Diagnostic)
  }

  static func parse(_ node: AttributeSyntax) -> Parsed {
    var result = PimplArguments(pointer: .identifier(defaultPointerName), copyable: false)
    guard let arguments = node.arguments?.as(LabeledExprListSyntax.self) else {
      return .valid(result)
    }

    for argument in arguments {
      switch argument.label?.text {
      case nil:
        guard let name = argument.expression.plainStringLiteral else {
          return .invalid(
            Diagnostic(node: argument.expression, message: PimplDiagnostic.pointerNotStringLiteral))
        }
        // It's pasted into the expansion, so anything else would fail there,
        // many times over. A path such as "a.b" isn't supported.
        guard name.isValidSwiftIdentifier(for: .variableName) else {
          return .invalid(
            Diagnostic(
              node: argument.expression, message: PimplDiagnostic.pointerNotIdentifier(name)))
        }
        result.pointer = .identifier(name)
      case "copyable":
        guard let value = argument.expression.booleanLiteral else {
          return .invalid(
            Diagnostic(node: argument.expression, message: PimplDiagnostic.copyableNotBooleanLiteral))
        }
        result.copyable = value
      default:
        // The compiler has already rejected any other label.
        break
      }
    }
    return .valid(result)
  }
}

extension ExprSyntax {
  /// The contents of a string literal without interpolations, or `nil`.
  fileprivate var plainStringLiteral: String? {
    guard let literal = self.as(StringLiteralExprSyntax.self),
      literal.segments.count == 1,
      case .stringSegment(let segment) = literal.segments.first
    else { return nil }
    return segment.content.text
  }

  /// The value of a Boolean literal, or `nil`.
  fileprivate var booleanLiteral: Bool? {
    self.as(BooleanLiteralExprSyntax.self).map { $0.literal.tokenKind == .keyword(.true) }
  }
}

// MARK: - Properties

/// One of the properties that `@Pimpl` moves into out-of-line storage.
private struct PimplProperty {
  /// The property's name as written, so that an escaped identifier such as
  /// `` `default` `` keeps its backticks and stays usable as an expression.
  var name: TokenSyntax

  /// The property's name as an argument label and parameter name: without
  /// backticks where the bare name is one, as for `` `default` ``, and with
  /// them where it isn't, as for `` `inout` `` and raw identifiers.
  var label: TokenSyntax

  var type: TypeSyntax

  /// `weak`, `unowned`, `unowned(safe)` or `unowned(unsafe)`, which the
  /// storage field has to carry for the property to have that ownership.
  var ownership: DeclModifierSyntax?

  /// The default of the property's `allocatePimpl` parameter: its initial value,
  /// or `nil` for an optional without one, as in a memberwise initializer.
  var defaultValue: ExprSyntax?

  /// `private` or `fileprivate` if the property is declared so, not counting
  /// `private(set)`.
  var privacy: Keyword?

  /// Whether the property is a parameter of `allocatePimpl`: all but the
  /// private ones with an initial value.
  var isParameter: Bool { privacy == nil || defaultValue == nil }

  /// The property's declaration in the storage class.
  var storedDeclaration: String {
    let ownershipPrefix = ownership.map { "\($0.trimmedDescription) " } ?? ""
    return "\(ownershipPrefix)var \(name): \(type)"
  }

  /// The property's `allocatePimpl` parameter, such as
  /// `name: consuming String = "?"`.
  ///
  /// `consuming` because a noncopyable value has to be moved into the storage,
  /// and the macro can't tell which types are noncopyable. `@escaping` because
  /// the closure is stored; a function type behind a typealias isn't
  /// recognized and doesn't compile.
  var parameter: String {
    let defaultClause = defaultValue.map { " = \($0)" } ?? ""
    return parameterWithoutDefault + defaultClause
  }

  /// The property's parameter in the storage class's initializer: the
  /// `allocatePimpl` parameter without its default.
  var parameterWithoutDefault: String {
    guard type.isFunctionType else { return "\(label): consuming \(type)" }
    if let attributed = type.as(AttributedTypeSyntax.self), !attributed.specifiers.isEmpty {
      return "\(label): consuming @escaping (\(type))"
    }
    return "\(label): consuming @escaping \(type)"
  }

  /// The argument passing the parameter on, such as `name: name`.
  var argument: String { "\(label): \(name)" }

  /// The argument for the property's field in the storage class's
  /// initializer: its parameter, or its initial value if it isn't one.
  var storageArgument: String {
    guard !isParameter, let defaultValue else { return argument }
    return "\(label): \(defaultValue)"
  }
}

/// Whether `variable` is written like a stored property, and so is something
/// `@Pimpl` should move into the storage.
///
/// Anything else is left alone, so the extension can mix these properties
/// with methods, computed properties, nested types and static properties.
/// Whether the property *can* be moved is ``PimplProperty/validate(_:)``'s
/// business.
private func looksLikePimplProperty(_ variable: VariableDeclSyntax) -> Bool {
  // Static properties can already be stored in an extension.
  let isTypeLevel = variable.modifiers.contains {
    $0.name.tokenKind == .keyword(.static) || $0.name.tokenKind == .keyword(.class)
  }
  if isTypeLevel { return false }

  // A property with accessors other than observers is already computed.
  return variable.bindings.allSatisfy { binding in
    guard let accessorBlock = binding.accessorBlock else { return true }
    guard case .accessors(let accessors) = accessorBlock.accessors else { return false }
    return accessors.allSatisfy {
      $0.accessorSpecifier.tokenKind == .keyword(.willSet)
        || $0.accessorSpecifier.tokenKind == .keyword(.didSet)
    }
  }
}

extension PimplProperty {
  enum Validation {
    case valid(PimplProperty)

    /// The declaration can't be moved into the storage. The `member` role
    /// reports why.
    case invalid(Diagnostic)
  }

  /// Checks whether `variable` can be moved into the storage.
  ///
  /// Property wrappers are left to the compiler, which rejects them on the
  /// computed property: a macro can't tell them from global actors.
  ///
  /// - Precondition: `looksLikePimplProperty(variable)`.
  static func validate(_ variable: VariableDeclSyntax) -> Validation {
    let displayName = variable.bindings.first?.pattern.trimmedDescription ?? "property"

    // Checked before `let`, so that a `let` of such a type isn't offered a
    // fix-it to `var` that the compiler then rejects.
    if let type = variable.bindings.first?.typeAnnotation?.type, type.isStaticExclusiveOnly {
      return .invalid(
        Diagnostic(
          node: type,
          message: PimplDiagnostic.staticExclusiveOnlyType(
            name: displayName, type: type.trimmedDescription)))
    }

    if variable.bindingSpecifier.tokenKind == .keyword(.let) {
      let asVar = variable.bindingSpecifier.with(\.tokenKind, .keyword(.var))
      return .invalid(
        Diagnostic(
          node: variable.bindingSpecifier,
          message: PimplDiagnostic.letProperty(name: displayName),
          fixIt: FixIt(
            message: PimplFixIt.replaceLetWithVar,
            changes: [.replace(oldNode: Syntax(variable.bindingSpecifier), newNode: Syntax(asVar))]
          )))
    }

    guard variable.bindings.count == 1, let binding = variable.bindings.first else {
      return .invalid(Diagnostic(node: variable, message: PimplDiagnostic.multipleBindings))
    }

    guard let pattern = binding.pattern.as(IdentifierPatternSyntax.self) else {
      return .invalid(
        Diagnostic(node: binding.pattern, message: PimplDiagnostic.unsupportedPattern))
    }
    let name = pattern.identifier.text

    if let lazy = variable.modifiers.first(where: { $0.name.tokenKind == .keyword(.lazy) }) {
      return .invalid(Diagnostic(node: lazy, message: PimplDiagnostic.lazyProperty(name: name)))
    }

    if let accessorBlock = binding.accessorBlock {
      return .invalid(
        Diagnostic(node: accessorBlock, message: PimplDiagnostic.propertyObservers(name: name)))
    }

    guard let type = binding.typeAnnotation?.type else {
      return .invalid(
        Diagnostic(node: binding, message: PimplDiagnostic.missingTypeAnnotation(name: name)))
    }

    if type.containsOpaqueType {
      return .invalid(
        Diagnostic(
          node: type,
          message: PimplDiagnostic.opaqueType(name: name, type: type.trimmedDescription)))
    }

    // The type is spelled again inside the storage class, where `Self` is the
    // class.
    if type.containsSelf {
      return .invalid(
        Diagnostic(
          node: type, message: PimplDiagnostic.selfType(name: name, type: type.trimmedDescription)))
    }

    let ownership = variable.modifiers.first {
      $0.name.tokenKind == .keyword(.weak) || $0.name.tokenKind == .keyword(.unowned)
    }

    return .valid(
      PimplProperty(
        name: pattern.identifier.trimmed,
        label: argumentLabel(for: pattern.identifier.trimmed),
        type: type.trimmed,
        ownership: ownership?.trimmed,
        defaultValue: binding.initializer?.value.trimmed ?? (type.isOptional ? "nil" : nil),
        privacy: variable.modifiers.lazy.compactMap { modifier -> Keyword? in
          guard modifier.detail == nil, case .keyword(let keyword) = modifier.name.tokenKind,
            keyword == .private || keyword == .fileprivate
          else { return nil }
          return keyword
        }.first))
  }
}

/// `name` as an argument label and parameter name: without backticks if the
/// bare name parses as one, and as written otherwise.
private func argumentLabel(for name: TokenSyntax) -> TokenSyntax {
  let bare = Identifier(name)?.name ?? name.text
  let file = Parser.parse(source: "func f(\(bare): Int) {}")
  guard !file.hasError, file.statements.count == 1,
    let function = file.statements.first?.item.as(FunctionDeclSyntax.self),
    function.signature.parameterClause.parameters.count == 1,
    let parameter = function.signature.parameterClause.parameters.first,
    parameter.secondName == nil, parameter.firstName.text == bare
  else { return name }
  return .identifier(bare)
}

/// The properties `@Pimpl` moves into out-of-line storage, in declaration
/// order.
///
/// Diagnoses the ones that can't be moved, including any inside `#if`, since
/// `allocatePimpl` can't have conditional parameters, and leaves them out.
private func pimplProperties(
  of extensionDecl: ExtensionDeclSyntax,
  in context: some MacroExpansionContext
) -> [PimplProperty] {
  var properties: [PimplProperty] = []

  for member in extensionDecl.memberBlock.members {
    if let ifConfig = member.decl.as(IfConfigDeclSyntax.self) {
      diagnoseProperties(in: ifConfig, in: context)
      continue
    }

    guard let variable = member.decl.as(VariableDeclSyntax.self),
      looksLikePimplProperty(variable)
    else { continue }

    switch PimplProperty.validate(variable) {
    case .valid(let property): properties.append(property)
    case .invalid(let diagnostic): context.diagnose(diagnostic)
    }
  }

  return properties
}

/// Diagnoses the stored-property-shaped members of every clause of `ifConfig`,
/// active or not, so that the build configuration doesn't change whether the
/// extension compiles.
private func diagnoseProperties(
  in ifConfig: IfConfigDeclSyntax,
  in context: some MacroExpansionContext
) {
  for clause in ifConfig.clauses {
    guard case .decls(let members) = clause.elements else { continue }
    for member in members {
      if let nested = member.decl.as(IfConfigDeclSyntax.self) {
        diagnoseProperties(in: nested, in: context)
      } else if let variable = member.decl.as(VariableDeclSyntax.self),
        looksLikePimplProperty(variable)
      {
        let name = variable.bindings.first?.pattern.trimmedDescription ?? "property"
        context.diagnose(
          Diagnostic(node: variable, message: PimplDiagnostic.insideIfConfig(name: name)))
      }
    }
  }
}

extension TypeSyntax {
  /// Whether this is one of Synchronization's `@_staticExclusiveOnly` types,
  /// which can't be computed properties. Matched by name: qualified, or with
  /// generic arguments, so that a user type named `Mutex` doesn't match.
  fileprivate var isStaticExclusiveOnly: Bool {
    let names: Set = ["Atomic", "AtomicLazyReference", "Mutex"]
    if let identifier = self.as(IdentifierTypeSyntax.self) {
      return names.contains(identifier.name.text) && identifier.genericArgumentClause != nil
    }
    if let member = self.as(MemberTypeSyntax.self) {
      return names.contains(member.name.text)
        && member.baseType.trimmedDescription == "Synchronization"
    }
    return false
  }

  /// Whether this type is spelled as an `Optional`, and so defaults to `nil`
  /// the way a stored property of optional type does in a memberwise
  /// initializer.
  fileprivate var isOptional: Bool {
    if self.is(OptionalTypeSyntax.self) || self.is(ImplicitlyUnwrappedOptionalTypeSyntax.self) {
      return true
    }
    // `Optional<T>`, and `Swift.Optional<T>`.
    if let identifier = self.as(IdentifierTypeSyntax.self) {
      return identifier.name.text == "Optional" && identifier.genericArgumentClause != nil
    }
    if let member = self.as(MemberTypeSyntax.self) {
      return member.name.text == "Optional" && member.genericArgumentClause != nil
    }
    return false
  }

  /// Whether this type is spelled as a function type, possibly attributed or
  /// parenthesized.
  fileprivate var isFunctionType: Bool {
    if self.is(FunctionTypeSyntax.self) {
      return true
    }
    if let attributed = self.as(AttributedTypeSyntax.self) {
      return attributed.baseType.isFunctionType
    }
    if let tuple = self.as(TupleTypeSyntax.self), tuple.elements.count == 1,
      let element = tuple.elements.first, element.firstName == nil, element.ellipsis == nil
    {
      return element.type.isFunctionType
    }
    return false
  }

  /// Whether this type mentions `Self`.
  fileprivate var containsSelf: Bool {
    tokens(viewMode: .sourceAccurate).contains { $0.tokenKind == .keyword(.Self) }
  }

  /// Whether this type contains a `some` type, which the storage class can't
  /// have without an initial value to infer it from.
  fileprivate var containsOpaqueType: Bool {
    tokens(viewMode: .sourceAccurate).contains {
      $0.tokenKind == .keyword(.some) && $0.parent?.is(SomeOrAnyTypeSyntax.self) == true
    }
  }
}

// MARK: - Diagnostics

private enum PimplDiagnostic: DiagnosticMessage {
  case notAnExtension
  case pointerNotStringLiteral
  case pointerNotIdentifier(String)
  case copyableNotBooleanLiteral
  case letProperty(name: String)
  case missingTypeAnnotation(name: String)
  case multipleBindings
  case unsupportedPattern
  case staticExclusiveOnlyType(name: String, type: String)
  case lazyProperty(name: String)
  case propertyObservers(name: String)
  case opaqueType(name: String, type: String)
  case selfType(name: String, type: String)
  case insideIfConfig(name: String)

  var severity: DiagnosticSeverity { .error }

  var message: String {
    switch self {
    case .notAnExtension:
      "'@Pimpl' can only be applied to an extension"
    case .pointerNotStringLiteral:
      "'@Pimpl' requires a string literal naming the 'UnsafeMutableRawPointer' property that holds the storage"
    case .pointerNotIdentifier(let name):
      "'@Pimpl' requires the name of the 'UnsafeMutableRawPointer' property that holds the storage, not '\(name)'"
    case .copyableNotBooleanLiteral:
      "'@Pimpl' requires a Boolean literal for 'copyable'"
    case .letProperty(let name):
      "'@Pimpl' cannot back '\(name)' with out-of-line storage because it is declared with 'let'; use 'var' instead"
    case .missingTypeAnnotation(let name):
      "'@Pimpl' requires an explicit type annotation on '\(name)'"
    case .multipleBindings:
      "'@Pimpl' requires each property to be declared separately"
    case .unsupportedPattern:
      "'@Pimpl' requires each property to be declared with a simple name"
    case .staticExclusiveOnlyType(let name, let type):
      "'@Pimpl' cannot back '\(name)' with out-of-line storage because '\(type)' must be declared with 'let'; wrap it in a noncopyable struct"
    case .lazyProperty(let name):
      "'@Pimpl' cannot back '\(name)' with out-of-line storage because it is 'lazy'"
    case .propertyObservers(let name):
      "'@Pimpl' cannot back '\(name)' with out-of-line storage because it has property observers"
    case .opaqueType(let name, let type):
      "'@Pimpl' cannot back '\(name)' with out-of-line storage because its type '\(type)' is opaque"
    case .selfType(let name, let type):
      "'@Pimpl' cannot back '\(name)' with out-of-line storage because its type '\(type)' uses 'Self'; write the type's name instead"
    case .insideIfConfig(let name):
      "'@Pimpl' cannot back '\(name)' with out-of-line storage because it is inside '#if'"
    }
  }

  var diagnosticID: MessageID {
    let id =
      switch self {
      case .notAnExtension: "notAnExtension"
      case .pointerNotStringLiteral: "pointerNotStringLiteral"
      case .pointerNotIdentifier: "pointerNotIdentifier"
      case .copyableNotBooleanLiteral: "copyableNotBooleanLiteral"
      case .letProperty: "letProperty"
      case .missingTypeAnnotation: "missingTypeAnnotation"
      case .multipleBindings: "multipleBindings"
      case .unsupportedPattern: "unsupportedPattern"
      case .staticExclusiveOnlyType: "staticExclusiveOnlyType"
      case .lazyProperty: "lazyProperty"
      case .propertyObservers: "propertyObservers"
      case .opaqueType: "opaqueType"
      case .selfType: "selfType"
      case .insideIfConfig: "insideIfConfig"
      }
    return MessageID(domain: "Swift", id: "Pimpl.\(id)")
  }
}

private enum PimplFixIt: FixItMessage {
  case replaceLetWithVar

  var message: String {
    switch self {
    case .replaceLetWithVar: "replace 'let' with 'var'"
    }
  }

  var fixItID: MessageID {
    MessageID(domain: "Swift", id: "Pimpl.replaceLetWithVar")
  }
}
