//===--- TypeCheckType.h - Type Resolution Code ----------*- C++ -*-===//
//
// This source file is part of the Swift.org open source project
//
// Copyright (c) 2014 - 2018 Apple Inc. and the Swift project authors
// Licensed under Apache License v2.0 with Runtime Library Exception
//
// See https://swift.org/LICENSE.txt for license information
// See https://swift.org/CONTRIBUTORS.txt for the list of Swift project authors
//
//===----------------------------------------------------------------------===//
//
//  This file defines utilities for resolving types.
//
//===----------------------------------------------------------------------===//
#ifndef SWIFT_SEMA_TYPE_CHECK_TYPE_H
#define SWIFT_SEMA_TYPE_CHECK_TYPE_H

#include "swift/AST/ScopeRestrictions.h"
#include "swift/AST/Type.h"
#include "swift/AST/TypeResolutionStage.h"
#include "swift/AST/Types.h"

namespace swift {

class ASTContext;
class AvailabilityContext;
class QualifiedIdentTypeRepr;
class FunctionTypeRepr;
struct ParamAccessScopes;
class ScopedTypeAttr;
class ScopeBinder;
class TypeRepr;
class PackElementTypeRepr;
class GenericEnvironment;
class GenericSignature;
class SILTypeResolutionContext;

/// Flags that describe the context of type checking a pattern or
/// type.
enum class TypeResolutionFlags : uint32_t {
  /// Whether to allow unspecified types within a pattern.
  AllowUnspecifiedTypes = 1 << 0,

  /// Whether the given type can override the type of a typed pattern.
  OverrideType = 1 << 1,

  /// Whether we are validating the type for SIL.
  // FIXME: Move this flag to TypeResolverContext.
  SILType = 1 << 2,

  /// Whether we are parsing a SIL file.  Not the same as SILType,
  /// because the latter is not set if we're parsing an AST type.
  SILMode = 1 << 3,

  /// Whether this is a resolution based on a non-inferred type pattern.
  FromNonInferredPattern = 1 << 4,

  /// Whether we are at the direct base of a type expression.
  Direct = 1 << 5,

  /// Whether we should not produce diagnostics if the type is invalid.
  SilenceDiagnostics = 1 << 6,

  /// Whether to allow module declaration types.
  AllowModule = 1 << 7,

  /// Make internal @usableFromInline and @inlinable decls visible.
  AllowUsableFromInline = 1 << 8,

  /// Forbid \c some types from resolving as opaque types.
  ///
  /// Needed to enforce that \c any P<some Q> does not resolve to a
  /// parameterized existential with an opaque type constraint.
  DisallowOpaqueTypes = 1 << 9,

  /// We are in a `@preconcurrency` declaration.
  Preconcurrency = 1 << 10,

  /// Whether references to type parameter packs are allowed.
  ///
  /// Pack references are only allowed inside pack expansions
  /// and in generic requirements.
  AllowPackReferences = 1 << 11,

  /// Whether this is a resolution based on a pack reference.
  FromPackReference = 1 << 12,

  /// Whether to suppress warnings about conversions from and bindings of type
  /// Never
  SilenceNeverWarnings = 1 << 13,

  /// Whether the immediate context has an @escaping attribute.
  DirectEscaping = 1 << 14,

  /// Whether the name being resolved has a module selector or not.
  HasModuleSelector = 1 << 15,

  /// We are in @yield_once coroutine declaration
  Coroutine = 1 << 16,

  /// Whether an 'is'/'as' pattern is being matched against a value whose
  /// extra optionals are implicitly unwrapped, which makes the test
  /// conditional even if the cast itself is a coercion.
  ImplicitlyUnwrappedIsPattern = 1 << 17,
};

/// Type resolution contexts that require special handling.
enum class TypeResolverContext : uint8_t {
  /// No special type handling is required.
  None,

  /// Whether we are checking generic arguments of a non-variadic bound generic
  /// type. This includes parameterized protocol types. We don't allow pack
  /// expansions here. Integer types and value parameters are allowed, and we
  /// use the ValueMatchVisitor to ensure that they line up with value
  /// parameters.
  ScalarGenericArgument,

  /// Whether we are checking generic arguments of a variadic generic type.
  /// We allow pack expansions in all argument positions, and then use the
  /// PackMatcher to ensure that scalar parameters line up with scalar
  /// arguments, and pack expansion parameters line up with pack expansion
  /// arguments. As with ScalarGenericArgument, integer types and value
  /// parameters are allowed, and we use the ValueMatchVisitor to ensure that
  /// they line up with value parameters.
  VariadicGenericArgument,

  /// Whether we are checking a tuple element type.
  TupleElement,

  /// Whether we are checking a pack element type.
  PackElement,

  /// Whether we are checking the parameter list of a function.
  AbstractFunctionDecl,

  /// Whether we are checking the parameter list of a subscript.
  SubscriptDecl,

  /// Whether we are checking the parameter list or result of a closure.
  ClosureExpr,

  /// Whether we are in the input type of a function, or under one level of
  /// tuple type.  This is not set for multi-level tuple arguments.
  /// See also: TypeResolutionFlags::Direct
  FunctionInput,

  /// Whether this is a variadic function input.
  VariadicFunctionInput,

  /// Whether this is an 'inout' function input.
  InoutFunctionInput,

  /// Whether we are in the result type of a function.
  FunctionResult,

  /// Whether this is a pattern binding entry.
  PatternBindingDecl,

  /// Whether we are the variable type in a for/in statement.
  ForEachStmt,

  /// Whether we are binding an extension declaration, which limits
  /// the lookup.
  ExtensionBinding,

  /// Whether this type is being used in an expression or local declaration.
  ///
  /// This affects what sort of dependencies are recorded when resolving the
  /// type.
  InExpression,

  /// Whether this type is being used in a cast or coercion expression.
  ExplicitCastExpr,

  /// Whether this type is the value carried in an enum case.
  EnumElementDecl,

  /// Whether this type is a part of a macro declaration.
  MacroDecl,

  /// Whether this is the payload subpattern of an enum pattern.
  EnumPatternPayload,

  /// Whether we are checking the underlying type of a non-generic typealias.
  TypeAliasDecl,

  /// Whether we are checking the underlying type of a generic typealias.
  GenericTypeAliasDecl,

  /// Whether we are in the constraint type of an existential type.
  ExistentialConstraint,

  /// Whether we are in the constraint type of a conformance requirement.
  GenericRequirement,

  /// Whether we are in a same-type requirement of a generic
  /// declaration.
  SameTypeRequirement,

  /// Whether this is the base type of .Protocol
  ProtocolMetatypeBase,

  /// Whether this is the base type of .Type
  MetatypeBase,

  /// Whether we are in a type argument for an optional
  ImmediateOptionalTypeArgument,

  /// Whether this is the type of an editor placeholder.
  EditorPlaceholderExpr,

  /// Whether this is an inheritance clause of a concrete type.
  Inherited,

  /// Whether this is an inheritance clause of a generic parameter.
  GenericParameterInherited,

  /// Whether this is an inheritance clause of an associated type.
  AssociatedTypeInherited,

  /// Whether this is a custom attribute.
  CustomAttr,

  /// Whether this is the argument of an inverted constraint (~).
  Inverted,

  /// Whether this is inside a @_rawLayout attribute.
  RawLayoutAttr,
};

/// Options that determine how type resolution should work.
class TypeResolutionOptions {
  using Context = TypeResolverContext;

  // The "base" type resolution context. This never changes.
  Context base = Context::None;
  // The current type resolution context.
  Context context = Context::None;
  // TypeResolutionFlags
  uint32_t flags = 0;
  static_assert(sizeof(TypeResolutionOptions::flags) ==
                    sizeof(TypeResolutionFlags),
                "Flags size error");
  // The function types enclosing the type which `ScopeRef`s can refer to.
  const ScopeBinder *scopeBinder = nullptr;

public:
  ~TypeResolutionOptions() = default;
  TypeResolutionOptions(const TypeResolutionOptions &) = default;
  TypeResolutionOptions(TypeResolutionOptions &&) = default;
  TypeResolutionOptions &operator =(const TypeResolutionOptions &) = default;
  TypeResolutionOptions &operator =(TypeResolutionOptions &&) = default;

  // NOTE: Use either setContext() or explicit construction and assignment.
  void operator =(const Context &) = delete;
  void operator =(Context &&) = delete;

  // NOTE: "None" might be more permissive than one wants, therefore no
  // reasonable default context is possible.
  TypeResolutionOptions() = delete;

  TypeResolutionOptions(Context context) : base(context), context(context),
      flags(unsigned(TypeResolutionFlags::Direct)) {}
  // Helper forwarding constructors:
  TypeResolutionOptions(std::nullopt_t)
      : TypeResolutionOptions(Context::None) {}

  /// Test the current type resolution base context.
  bool hasBase(Context context) const { return base == context; }

  /// Get the base type resolution context.
  Context getBaseContext() const { return base; }

  /// Test the current type resolution context.
  bool is(Context context) const { return this->context == context; }

  /// Get the current type resolution context.
  Context getContext() const { return context; }
  /// Set the current type resolution context.
  void setContext(Context newContext) {
    context = newContext;
    flags &= ~(unsigned(TypeResolutionFlags::Direct) |
               unsigned(TypeResolutionFlags::DirectEscaping));
  }
  void setContext(std::nullopt_t) { setContext(Context::None); }

  /// Get the current flags.
  TypeResolutionFlags getFlags() const { return TypeResolutionFlags(flags); }

  const ScopeBinder *getScopeBinder() const { return scopeBinder; }
  void setScopeBinder(const ScopeBinder *binder) { scopeBinder = binder; }

  /// Whether this is a position in a function's signature where the scopes
  /// written are applied. We don't know how to apply scopes in other positions
  /// yet, and should diagnose uses of scopes.
  bool isScopePosition() const {
    return scopeBinder && (is(Context::FunctionInput) ||
                          is(Context::InoutFunctionInput) ||
                          is(Context::FunctionResult));
  }

  /// Is this type resolution context an expression.
  bool isAnyExpr() const {
    switch (base) {
    case Context::InExpression:
    case Context::ExplicitCastExpr:
    case Context::ForEachStmt:
    case Context::EditorPlaceholderExpr:
    case Context::ClosureExpr:
      return true;
    case Context::None:
    case Context::ScalarGenericArgument:
    case Context::VariadicGenericArgument:
    case Context::TupleElement:
    case Context::PackElement:
    case Context::FunctionInput:
    case Context::VariadicFunctionInput:
    case Context::InoutFunctionInput:
    case Context::FunctionResult:
    case Context::ExtensionBinding:
    case Context::SubscriptDecl:
    case Context::EnumElementDecl:
    case Context::MacroDecl:
    case Context::EnumPatternPayload:
    case Context::TypeAliasDecl:
    case Context::GenericTypeAliasDecl:
    case Context::GenericRequirement:
    case Context::ExistentialConstraint:
    case Context::SameTypeRequirement:
    case Context::ProtocolMetatypeBase:
    case Context::MetatypeBase:
    case Context::ImmediateOptionalTypeArgument:
    case Context::AbstractFunctionDecl:
    case Context::Inherited:
    case Context::GenericParameterInherited:
    case Context::AssociatedTypeInherited:
    case Context::CustomAttr:
    case Context::Inverted:
    case Context::PatternBindingDecl:
    case Context::RawLayoutAttr:
      return false;
    }
    llvm_unreachable("unhandled kind");
  }

  /// Whether a generic constraint type is implicitly an
  /// existential type in this context.
  bool isConstraintImplicitExistential() const {
    switch (context) {
    case Context::Inherited:
    case Context::GenericParameterInherited:
    case Context::AssociatedTypeInherited:
    case Context::ExtensionBinding:
    case Context::TypeAliasDecl:
    case Context::GenericTypeAliasDecl:
    case Context::GenericRequirement:
    case Context::ExistentialConstraint:
    case Context::MetatypeBase:
    case Context::Inverted:
      return false;
    case Context::None:
    case Context::ScalarGenericArgument:
    case Context::VariadicGenericArgument:
    case Context::PackElement:
    case Context::TupleElement:
    case Context::InExpression:
    case Context::ExplicitCastExpr:
    case Context::ForEachStmt:
    case Context::PatternBindingDecl:
    case Context::EditorPlaceholderExpr:
    case Context::ClosureExpr:
    case Context::FunctionInput:
    case Context::VariadicFunctionInput:
    case Context::InoutFunctionInput:
    case Context::FunctionResult:
    case Context::SubscriptDecl:
    case Context::EnumElementDecl:
    case Context::MacroDecl:
    case Context::EnumPatternPayload:
    case Context::SameTypeRequirement:
    case Context::ProtocolMetatypeBase:
    case Context::ImmediateOptionalTypeArgument:
    case Context::AbstractFunctionDecl:
    case Context::CustomAttr:
    case Context::RawLayoutAttr:
      return true;
    }
    llvm_unreachable("covered switch");
  }

  /// Whether pack expansion types are supported in this context.
  bool isPackExpansionSupported() const {
    switch (context) {
    case Context::FunctionInput:
    case Context::VariadicFunctionInput:
    case Context::PackElement:
    case Context::TupleElement:
    case Context::VariadicGenericArgument:
    case Context::Inverted:
      return true;
    case Context::None:
    case Context::PatternBindingDecl:
    case Context::ScalarGenericArgument:
    case Context::Inherited:
    case Context::GenericParameterInherited:
    case Context::AssociatedTypeInherited:
    case Context::ExtensionBinding:
    case Context::TypeAliasDecl:
    case Context::GenericTypeAliasDecl:
    case Context::GenericRequirement:
    case Context::ExistentialConstraint:
    case Context::MetatypeBase:
    case Context::InExpression:
    case Context::ExplicitCastExpr:
    case Context::ForEachStmt:
    case Context::EditorPlaceholderExpr:
    case Context::ClosureExpr:
    case Context::InoutFunctionInput:
    case Context::FunctionResult:
    case Context::SubscriptDecl:
    case Context::EnumElementDecl:
    case Context::MacroDecl:
    case Context::EnumPatternPayload:
    case Context::SameTypeRequirement:
    case Context::ProtocolMetatypeBase:
    case Context::ImmediateOptionalTypeArgument:
    case Context::AbstractFunctionDecl:
    case Context::CustomAttr:
    case Context::RawLayoutAttr:
      return false;
    }
    llvm_unreachable("covered switch");
  }

  /// Whether we are resolving a type in a generic argument list.
  bool isGenericArgument() const {
    switch (context) {
    case Context::ScalarGenericArgument:
    case Context::VariadicGenericArgument:
      return true;

    case Context::None:
    case Context::Inherited:
    case Context::FunctionInput:
    case Context::PackElement:
    case Context::TupleElement:
    case Context::GenericRequirement:
    case Context::SameTypeRequirement:
    case Context::ExtensionBinding:
    case Context::TypeAliasDecl:
    case Context::GenericTypeAliasDecl:
    case Context::ExistentialConstraint:
    case Context::MetatypeBase:
    case Context::InExpression:
    case Context::ExplicitCastExpr:
    case Context::ForEachStmt:
    case Context::PatternBindingDecl:
    case Context::EditorPlaceholderExpr:
    case Context::ClosureExpr:
    case Context::VariadicFunctionInput:
    case Context::InoutFunctionInput:
    case Context::FunctionResult:
    case Context::SubscriptDecl:
    case Context::EnumElementDecl:
    case Context::MacroDecl:
    case Context::EnumPatternPayload:
    case Context::ProtocolMetatypeBase:
    case Context::ImmediateOptionalTypeArgument:
    case Context::AbstractFunctionDecl:
    case Context::CustomAttr:
    case Context::Inverted:
    case Context::GenericParameterInherited:
    case Context::AssociatedTypeInherited:
    case Context::RawLayoutAttr:
      return false;
    }
    llvm_unreachable("covered switch");
  }

  /// Whether we are resolving a type in a `where` clause, generic parameter
  /// declaration inheritance clause, or associated type inheritance clause.
  bool isGenericRequirement() const {
    switch (base) {
    case Context::GenericRequirement:
    case Context::SameTypeRequirement:
    case Context::GenericParameterInherited:
    case Context::AssociatedTypeInherited:
      return true;

    case Context::None:
    case Context::Inherited:
    case Context::FunctionInput:
    case Context::PackElement:
    case Context::TupleElement:
    case Context::ScalarGenericArgument:
    case Context::VariadicGenericArgument:
    case Context::ExtensionBinding:
    case Context::TypeAliasDecl:
    case Context::GenericTypeAliasDecl:
    case Context::ExistentialConstraint:
    case Context::MetatypeBase:
    case Context::InExpression:
    case Context::ExplicitCastExpr:
    case Context::ForEachStmt:
    case Context::PatternBindingDecl:
    case Context::EditorPlaceholderExpr:
    case Context::ClosureExpr:
    case Context::VariadicFunctionInput:
    case Context::InoutFunctionInput:
    case Context::FunctionResult:
    case Context::SubscriptDecl:
    case Context::EnumElementDecl:
    case Context::MacroDecl:
    case Context::EnumPatternPayload:
    case Context::ProtocolMetatypeBase:
    case Context::ImmediateOptionalTypeArgument:
    case Context::AbstractFunctionDecl:
    case Context::CustomAttr:
    case Context::Inverted:
    case Context::RawLayoutAttr:
      return false;
    }
    llvm_unreachable("covered switch");
  }

  /// Determine whether all of the given options are set.
  bool contains(TypeResolutionFlags set) const {
    return !static_cast<bool>(unsigned(set) & ~unsigned(flags));
  }

  friend bool operator==(TypeResolutionOptions lhs, TypeResolutionOptions rhs) {
    return lhs.base == rhs.base && lhs.context == rhs.context &&
           lhs.flags == rhs.flags && lhs.scopeBinder == rhs.scopeBinder;
  }

  friend bool operator!=(TypeResolutionOptions lhs, TypeResolutionOptions rhs) {
    return !(lhs == rhs);
  }

  /// Produce type resolution options with additional flags.
  friend TypeResolutionOptions operator|(TypeResolutionOptions lhs,
                                         TypeResolutionFlags rhs) {
    return lhs |= rhs;
  }

  /// Merge additional flags into type resolution options.
  friend TypeResolutionOptions &operator|=(TypeResolutionOptions &lhs,
                                           TypeResolutionFlags rhs) {
    lhs.flags |= unsigned(rhs);
    return lhs;
  }

  /// Test whether any given flag is set in the type resolution options.
  friend bool operator&(TypeResolutionOptions lhs, TypeResolutionFlags rhs) {
    return lhs.flags & unsigned(rhs);
  }

  /// Produce type resolution options with removed flags.
  friend TypeResolutionOptions operator-(TypeResolutionOptions lhs,
                                         TypeResolutionFlags rhs) {
    return lhs -= rhs;
  }

  /// Remove the flags from the type resolution options.
  friend TypeResolutionOptions &operator-=(TypeResolutionOptions &lhs,
                                           TypeResolutionFlags rhs) {
    lhs.flags &= ~unsigned(rhs);
    return lhs;
  }
  /// Strip the contextual options from the given type resolution options.
  inline TypeResolutionOptions withoutContext(bool preserveSIL = false) const {
    auto copy = *this;
    copy.setContext(std::nullopt);
    // FIXME: Move SILType to TypeResolverContext.
    if (!preserveSIL) copy -= TypeResolutionFlags::SILType;
    return copy;
  }

  inline
  TypeResolutionOptions withContext(TypeResolverContext context) const {
    auto copy = *this;
    copy.setContext(context);
    return copy;
  }

  inline
  TypeResolutionOptions withBaseContext(TypeResolverContext context) const {
    auto copy = *this;
    copy.base = context;
    return copy;
  }
};

/// A function reference used to "open" the given unbound generic type
/// by introducing generic arguments and constructing a \c NominalType
/// out of them.
///
/// \returns the \c null type on failure.
using OpenUnboundGenericTypeFn = llvm::function_ref<Type(UnboundGenericType *)>;

/// A function reference used to handle a PlaceholderTypeRepr.
using HandlePlaceholderTypeReprFn =
    llvm::function_ref<Type(ASTContext &, PlaceholderTypeRepr *)>;

/// A function reference used to replace pack elements with opened
/// element archetypes when resolving a \c PackElementTypeRepr.
using OpenPackElementFn =
    llvm::function_ref<Type(Type, PackElementTypeRepr *)>;

using OpenRequirementFn =
    llvm::function_ref<void(GenericTypeDecl *, TypeSubstitutionFn)>;

/// Handles the resolution of types within a given declaration context,
/// which might involve resolving generic parameters to a particular
/// stage.
class TypeResolution {
  DeclContext *dc;
  TypeResolutionStage stage;
  TypeResolutionOptions options;
  OpenUnboundGenericTypeFn unboundTyOpener;
  HandlePlaceholderTypeReprFn placeholderHandler;
  OpenPackElementFn packElementOpener;
  OpenRequirementFn requirementOpener;
  GenericSignature genericSig;

private:
  TypeResolution(DeclContext *dc, GenericSignature genericSig,
                 TypeResolutionStage stage, TypeResolutionOptions options,
                 OpenUnboundGenericTypeFn unboundTyOpener,
                 HandlePlaceholderTypeReprFn placeholderHandler,
                 OpenPackElementFn packElementOpener,
                 OpenRequirementFn requirementOpener)
      : dc(dc), stage(stage), options(options),
        unboundTyOpener(unboundTyOpener),
        placeholderHandler(placeholderHandler),
        packElementOpener(packElementOpener),
        requirementOpener(requirementOpener), genericSig(genericSig) {}

public:
  /// Form a type resolution for the structure of a type, which does not
  /// attempt to resolve member types of type parameters to a particular
  /// associated type.
  static TypeResolution
  forStructural(DeclContext *dc, TypeResolutionOptions opts,
                OpenUnboundGenericTypeFn unboundTyOpener,
                HandlePlaceholderTypeReprFn placeholderHandler,
                OpenPackElementFn packElementOpener);

  /// Form a type resolution for an interface type, which is a complete
  /// description of the type using generic parameters.
  static TypeResolution
  forInterface(DeclContext *dc, TypeResolutionOptions opts,
               OpenUnboundGenericTypeFn unboundTyOpener,
               HandlePlaceholderTypeReprFn placeholderHandler,
               OpenPackElementFn packElementOpener,
               OpenRequirementFn requirementOpener = nullptr);

  /// Form a type resolution for an interface type, which is a complete
  /// description of the type using generic parameters.
  static TypeResolution
  forInterface(DeclContext *dc, GenericSignature genericSig,
               TypeResolutionOptions opts,
               OpenUnboundGenericTypeFn unboundTyOpener,
               HandlePlaceholderTypeReprFn placeholderHandler,
               OpenPackElementFn packElementOpener,
               OpenRequirementFn requirementOpener = nullptr);

  /// Form a type resolution for a contextual type, which is a complete
  /// description of the type using the archetypes of the given generic
  /// environment.
  static Type
  resolveContextualType(TypeRepr *TyR, DeclContext *dc,
                        TypeResolutionOptions opts,
                        OpenUnboundGenericTypeFn unboundTyOpener,
                        HandlePlaceholderTypeReprFn placeholderHandler,
                        OpenPackElementFn packElementOpener,
                        OpenRequirementFn requirementOpener = nullptr,
                        SILTypeResolutionContext *silContext = nullptr);

  static Type
  resolveContextualType(TypeRepr *TyR, DeclContext *dc,
                        GenericSignature genericSig, TypeResolutionOptions opts,
                        OpenUnboundGenericTypeFn unboundTyOpener,
                        HandlePlaceholderTypeReprFn placeholderHandler,
                        OpenPackElementFn packElementOpener,
                        OpenRequirementFn requirementOpener = nullptr,
                        SILTypeResolutionContext *silContext = nullptr);

public:
  TypeResolution withOptions(TypeResolutionOptions opts) const;

  TypeResolution withoutPackElementOpener() const;

public:
  /// Retrieve the ASTContext in which this resolution occurs.
  ASTContext &getASTContext() const;

  /// Retrieve the declaration context in which type resolution will be
  /// performed.
  DeclContext *getDeclContext() const { return dc; }

  /// Retrieve the type resolution stage.
  TypeResolutionStage getStage() const { return stage; }

  TypeResolutionOptions getOptions() const { return options; }

  OpenUnboundGenericTypeFn getUnboundTypeOpener() const {
    return unboundTyOpener;
  }

  static Type defaultUnboundTypeOpener(UnboundGenericType *ty) {
    // FIXME: Don't let unbound generic types escape type resolution.
    // For now, just return the unbound generic type.
    return ty;
  }

  HandlePlaceholderTypeReprFn getPlaceholderHandler() const {
    return placeholderHandler;
  }

  OpenPackElementFn getPackElementOpener() const {
    return packElementOpener;
  }

  OpenRequirementFn getRequirementOpener() const {
    return requirementOpener;
  }

  /// Retrieves the generic signature for the context, or NULL if there is
  /// no generic signature to resolve types.
  GenericSignature getGenericSignature() const;

  /// Resolves a TypeRepr to a type.
  ///
  /// Performs name lookup, checking of generic arguments, and so on in order
  /// to create a well-formed type.
  ///
  /// \param TyR The type representation to check.
  /// \param silContext Used to look up generic parameters in SIL mode.
  ///
  /// \returns A well-formed type that is never null, or an \c ErrorType in case of an error.
  Type resolveType(TypeRepr *TyR,
                   SILTypeResolutionContext *silContext = nullptr) const;

  /// Determine whether the given two types are equivalent within this
  /// type resolution context.
  bool areSameType(Type type1, Type type2) const;

  /// Resolve a reference to the given type declaration within a particular
  /// context.
  ///
  /// This routine aids unqualified name lookup for types by performing the
  /// resolution necessary to rectify the declaration found by name lookup with
  /// the declaration context from which name lookup started.
  ///
  /// \param typeDecl The type declaration found by name lookup.
  /// \param foundDC The declaration context this type reference was found in.
  /// \param isSpecialized Whether the type will have generic arguments applied.
  ///
  /// \returns the resolved type.
  Type resolveTypeInContext(TypeDecl *typeDecl, DeclContext *foundDC,
                            bool isSpecialized) const;

  /// Apply generic arguments to the unbound generic type represented by the
  /// given declaration and parent type.
  ///
  /// This function requires the correct number of generic arguments,
  /// whereas applyGenericArguments emits diagnostics in those cases.
  ///
  /// \param decl The declaration that the resulting bound generic type
  /// shall reference.
  /// \param parentTy The parent type.
  /// \param loc The source location for diagnostic reporting.
  /// \param genericArgs The list of generic arguments to apply.
  ///
  /// \returns A NominalType bound to the given arguments, or null on
  /// error.
  ///
  /// \see applyGenericArguments
  Type applyUnboundGenericArguments(GenericTypeDecl *decl, Type parentTy,
                                    SourceLoc loc,
                                    ArrayRef<Type> genericArgs,
                                    bool *diagnosedRequirementFailure=nullptr) const;
};

void diagnoseInvalidGenericArguments(SourceLoc loc, ValueDecl *decl,
                                     unsigned argCount, unsigned paramCount,
                                     bool hasParameterPack,
                                     SourceRange angleBrackets);

/// \param repr the repr for the type of the parameter.
/// \param ty the non-error resolved type of the repr.
/// \param ownership the ownership kind of the parameter
/// \returns true iff a diagnostic was emitted and the \c repr was invalidated.
bool diagnoseMissingOwnership(ParamSpecifier ownership,
                              TypeRepr *repr, Type ty,
                              const TypeResolution &resolution);

/// Whether the scopes written in \p fn's signature are resolved into its types
/// rather than unconditionally diagnosed.
bool resolvesScopesInSignature(AbstractFunctionDecl *fn);

/// Stack allocated intrusive linked list of the function types in a function's
/// signature, to track what scope identifiers are bound and quickly identify
/// relative depth for scope references during resolution.
///
/// A declaration has a binder for its own function type, and nested binders for
/// the function types written in its signature. An instance member additionally
/// has an outer binder, for the curried function type `self` is passed to.
///
/// Each binds the scope parameters declared explicitly, then the referenced
/// accesses of its parameters. The outermost binder first binds the scope
/// parameters of `self`'s type. Named scope parameters come before accesses so
/// that their indices don't depend on which accesses something refers to.
class ScopeBinder {
public:
  /// The kind of the function type this binder corresponds to. This determines
  /// what storage is applicable to this binder.
  enum class Kind {
    /// An instance member's outer function type, which `self` is passed to.
    Outer,
    /// The declaration's own function type.
    Decl,
    /// A function type written in the signature.
    Nested,
  };

private:
  Kind TheKind;
  AbstractFunctionDecl *Fn;
  /// The function type written in the signature. Null unless `Nested`.
  FunctionTypeRepr *Repr;
  /// The binder of the function type it's in, or null for the outermost.
  const ScopeBinder *Parent;
  /// The binder of the declaration's own function type. Null for `Outer`.
  const ScopeBinder *DeclBinder;
  /// The number of function types between this one and the declaration's own.
  /// Unused for `Outer`.
  ScopeDepth Depth;
  /// The names of the scope parameters it binds ahead of its accesses. The name
  /// at index `i` corresponds to scope parameter `i`.
  SmallVector<Located<ScopeName>> Named;
  /// The index in `Named` of the first scope parameter it declares.
  unsigned FirstDeclaredIndex = 0;
  /// The scopes of its parameters' accesses. The scope at index `i` is
  /// parameter `i`'s. Empty for `Nested`.
  SmallVector<ScopeRef> Accesses;

  /// Bind the scope parameters of `self`'s type if it's the outermost, then
  /// \p declared.
  void bindScopeParams(ScopeParamNames declared);

public:
  /// The binder of the instance member \p fn's outer function type. It binds
  /// `&self` if \p isSelfReferenced.
  ScopeBinder(AbstractFunctionDecl *fn, bool isSelfReferenced);
  /// The binder of \p fn's own function type. \p outer is the outer binder of
  /// an instance member, and null otherwise. Its parameters' accesses have the
  /// scopes \p paramAccesses.
  ScopeBinder(AbstractFunctionDecl *fn, const ScopeBinder *outer,
              ArrayRef<ScopeRef> paramAccesses);
  /// The binder of the function type \p repr, written on a parameter or result
  /// of \p parent's function type, which declares the scope parameters
  /// \p declared. \p parent must not be an outer binder, since `self` has no
  /// written type.
  ScopeBinder(const ScopeBinder &parent, FunctionTypeRepr *repr,
              ScopeParamNames declared)
      : TheKind(Kind::Nested), Fn(parent.Fn), Repr(repr), Parent(&parent),
        DeclBinder(parent.DeclBinder), Depth(parent.Depth.deeper()) {
    ASSERT(parent.getKind() != Kind::Outer &&
           "parent should be a declaration or nested function type");
    bindScopeParams(declared);
  }

  // A binder is referred to by address.
  ScopeBinder(const ScopeBinder &) = delete;
  ScopeBinder &operator=(const ScopeBinder &) = delete;
  // Binders are always stack allocated and (must) only link to binders higher
  // up the call stack, so parents outlive their children. No dangling pointers!
  void *operator new(size_t) = delete;

  Kind getKind() const { return TheKind; }
  AbstractFunctionDecl *getFunction() const { return Fn; }
  /// The names of the scope parameters it binds ahead of its accesses. The name
  /// at index `i` corresponds to scope parameter `i`.
  ScopeParamNames getNamed() const { return Named; }
  /// The scope parameters it declares, which end `Named`.
  ScopeParamNames getDeclared() const {
    return ArrayRef(Named).drop_front(FirstDeclaredIndex);
  }
  /// The index in `Named` of the first scope parameter it declares.
  unsigned getFirstDeclaredIndex() const { return FirstDeclaredIndex; }
  /// The scopes of its parameters' accesses. The scope at index `i` is
  /// parameter `i`'s. The outer function type's only parameter is `self`. Only
  /// for `Outer` and `Decl` binders.
  ArrayRef<ScopeRef> getAccesses() const {
    ASSERT(getKind() != Kind::Nested &&
           "a written function type's accesses are in its `Param`s");
    return Accesses;
  }

  /// The scope parameters its function type binds: `Named`, then the accesses
  /// that something refers to.
  ScopeSignature getSignature() const;

  /// Whether \p name names a parameter that would be "in scope" here.
  ///
  /// TODO: Support scopes named by the parameters of function types preferring
  /// explicitly named scopes within a function type.
  bool namesFunctionTypeParam(Identifier name) const;

  /// The scope parameter named \p name relative to this binder, or `nullopt` if
  /// the scope can't be found. Looks in this and the enclosing function types,
  /// innermost first.
  std::optional<ScopeRef> lookUpScopeParam(ScopeName name) const;

  /// The scope of the access of the declaration's parameter \p index relative
  /// to this binder, or an error scope if its binding was diagnosed. Only for
  /// an access the signature refers to, once the accesses are resolved. Only
  /// for `Decl` and `Nested` binders.
  ScopeRef lookUpParamAccess(unsigned index) const;

  /// The scope of `&self` relative to this binder. Only for an instance member
  /// whose signature refers to `&self`. Only for `Decl` and `Nested` binders.
  ScopeRef lookUpSelfAccess() const;

  // TODO: Describe a scope parameter as a `ScopeRepr`, like `a` or `&x`, so
  // diagnostics can print it instead of `σ_0`.
};

/// Utility type that builds and owns the binders of a function declaration. The
/// inner binder (`DeclBinder`) references `OuterBinder` by address, which this
/// type builds in place, and "scopes not applicable" can be represented by an
/// optional `FunctionScopeBinders`.
class FunctionScopeBinders {
  /// The binder of an instance member's outer function type. It binds the scope
  /// parameters of `self`'s type, then `&self`.
  std::optional<ScopeBinder> OuterBinder;
  /// The binder of the declaration's own function type.
  ScopeBinder DeclBinder;

public:
  /// Build the binders of the declaration \p fn.
  explicit FunctionScopeBinders(AbstractFunctionDecl *fn);
  /// Build the binders of the declaration \p fn, whose parameters' and
  /// `self`'s accesses have the scopes \p accesses.
  FunctionScopeBinders(AbstractFunctionDecl *fn,
                       const ParamAccessScopes &accesses);

  // `DeclBinder` refers to `OuterBinder` by address.
  FunctionScopeBinders(const FunctionScopeBinders &) = delete;
  FunctionScopeBinders &operator=(const FunctionScopeBinders &) = delete;
  // Like a `ScopeBinder`, it lives on the stack.
  void *operator new(size_t) = delete;

  /// The binder of an instance member's outer function type.
  const ScopeBinder &getOuterBinder() const {
    ASSERT(OuterBinder && "only an instance member has an outer function type");
    return *OuterBinder;
  }
  /// The binder to resolve the declaration's parameter and result types with.
  const ScopeBinder &getDeclBinder() const { return DeclBinder; }
};

/// Restrict \p ty, resolved from the type \p attr is written on, to the scope
/// \p attr names, relative to \p binder. Returns an error type if it was
/// diagnosed.
Type applyScopedAttr(const ScopeBinder &binder, ScopedTypeAttr *attr, Type ty);

/// Resolve the scope the `@_accessScope` on \p repr binds a parameter's access
/// to, relative to \p binder. Checks that \p flags isn't consuming. Returns the
/// call's body if there's none, and `nullopt` if it was diagnosed
ScopeRef resolveAccessBinding(const ScopeBinder &binder,
                              TypeRepr *repr, ParameterTypeFlags flags);

/// Check that \p ty, the type of a parameter or result in \p fn's signature
/// resolved from \p repr, is saturated with scopes, diagnosing and returning an
/// error type if it isn't.
Type checkScopeSaturated(AbstractFunctionDecl *fn, TypeRepr *repr, Type ty);

/// Check that \p ty, the opaque result type of \p fn resolved from \p repr,
/// has no non-escapable type, whose scope can't be written there, diagnosing
/// and returning an error type if it does.
Type checkOpaqueResultScopes(FuncDecl *fn, TypeRepr *repr, Type ty);

/// Diagnose the scope parameters \p binder declares that are redeclared,
/// shadow its type's, or are unused in its function type \p fnTy.
void checkDeclaredScopeParams(const ScopeBinder &binder, Type fnTy);

/// Add the scopes of the accesses of \p fn's parameters to \p params, and the
/// number of scope parameters its type binds to \p info, if its signature
/// resolves scopes. \p params and \p result are the types of its parameters and
/// result. Restricts an initializer's \p result to its type's scope parameters.
///
/// DISCUSSION: This exists to avoid exposing implementation details about scope
/// representation outside of TypeCheckScopeRestrictions.
void addScopes(AbstractFunctionDecl *fn, AnyFunctionType::ExtInfoBuilder &info,
               MutableArrayRef<AnyFunctionType::Param> params, Type &result);

/// Get \p selfTy, the type of the instance member or initializer \p fn's
/// `self`, applied to its own scope parameters if \p fn's signature resolves
/// scopes, the scope analogue of a declared interface type. Assumes the
/// function type it's directly in binds them first.
Type getScopedSelfType(AbstractFunctionDecl *fn, Type selfTy);

/// Add the scope of the access of the method \p fn's `self` to \p self, and the
/// number of scope parameters the outer function type of its curried type binds
/// to \p info, if its signature resolves scopes. Restricts \p self to the
/// scope parameters of its type.
///
/// DISCUSSION: This exists to avoid exposing implementation details about scope
/// representation outside of TypeCheckScopeRestrictions.
void addSelfScopes(AbstractFunctionDecl *fn,
                   AnyFunctionType::ExtInfoBuilder &info,
                   AnyFunctionType::Param &self);

/// Diagnose the scope parameters \p fn declares that are redeclared, unused, or
/// shadow its type's, and the scopes in its signature that refer to or bind
/// the accesses of consumed parameters. Does nothing if its signature doesn't
/// resolve scopes.
void checkScopedSignature(AbstractFunctionDecl *fn);

/// Diagnose \p storage if it's a computed property or subscript whose type
/// contains a non-escapable type, since its accessors don't resolve scopes.
void checkStorageScopes(AbstractStorageDecl *storage);

} // end namespace swift

#endif /* SWIFT_SEMA_TYPE_CHECK_TYPE_H */
