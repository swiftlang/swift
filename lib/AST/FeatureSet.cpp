//===--- FeatureSet.cpp - Language feature support --------------*- C++ -*-===//
//
// This source file is part of the Swift.org open source project
//
// Copyright (c) 2024 - 2025 Apple Inc. and the Swift project authors
// Licensed under Apache License v2.0 with Runtime Library Exception
//
// See https://swift.org/LICENSE.txt for license information
// See https://swift.org/CONTRIBUTORS.txt for the list of Swift project authors
//
//===----------------------------------------------------------------------===//

#include "FeatureSet.h"

#include "swift/AST/ASTWalker.h"
#include "swift/AST/AvailabilityQuery.h"
#include "swift/AST/Decl.h"
#include "swift/AST/ExistentialLayout.h"
#include "swift/AST/GenericParamList.h"
#include "swift/AST/NameLookup.h"
#include "swift/AST/Pattern.h"
#include "swift/AST/ProtocolConformance.h"
#include "swift/AST/TypeCheckRequests.h"
#include "swift/Basic/Assertions.h"
#include "swift/Basic/STLExtras.h"

using namespace swift;

/// Calls \p callback for each type in each requirement provided by
/// \p source.
///
/// @returns true after short-circuiting if the callback returned true for
///          any of the types
static bool
forAllRequirementTypes(WhereClauseOwner &&source,
                       llvm::function_ref<bool(Type, TypeRepr *)> callback) {
  return std::move(source).visitRequirements(
      TypeResolutionStage::Interface,
      [&](const Requirement &req, RequirementRepr *reqRepr) {
        switch (req.getKind()) {
        case RequirementKind::SameShape:
        case RequirementKind::Conformance:
        case RequirementKind::SameType:
        case RequirementKind::Superclass:
          if (callback(req.getFirstType(),
                       RequirementRepr::getFirstTypeRepr(reqRepr)))
            return true;

          if (callback(req.getSecondType(),
                       RequirementRepr::getSecondTypeRepr(reqRepr)))
            return true;

          break;

        case RequirementKind::Layout:
          if (callback(req.getFirstType(),
                       RequirementRepr::getFirstTypeRepr(reqRepr)))
            return true;
          break;
        }
        return false;
      });
}

/// Does the interface of this declaration use a type for which the
/// given predicate returns true?
static bool usesTypeMatching(const Decl *decl,
                             llvm::function_ref<bool(Type)> fn) {
  if (auto value = dyn_cast<ValueDecl>(decl)) {
    if (Type type = value->getInterfaceType()) {
      return type.findIf(fn);
    }
  }

  return false;
}

// Does the where-clause use a type for which the given predicate returns true?
static bool usesTypeMatching(WhereClauseOwner &&source,
                             llvm::function_ref<bool(Type)> fn) {
  return forAllRequirementTypes(
      std::move(source),
      [&](Type ty, TypeRepr *_unused_) { return ty.findIf(fn); });
}

// ----------------------------------------------------------------------------
// MARK: - Standard Features
// ----------------------------------------------------------------------------

/// Functions to determine which features a particular declaration uses. The
/// usesFeatureNNN functions correspond to the features in Features.def.

#define BASELINE_LANGUAGE_FEATURE(FeatureName, SENumber, Description)          \
  static bool usesFeature##FeatureName(Decl *decl) { return false; }
#define LANGUAGE_FEATURE(FeatureName, SENumber, Description)
#include "swift/Basic/Features.def"

#define UNINTERESTING_FEATURE(FeatureName)                                     \
  static bool usesFeature##FeatureName(Decl *decl) { return false; }

// ----------------------------------------------------------------------------
// MARK: - Upcoming Features
// ----------------------------------------------------------------------------

UNINTERESTING_FEATURE(ConciseMagicFile)
UNINTERESTING_FEATURE(ForwardTrailingClosures)
UNINTERESTING_FEATURE(StrictConcurrency)
UNINTERESTING_FEATURE(BareSlashRegexLiterals)
UNINTERESTING_FEATURE(DeprecateApplicationMain)
UNINTERESTING_FEATURE(ImportObjcForwardDeclarations)
UNINTERESTING_FEATURE(DisableOutwardActorInference)
UNINTERESTING_FEATURE(InternalImportsByDefault)
UNINTERESTING_FEATURE(IsolatedDefaultValues)
UNINTERESTING_FEATURE(GlobalConcurrency)
UNINTERESTING_FEATURE(FullTypedThrows)
UNINTERESTING_FEATURE(ExistentialAny)
UNINTERESTING_FEATURE(InferSendableFromCaptures)
UNINTERESTING_FEATURE(ImplicitOpenExistentials)
UNINTERESTING_FEATURE(MemberImportVisibility)

// ----------------------------------------------------------------------------
// MARK: - Experimental Features
// ----------------------------------------------------------------------------

UNINTERESTING_FEATURE(StaticAssert)
UNINTERESTING_FEATURE(FlowSensitiveConcurrencyCaptures)
UNINTERESTING_FEATURE(CodeItemMacros)
UNINTERESTING_FEATURE(PreambleMacros)
UNINTERESTING_FEATURE(TupleConformances)
UNINTERESTING_FEATURE(SymbolLinkageMarkers)
UNINTERESTING_FEATURE(LazyImmediate)
UNINTERESTING_FEATURE(MoveOnlyClasses)
UNINTERESTING_FEATURE(NoImplicitCopy)
UNINTERESTING_FEATURE(OldOwnershipOperatorSpellings)
UNINTERESTING_FEATURE(MoveOnlyEnumDeinits)
UNINTERESTING_FEATURE(MoveOnlyTuples)
UNINTERESTING_FEATURE(MoveOnlyPartialReinitialization)
UNINTERESTING_FEATURE(NoncopyableCasting)
UNINTERESTING_FEATURE(AccessLevelOnImport)
UNINTERESTING_FEATURE(AllowNonResilientAccessInPackage)
UNINTERESTING_FEATURE(ClientBypassResilientAccessInPackage)
UNINTERESTING_FEATURE(LayoutStringValueWitnesses)
UNINTERESTING_FEATURE(LayoutStringValueWitnessesInstantiation)
UNINTERESTING_FEATURE(DifferentiableProgramming)
UNINTERESTING_FEATURE(ForwardModeDifferentiation)
UNINTERESTING_FEATURE(AdditiveArithmeticDerivedConformances)
UNINTERESTING_FEATURE(SendableCompletionHandlers)
UNINTERESTING_FEATURE(OpaqueTypeErasure)
UNINTERESTING_FEATURE(PackageCMO)
UNINTERESTING_FEATURE(ParserRoundTrip)
UNINTERESTING_FEATURE(ParserValidation)
UNINTERESTING_FEATURE(UnqualifiedLookupValidation)
UNINTERESTING_FEATURE(ImplicitSome)
UNINTERESTING_FEATURE(ParserASTGen)
UNINTERESTING_FEATURE(BuiltinMacros)
UNINTERESTING_FEATURE(GenerateBindingsForThrowingFunctionsInCXX)
UNINTERESTING_FEATURE(DeprecateCompatMemberwiseInit)
UNINTERESTING_FEATURE(ReferenceBindings)
UNINTERESTING_FEATURE(BuiltinModule)
UNINTERESTING_FEATURE(RegionBasedIsolation)
UNINTERESTING_FEATURE(PlaygroundExtendedCallbacks)
UNINTERESTING_FEATURE(ThenStatements)
UNINTERESTING_FEATURE(DoExpressions)
UNINTERESTING_FEATURE(ForExpressions)
UNINTERESTING_FEATURE(ImplicitLastExprResults)
UNINTERESTING_FEATURE(RawLayout)
UNINTERESTING_FEATURE(Embedded)
UNINTERESTING_FEATURE(Volatile)
UNINTERESTING_FEATURE(SuppressedAssociatedTypes)
UNINTERESTING_FEATURE(SuppressedAssociatedTypesWithDefaults)
UNINTERESTING_FEATURE(SourceWarningControl)
UNINTERESTING_FEATURE(StructLetDestructuring)
UNINTERESTING_FEATURE(MacrosOnImports)
UNINTERESTING_FEATURE(NonisolatedNonsendingByDefault)
UNINTERESTING_FEATURE(KeyPathWithMethodMembers)
UNINTERESTING_FEATURE(ImportMacroAliases)
UNINTERESTING_FEATURE(NoExplicitNonIsolated)
UNINTERESTING_FEATURE(EmbeddedDynamicExclusivity)
UNINTERESTING_FEATURE(TypedAllocation)
UNINTERESTING_FEATURE(BuiltinAllocRawTyped)
UNINTERESTING_FEATURE(BuiltinTypedAllocationID)
UNINTERESTING_FEATURE(MutateAndConsumeInDeinit)
UNINTERESTING_FEATURE(Cells)

bool swift::usesFeatureCChar32IsUInt32(const Decl *decl) {
  auto *TAD = dyn_cast<TypeAliasDecl>(decl);
  if (!TAD || !TAD->getName().is("CChar32"))
    return false;
  if (!TAD->getDeclContext()->isModuleScopeContext() ||
      !TAD->getModuleContext()->isStdlibModule())
    return false;
  auto underlying = TAD->getUnderlyingType();
  return underlying && !underlying->isUnicodeScalar();
}

static bool usesFeatureSubscriptParametersWithOwnership(Decl *decl) {
  auto *SD = dyn_cast<SubscriptDecl>(decl);
  if (!SD)
    return false;

  return llvm::any_of(*SD->getIndices(), [](const ParamDecl *index) {
    return index->getSpecifier() != ParamSpecifier::Default;
  });
}

static bool usesFeatureUnderscoreOwned(Decl *D) {
  return D->getAttrs().hasAttribute<OwnedAttr>();
}

// TODO: Return true for inlinable function bodies with module selectors in them
UNINTERESTING_FEATURE(ModuleSelector)

static bool usesFeatureInlineArrayTypeSugar(Decl *D) {
  return usesTypeMatching(D, [&](Type ty) {
    return isa<InlineArrayType>(ty.getPointer());
  });
}

UNINTERESTING_FEATURE(StaticExclusiveOnly)
UNINTERESTING_FEATURE(ManualOwnership)
UNINTERESTING_FEATURE(ExtractConstantsFromMembers)
UNINTERESTING_FEATURE(SameElementRequirements)
UNINTERESTING_FEATURE(SendingArgsAndResults)
UNINTERESTING_FEATURE(CheckImplementationOnly)
UNINTERESTING_FEATURE(CheckImplementationOnlyStrict)
UNINTERESTING_FEATURE(SerializeAbstractTypeLayoutForHiddenTypes)
UNINTERESTING_FEATURE(EnforceSPIOperatorGroup)

static bool usesFeatureCAttribute(Decl *decl) {
  for (auto attr : decl->getAttrs()) {
    if (auto cdeclAttr = dyn_cast<CDeclAttr>(attr))
      if (!cdeclAttr->Underscored)
        return true;
  }

  return false;
}

static bool usesFeatureTargetAttribute(Decl *decl) {
  return decl->getAttrs().hasAttribute<TargetAttr>();
}

static bool usesFeatureTailAllocatedAttribute(Decl *decl) {
  return decl->getAttrs().hasAttribute<TailAllocatedAttr>();
}

static bool usesFeatureExtendedSpecializedAttribute(Decl *decl) {
  for (auto *attr : decl->getAttrs().getAttributes<SpecializedAttr>())
    // Exported functions and types, and non-exported types.
    if (attr->isExported() || isa<NominalTypeDecl>(decl))
      return true;
  return false;
}

static bool findLifetimeAttr(Decl *decl, bool findUnderscored) {
  auto hasLifetimeAttr = [&](Decl *decl) {
    if (!decl->getAttrs().hasAttribute<LifetimeAttr>()) {
      return false;
    }
    // Since we ban mixing @lifetime and @_lifetime on the same decl, checking
    // any one LifetimeAttr on the decl is sufficient.
    // FIXME: Implement the ban.
    if (findUnderscored) {
      return decl->getAttrs().getAttribute<LifetimeAttr>()->isUnderscored();
    }
    return !decl->getAttrs().getAttribute<LifetimeAttr>()->isUnderscored();
  };

  // A property or subscript may carry the attribute on its accessors.
  if (auto *storage = dyn_cast<AbstractStorageDecl>(decl))
    return hasLifetimeAttr(storage) ||
           llvm::any_of(storage->getAllAccessors(), hasLifetimeAttr);
  return hasLifetimeAttr(decl);
}

static bool usesFeatureLifetimeDependence(Decl *decl) {
  if (findLifetimeAttr(decl, /*findUnderscored*/ false)) {
    return true;
  }

  // Guard inferred lifetime dependencies with LifetimeDependence if it was
  // enabled.
  if (!decl->getASTContext().LangOpts.hasFeature(Feature::LifetimeDependence)) {
    return false;
  }

  // Check for inferred lifetime dependencies
  if (auto *afd = dyn_cast<AbstractFunctionDecl>(decl)) {
    return afd->getInterfaceType()
      ->getAs<AnyFunctionType>()
      ->hasLifetimeDependencies();
  }
  if (auto *varDecl = dyn_cast<VarDecl>(decl)) {
    return !varDecl->getTypeInContext()->isEscapable();
  }
  return false;
}

static bool usesFeatureLifetimes(Decl *decl) {
  if (findLifetimeAttr(decl, /*findUnderscored*/ true)) {
    return true;
  }

  // Guard inferred lifetime dependencies with Lifetimes if it was enabled.
  if (!decl->getASTContext().LangOpts.hasFeature(Feature::Lifetimes)) {
    return false;
  }

  // Check for inferred lifetime dependencies
  if (auto *afd = dyn_cast<AbstractFunctionDecl>(decl)) {
    return afd->getInterfaceType()
        ->getAs<AnyFunctionType>()
        ->hasLifetimeDependencies();
  }
  if (auto *varDecl = dyn_cast<VarDecl>(decl)) {
    return !varDecl->getTypeInContext()->isEscapable();
  }
  return false;
}

static PreInverseGenericsAttr *getPreInverseGenericsExcept(Decl *decl) {
  if (auto pbd = dyn_cast<PatternBindingDecl>(decl))
    for (auto i : range(pbd->getNumPatternEntries()))
      if (auto anchorVar = pbd->getAnchoringVarDecl(i))
        return getPreInverseGenericsExcept(anchorVar);

  return decl->getAttrs().getAttribute<PreInverseGenericsAttr>();
}

static bool usesFeaturePreInverseGenericsExcept(Decl *decl) {
  if (auto *attr = getPreInverseGenericsExcept(decl))
    return attr->hasExcept(decl);
  return false;
}

static bool hasLifetimeDependencies(Type type) {
  if (auto *aft = type->getAs<AnyFunctionType>()) {
    return aft->hasExplicitLifetimeDependencies();
  }
  return false;
}

/// Search for any types within decl with lifetime dependencies. Ignore
/// lifetimes on AbstractFunctionDecl decls, since those are supported by the
/// Lifetimes feature, not ClosureLifetimes.
static bool findClosureLifetimes(Decl *decl) {
  // Search for any Decl that uses a type with lifetime dependencies, possibly
  // restricting this to explicit dependencies.
  class ClosureLifetimesWalker : public ASTWalker {

  public:
    bool useFound = false;

    PreWalkAction walkToDeclPre(Decl *D) override {
      if (auto *afd = dyn_cast<AbstractFunctionDecl>(D)) {
        // Check the parameters and result, but not the AFD itself, since
        // lifetimes on AFDs are supported by the Lifetimes feature.
        Type resultType =
            afd->getInterfaceType()->getAs<AnyFunctionType>()->getResult();
        useFound = resultType.findIf(hasLifetimeDependencies);
        return Action::StopIf(useFound);
      }

      // Check for lifetime dependence info on param and type decls.
      if (isa<ParamDecl>(D) || isa<TypeDecl>(D)) {
        useFound = usesTypeMatching(D, hasLifetimeDependencies);
        return Action::StopIf(useFound);
      }

      // Any other Decl kinds are irrelevant.
      return Action::SkipChildren();
    }
  };

  ClosureLifetimesWalker walker;
  decl->walk(walker);
  return walker.useFound;
}

static bool usesFeatureClosureLifetimes(Decl *decl) {
  // This will find function types with lifetimes & closures with lifetimes,
  // since it walks the AST rooted at decl, checking types.
  return findClosureLifetimes(decl);
}

static bool usesFeatureInoutLifetimeDependence(Decl *decl) {
  auto hasInoutLifetimeDependence = [](Decl *decl) {
    for (auto attr : decl->getAttrs().getAttributes<LifetimeAttr>()) {
      for (auto source : attr->getLifetimeEntry()->getSources()) {
        if (source.getParsedLifetimeDependenceKind() ==
            ParsedLifetimeDependenceKind::Inout) {
          return true;
        }
      }
    }
    return false;
  };

  switch (decl->getKind()) {
  case DeclKind::Var: {
    auto *var = cast<VarDecl>(decl);
    return llvm::any_of(var->getAllAccessors(), hasInoutLifetimeDependence);
  }
  default:
    return hasInoutLifetimeDependence(decl);
  }
}

static bool usesFeatureLifetimeDependenceMutableAccessors(Decl *decl) {
  if (!isa<VarDecl>(decl)) {
    return false;
  }
  auto var = cast<VarDecl>(decl);
  return var->isGetterMutating() && !var->getTypeInContext()->isEscapable();
}

static bool usesFeatureNonescapableAccessorOnTrivial(Decl *decl) {
  if (!isa<VarDecl>(decl)) {
    return false;
  }
  auto var = cast<VarDecl>(decl);
  if (!var->hasParsedAccessors()) {
    return false;
  }
  // Check for properties that are both non-Copyable and non-Escapable
  // (MutableSpan).
  if (var->getTypeInContext()->isNoncopyable()
      && !var->getTypeInContext()->isEscapable()) {
    auto selfTy = var->getDeclContext()->getSelfTypeInContext();
    // Consider 'self' trivial if it is BitwiseCopyable and Escapable
    // (UnsafeMutableBufferPointer).
    return selfTy->isBitwiseCopyable() && selfTy->isEscapable();
  }
  return false;
}

UNINTERESTING_FEATURE(DynamicActorIsolation)
UNINTERESTING_FEATURE(NonfrozenEnumExhaustivity)
UNINTERESTING_FEATURE(ClosureIsolation)
UNINTERESTING_FEATURE(Extern)
UNINTERESTING_FEATURE(ConsumeSelfInDeinit)

static bool usesFeatureAddressableParameters(Decl *d) {
  if (d->getAttrs().hasAttribute<AddressableSelfAttr>()) {
    return true;
  }

  auto fd = dyn_cast<AbstractFunctionDecl>(d);
  if (!fd) {
    return false;
  }

  for (auto pd : *fd->getParameters()) {
    if (pd->isAddressable()) {
      return true;
    }
  }
  return false;
}

static bool usesFeatureBackDeployFrozenValueTypes(Decl *d) {
  return (isa<StructDecl>(d) || isa<EnumDecl>(d)) &&
         d->getAttrs().hasAttribute<BackDeployedAttr>();
}

static bool usesFeatureAddressableTypes(Decl *d) {
  if (d->getAttrs().hasAttribute<AddressableForDependenciesAttr>()) {
    return true;
  }

  return false;
}

UNINTERESTING_FEATURE(IsolatedAny2)
UNINTERESTING_FEATURE(GlobalActorIsolatedTypesUsability)
UNINTERESTING_FEATURE(ObjCImplementation)
UNINTERESTING_FEATURE(ObjCImplementationWithResilientStorage)
UNINTERESTING_FEATURE(Sensitive)
UNINTERESTING_FEATURE(DebugDescriptionMacro)
UNINTERESTING_FEATURE(ReinitializeConsumeInMultiBlockDefer)
UNINTERESTING_FEATURE(TrailingComma)
UNINTERESTING_FEATURE(RawIdentifiers)
UNINTERESTING_FEATURE(InferIsolatedConformances)

static ABIAttr *getABIAttr(Decl *decl) {
  if (auto pbd = dyn_cast<PatternBindingDecl>(decl))
    for (auto i : range(pbd->getNumPatternEntries()))
      if (auto anchorVar = pbd->getAnchoringVarDecl(i))
        return getABIAttr(anchorVar);
  // FIXME: EnumCaseDecl/EnumElementDecl

  return decl->getAttrs().getAttribute<ABIAttr>();
}

static bool usesFeatureIsolatedConformances(Decl *decl) {
  // FIXME: Check conformances associated with this decl?
  return false;
}

UNINTERESTING_FEATURE(ConcurrencySyntaxSugar)

static bool usesFeatureCompileTimeValues(Decl *decl) {
  return decl->getAttrs().hasAttribute<ConstValAttr>() ||
         decl->getAttrs().hasAttribute<ConstInitializedAttr>();
}

UNINTERESTING_FEATURE(ClosureBodyMacro)
UNINTERESTING_FEATURE(BuiltinConcurrencyStackNesting)
UNINTERESTING_FEATURE(BuiltinTaskCancellationShield)
UNINTERESTING_FEATURE(BuiltinTaskCancellationScope)
UNINTERESTING_FEATURE(BuiltinTaskDeadline)
UNINTERESTING_FEATURE(BuiltinCancellationHandlerWithReason)
UNINTERESTING_FEATURE(BuiltinCreateSynchronousDiscardingTask)
UNINTERESTING_FEATURE(BuiltinAddTaskLocalValue)
UNINTERESTING_FEATURE(BuiltinContinuationNonCopyableSuccess)
UNINTERESTING_FEATURE(BuiltinSplitContinuations)
UNINTERESTING_FEATURE(CompileTimeValuesPreview)
UNINTERESTING_FEATURE(LiteralExpressions)
UNINTERESTING_FEATURE(StrictMemorySafety)
UNINTERESTING_FEATURE(LibraryEvolution)
UNINTERESTING_FEATURE(SafeInteropWrappers)
UNINTERESTING_FEATURE(SafeInteropWrappersNullAsEmptySpan)
UNINTERESTING_FEATURE(AssumeResilientCxxTypes)
UNINTERESTING_FEATURE(ImportNonPublicCxxMembers)
UNINTERESTING_FEATURE(ImportCxxMembersLazily)
UNINTERESTING_FEATURE(ImportUnsafeCxxMethodsAsAlwaysUnsafe)
UNINTERESTING_FEATURE(ForeignReferenceTypeInheritance)
UNINTERESTING_FEATURE(ForeignReferenceTypeSubclassing)
UNINTERESTING_FEATURE(CxxImplementation)
UNINTERESTING_FEATURE(GenerateBindingsForNoncopyableTypesInCXX)
UNINTERESTING_FEATURE(CoroutineAccessorsUnwindOnCallerError)
UNINTERESTING_FEATURE(AllowRuntimeSymbolDeclarations)
UNINTERESTING_FEATURE(DistributedActorResignRemoteID)

// TODO: Detect scope arguments anywhere in the declaration's interface type,
// which are printed even when elided, and explicit scope parameters.
static bool usesFeatureScopeRestrictions(Decl *decl) { return false; }

static bool usesFeatureCoroutineAccessors(Decl *decl) {
  auto accessorDeclUsesFeatureCoroutineAccessors = [](AccessorDecl *accessor) {
    return requiresFeatureCoroutineAccessors(accessor->getAccessorKind());
  };
  switch (decl->getKind()) {
  case DeclKind::Var: {
    auto *var = cast<VarDecl>(decl);
    return llvm::any_of(var->getAllAccessors(),
                        accessorDeclUsesFeatureCoroutineAccessors);
  }
  case DeclKind::Subscript: {
    auto *subscript = cast<SubscriptDecl>(decl);
    return llvm::any_of(subscript->getAllAccessors(),
                        accessorDeclUsesFeatureCoroutineAccessors);
  }
  case DeclKind::Accessor: {
    auto *accessor = cast<AccessorDecl>(decl);
    return accessorDeclUsesFeatureCoroutineAccessors(accessor);
  }
  default:
    return false;
  }
}

static bool usesFeatureCoroutineFunctions(Decl *decl) {
  if (auto *FD = dyn_cast<FuncDecl>(decl))
    return FD->isCoroutine() && !isa<AccessorDecl>(FD);
  
  return false;
}

UNINTERESTING_FEATURE(GeneralizedIsSameMetaTypeBuiltin)
UNINTERESTING_FEATURE(CustomAvailability)
UNINTERESTING_FEATURE(BuiltinMarkDependence)
UNINTERESTING_FEATURE(BuiltinGepProjection)

static bool usesFeatureAsyncExecutionBehaviorAttributes(Decl *decl) {
  // Explicit `@concurrent` attribute on the declaration.
  if (decl->getAttrs().hasAttribute<ConcurrentAttr>())
    return true;

  // Explicit `nonisolated(nonsending)` attribute on the declaration.
  if (auto *nonisolated = decl->getAttrs().getAttribute<NonisolatedAttr>()) {
    if (nonisolated->isNonSending())
      return true;
  }

  auto hasNonisolatedNonsendingAttr = [](TypeRepr *R) {
    if (!R)
      return false;

    return R->findIf([](TypeRepr *repr) {
      if (isa<NonisolatedNonsendingTypeRepr>(repr))
        return true;

      // We don't check for @concurrent here because it's
      // not printed in type positions since it indicates
      // old "nonisolated" state.

      return false;
    });
  };

  auto *VD = dyn_cast<ValueDecl>(decl);
  if (!VD)
    return false;

  // The declaration is going to be printed with `nonisolated(nonsending)`
  // attribute.
  if (getActorIsolation(VD).isNonisolatedNonsending())
    return true;

  // Check if any parameters that have `nonisolated(nonsending)` attribute.
  if (auto *PL = VD->getParameterList()) {
    if (llvm::any_of(*PL, [&](const ParamDecl *P) {
          return hasNonisolatedNonsendingAttr(P->getTypeRepr());
        }))
      return true;
  }

  // Check if result type has explicit `nonisolated(nonsending)` attribute.
  if (hasNonisolatedNonsendingAttr(VD->getResultTypeRepr()))
    return true;

  return false;
}

static bool usesFeatureNonexhaustiveAttribute(Decl *decl) {
  return decl->getAttrs().hasAttribute<NonexhaustiveAttr>();
}

static bool usesFeatureAlwaysInheritActorContext(Decl *decl) {
  auto *VD = dyn_cast<ValueDecl>(decl);
  if (!VD)
    return false;

  if (auto *PL = VD->getParameterList()) {
    return llvm::any_of(*PL, [&](const ParamDecl *P) {
      auto *attr = P->getAttrs().getAttribute<InheritActorContextAttr>();
      return attr && attr->isAlways();
    });
  }

  return false;
}

UNINTERESTING_FEATURE(BuiltinSelect)
UNINTERESTING_FEATURE(BuiltinInterleave)
UNINTERESTING_FEATURE(BuiltinVectorsExternC)
UNINTERESTING_FEATURE(AddressOfProperty2)
UNINTERESTING_FEATURE(ImmutableWeakCaptures)
UNINTERESTING_FEATURE(BorrowingForLoop)

static bool usesFeatureBorrowAndMutateAccessors(Decl *decl) {
  auto accessorDeclUsesFeatureBorrowAndMutateAccessors =
      [](AccessorDecl *accessor) {
        return requiresFeatureBorrowAndMutateAccessors(
            accessor->getAccessorKind());
      };
  switch (decl->getKind()) {
  case DeclKind::Var: {
    auto *var = cast<VarDecl>(decl);
    return llvm::any_of(var->getAllAccessors(),
                        accessorDeclUsesFeatureBorrowAndMutateAccessors);
  }
  case DeclKind::Accessor: {
    auto *accessor = cast<AccessorDecl>(decl);
    return accessorDeclUsesFeatureBorrowAndMutateAccessors(accessor);
  }
  default:
    return false;
  }
}

static bool usesFeatureInlineAlways(Decl *decl) {
  if (auto *inlineAttr = decl->getAttrs().getAttribute<InlineAttr>()) {
    return inlineAttr->getKind() == InlineKind::Always;
  }
  return false;
}

static bool usesFeatureAlwaysUnsafeAttribute(Decl *decl) {
  if (auto *unsafeAttr = decl->getAttrs().getAttribute<UnsafeAttr>()) {
    return unsafeAttr->isAlways();
  }
  return false;
}

static bool usesFeatureAvailabilityOSVersionQueryKind(Decl *decl) {
  for (auto *attr : decl->getAttrs().getAttributes<SemanticsAttr>()) {
    if (parseOSVersionQuerySemanticsAttr(attr->Value))
      return true;
  }
  return false;
}

/// Whether \p sig suppresses Deinitable for a type that \p parentSig, the
/// signature of the enclosing context, doesn't already suppress it for.
static bool hasOwnDeinitableInverse(GenericSignature sig,
                                    GenericSignature parentSig) {
  auto getSubjects = [](GenericSignature sig) {
    SmallVector<CanType, 2> subjects;
    if (!sig)
      return subjects;
    SmallVector<Requirement, 2> reqs;
    SmallVector<InverseRequirement, 2> inverses;
    sig->getRequirementsWithInverses(reqs, inverses);
    for (auto inverse : inverses)
      if (inverse.getKind() == InvertibleProtocolKind::Deinitable)
        subjects.push_back(inverse.subject->getCanonicalType());
    return subjects;
  };

  auto subjects = getSubjects(sig);
  if (subjects.empty())
    return false;

  auto parentSubjects = getSubjects(parentSig);
  return llvm::any_of(subjects, [&](CanType subject) {
    return !llvm::is_contained(parentSubjects, subject);
  });
}

/// Whether the declaration suppresses `Deinitable` in its inheritance clause,
/// its generic signature, its opaque result type, or the associated types of
/// its requirement signature, or extends a type that does.
static bool suppressesDeinitable(Decl *decl) {
  // Only the standard library and modules with NondeinitableTypes can
  // suppress Deinitable.
  if (!decl->getModuleContext()->isStdlibModule() &&
      !decl->getASTContext().LangOpts.hasFeature(Feature::NondeinitableTypes))
    return false;

  // An extension of a type that suppresses Deinitable. An unconstrained
  // extension of a type with a `~Deinitable` generic parameter has a signature
  // in which the parameter is Deinitable.
  if (auto *ext = dyn_cast<ExtensionDecl>(decl)) {
    auto *nominal = ext->getExtendedNominal();
    if (nominal && !isa<ProtocolDecl>(nominal) && suppressesDeinitable(nominal))
      return true;
  }

  // A struct or enum that suppresses Deinitable.
  auto *nominal = dyn_cast<NominalTypeDecl>(decl);
  if (nominal && !isa<ProtocolDecl>(nominal)) {
    InvertibleProtocolSet inverses;
    bool anyObject = false;
    (void)getDirectlyInheritedNominalTypeDecls(nominal, inverses, anyObject);
    if (inverses.contains(InvertibleProtocolKind::Deinitable))
      return true;
  }

  // A generic signature that suppresses Deinitable. Inverses that are
  // inherited from the enclosing context, like those of the `Self` parameter
  // of a protocol requirement, belong to the enclosing declaration. The
  // inverses of a protocol's own `Self` come from its inheritance clause.
  auto *genericContext = decl->getAsGenericContext();
  if (genericContext && !isa<ProtocolDecl>(decl)) {
    if (hasOwnDeinitableInverse(
            genericContext->getGenericSignature(),
            decl->getDeclContext()->getGenericSignatureOfContext()))
      return true;
  }

  // An opaque result type that suppresses Deinitable.
  if (auto *value = dyn_cast<ValueDecl>(decl)) {
    if (auto *opaque = value->getOpaqueResultTypeDecl()) {
      if (hasOwnDeinitableInverse(
              opaque->getOpaqueInterfaceGenericSignature(),
              value->getInnermostDeclContext()->getGenericSignatureOfContext()))
        return true;
    }
  }

  // A protocol with an associated type that suppresses Deinitable.
  if (auto *proto = dyn_cast<ProtocolDecl>(decl)) {
    SmallVector<Requirement, 2> reqs;
    SmallVector<InverseRequirement, 2> inverses;
    proto->getRequirementSignature().getRequirementsWithInverses(proto, reqs,
                                                                 inverses);
    auto selfType = proto->getSelfInterfaceType();
    for (auto inverse : inverses) {
      if (inverse.getKind() == InvertibleProtocolKind::Deinitable &&
          !inverse.subject->isEqual(selfType))
        return true;
    }
  }

  return false;
}

static bool usesFeatureDeinitableProtocol(Decl *decl) {
  auto *proto = dyn_cast<ProtocolDecl>(decl);
  if (!proto)
    return suppressesDeinitable(decl);

  if (proto->isSpecificProtocol(KnownProtocolKind::Deinitable))
    return true;

  // The printer never prints Sendable's inverses.
  if (proto->isSpecificProtocol(KnownProtocolKind::Sendable))
    return false;

  if (suppressesDeinitable(proto))
    return true;

  // Copyable inherits Deinitable, and a protocol may suppress it.
  InheritedTypes inherited(proto);
  return llvm::any_of(inherited.getIndices(), [&](unsigned i) {
    auto type = inherited.getResolvedType(i);
    if (!type)
      return false;
    if (auto *inheritedProto = type->getAs<ProtocolType>())
      if (inheritedProto->getDecl()->isSpecificProtocol(
              KnownProtocolKind::Deinitable))
        return true;
    if (auto *pct = type->getCanonicalType()->getAs<ProtocolCompositionType>())
      return pct->getInverses().contains(InvertibleProtocolKind::Deinitable);
    return false;
  });
}

UNINTERESTING_FEATURE(SwiftRuntimeAvailability)
UNINTERESTING_FEATURE(StandaloneSwiftAvailability)

static bool usesFeatureTildeSendable(Decl *decl) {
  auto *TD = dyn_cast<TypeDecl>(decl);
  if (!TD)
    return false;

  return llvm::any_of(
      TD->getInherited().getEntries(), [&decl](const auto &entry) {
        if (!entry.isSuppressed())
          return false;

        auto T = entry.getType();
        if (!T)
          return false;

        auto &C = decl->getASTContext();
        return C.getProtocol(KnownProtocolKind::Sendable) == T->getAnyNominal();
      });
}

static bool usesFeatureReparenting(Decl *decl) {
  auto reparentableProto = [](Type ty) {
    if (!ty)
      return false;

    if (auto protoTy = ty->getAs<ProtocolType>()) {
      if (protoTy->getDecl()->getAttrs().hasAttribute<ReparentableAttr>())
        return true;
    }
    return false;
  };

  // Search the decl or extension for mentions of a reparentable protocol.
  if (isa<ValueDecl>(decl)) {
    if (usesTypeMatching(decl, reparentableProto))
      return true;
  } else if (auto *gc = decl->getAsGenericContext()) {
    bool foundInWhereClause = usesTypeMatching(
        WhereClauseOwner(const_cast<GenericContext *>(gc)), reparentableProto);

    if (foundInWhereClause)
      return true;
  }

  // Check the inheritance clause for mentions of a reparentable protocol.
  InheritedTypes inherited(decl);
  for (auto const &entry : inherited.getEntries()) {
    if (entry.isReparented())
      return true;

    if (Type ty = entry.getType())
      if (ty.findIf(reparentableProto))
        return true;
  }

  // Check if this decl itself is a reparentable protocol (of extension of).
  if (auto ext = dyn_cast<ExtensionDecl>(decl)) {
    if (auto *nominal = ext->getExtendedNominal())
      decl = nominal;
  }

  if (auto proto = dyn_cast<ProtocolDecl>(decl)) {
    if (proto->getAttrs().hasAttribute<ReparentableAttr>())
      return true;
  }

  return false;
}

UNINTERESTING_FEATURE(StrictAccessControl)
UNINTERESTING_FEATURE(BorrowingSequence)

UNINTERESTING_FEATURE(DeriveConformancesViaMacros)

static bool usesFeatureBorrowInout(Decl *decl) {
  auto &ctx = decl->getASTContext();

  if (auto ext = dyn_cast<ExtensionDecl>(decl)) {
    decl = ext->getExtendedNominal();
  }

  return decl == ctx.getRefDecl() || decl == ctx.getMutableRefDecl();
}

UNINTERESTING_FEATURE(BuiltinDereferenceable)

static bool usesFeatureOnceFunctions(Decl *D) {
  auto &ctx = D->getASTContext();
  if (!ctx.LangOpts.hasFeature(Feature::OnceFunctions))
    return false;

  std::function<bool(Type)> hasCalled = [](Type T) {
    if (auto F = dyn_cast<AnyFunctionType>(T.getPointer()))
      return F->hasCalledAtMostOnceSemantics();
    return false;
  };

  if (auto *TA = dyn_cast<TypeAliasDecl>(D)) {
    if (auto type = TA->getUnderlyingType()) {
      return type.findIf(hasCalled);
    }
    return false;
  }

  if (auto *PBD = dyn_cast<PatternBindingDecl>(D)) {
    for (unsigned i = 0, n = PBD->getNumPatternEntries(); i != n; ++i) {
      auto P = PBD->getCheckedPattern(i);
      if (!P)
        continue;

      bool usesCalled = false;
      P->forEachVariable([&usesCalled](auto *V) {
        usesCalled |= usesFeatureOnceFunctions(V);
      });

      if (usesCalled)
        return true;
    }

    return false;
  }

  return usesTypeMatching(D, hasCalled);
}

UNINTERESTING_FEATURE(BuiltinExtendVectorLanes)
UNINTERESTING_FEATURE(BuiltinRelaxedFP)
UNINTERESTING_FEATURE(ModernImportedCArrays)
UNINTERESTING_FEATURE(ModernImportedCArraysOnly)

static bool usesFeatureNondeinitableTypes(Decl *decl) {
  auto &ctx = decl->getASTContext();
  if (!ctx.LangOpts.hasFeature(Feature::NondeinitableTypes))
    return false;

  return suppressesDeinitable(decl);
}

namespace {
/// Determines whether declarations depend on NontransferableTypes, either by
/// naming or suppressing Transferable, or by referring to a declaration that
/// does. Older compilers don't see such declarations at all.
class TransferableUsage {
  llvm::SmallPtrSet<NominalTypeDecl *, 8> visited;

public:
  bool declUses(Decl *decl) {
    // Without the feature, `Transferable` can't be named, and a module that
    // only refers to declarations using it can't be guarded: `$` checks for
    // experimental features fail when the interface is built without them.
    auto &ctx = decl->getASTContext();
    if (!ctx.LangOpts.hasFeature(Feature::NontransferableTypes))
      return false;

    // Opaque type declarations aren't printed; the declaration naming one
    // carries the guard.
    if (isa<OpaqueTypeDecl>(decl))
      return false;

    if (auto *nominal = dyn_cast<NominalTypeDecl>(decl)) {
      if (nominalUses(nominal))
        return true;
    }

    if (auto *ext = dyn_cast<ExtensionDecl>(decl)) {
      if (inheritanceUses(ext))
        return true;
      if (auto *nominal = ext->getExtendedNominal())
        if (nominalUses(nominal))
          return true;
    }

    if (auto *genericContext = decl->getAsGenericContext()) {
      if (signatureUses(genericContext->getGenericSignature()))
        return true;
    }

    if (auto *pbd = dyn_cast<PatternBindingDecl>(decl)) {
      for (unsigned i = 0, n = pbd->getNumPatternEntries(); i != n; ++i) {
        bool uses = false;
        pbd->getPattern(i)->forEachVariable(
            [&](VarDecl *var) { uses |= typeUses(var->getInterfaceType()); });
        if (uses)
          return true;
      }
    }

    if (auto *alias = dyn_cast<TypeAliasDecl>(decl)) {
      if (typeUses(alias->getUnderlyingType()))
        return true;
    }

    if (auto *value = dyn_cast<ValueDecl>(decl)) {
      if (auto type = value->getInterfaceType())
        return typeUses(type);
    }

    return false;
  }

private:
  bool signatureUses(GenericSignature sig) {
    if (!sig)
      return false;

    SmallVector<Requirement, 2> reqs;
    SmallVector<InverseRequirement, 2> inverses;
    sig->getRequirementsWithInverses(reqs, inverses);
    return mentionsTransferable(reqs, inverses) || requirementsUse(reqs);
  }

  bool requirementSignatureUses(ProtocolDecl *proto) {
    SmallVector<Requirement, 2> reqs;
    SmallVector<InverseRequirement, 2> inverses;
    proto->getRequirementSignature().getRequirementsWithInverses(proto, reqs,
                                                                 inverses);
    return mentionsTransferable(reqs, inverses) || requirementsUse(reqs);
  }

  bool requirementsUse(ArrayRef<Requirement> reqs) {
    return llvm::any_of(reqs, [&](const Requirement &req) {
      if (req.getKind() == RequirementKind::Layout)
        return false;
      return typeUses(req.getFirstType()) || typeUses(req.getSecondType());
    });
  }

  /// Whether the inheritance clause names or suppresses Transferable, or
  /// refers to a declaration that uses it.
  bool inheritanceUses(
      llvm::PointerUnion<const TypeDecl *, const ExtensionDecl *> inheritor) {
    InvertibleProtocolSet inverses;
    bool anyObject = false;
    auto found =
        getDirectlyInheritedNominalTypeDecls(inheritor, inverses, anyObject);
    return inverses.contains(InvertibleProtocolKind::Transferable) ||
           llvm::any_of(found, [&](const InheritedNominalEntry &entry) {
             if (auto *proto = dyn_cast<ProtocolDecl>(entry.Item))
               if (isTransferable(proto))
                 return true;
             return nominalUses(entry.Item);
           });
  }

  bool nominalUses(NominalTypeDecl *nominal) {
    // Transferable itself only counts where it's named explicitly, because
    // every type parameter has an implicit requirement to conform to it.
    if (auto *proto = dyn_cast<ProtocolDecl>(nominal)) {
      if (proto->getInvertibleProtocolKind())
        return false;
    }

    // Protocols and generic signatures can refer to each other.
    if (!visited.insert(nominal).second)
      return false;

    if (auto *proto = dyn_cast<ProtocolDecl>(nominal))
      return inheritanceUses(proto) || requirementSignatureUses(proto);

    // This covers ~Transferable, including through a superclass or a
    // conditional conformance, for types from any module.
    if (nominal->canConformTo(InvertibleProtocolKind::Transferable) !=
        TypeDecl::CanBeInvertible::Always)
      return true;

    if (inheritanceUses(nominal) ||
        signatureUses(nominal->getGenericSignature()))
      return true;

    if (auto *classDecl = dyn_cast<ClassDecl>(nominal)) {
      if (auto superclass = classDecl->getSuperclass())
        return typeUses(superclass);
    }

    return false;
  }

  bool typeUses(Type type) {
    return type.findIf([&](Type type) {
      Type constraint;
      if (auto *existential = type->getAs<ExistentialType>())
        constraint = existential->getConstraintType();
      else if (auto *metatype = type->getAs<ExistentialMetatypeType>())
        constraint = metatype->getInstanceType();

      if (constraint) {
        if (auto *protoTy = constraint->getAs<ProtocolType>())
          if (isTransferable(protoTy->getDecl()))
            return true;
        if (auto *composition = constraint->getAs<ProtocolCompositionType>()) {
          if (composition->getInverses().contains(
                  InvertibleProtocolKind::Transferable))
            return true;
          if (llvm::any_of(composition->getMembers(), [](Type member) {
                auto *protoTy = member->getAs<ProtocolType>();
                return protoTy && isTransferable(protoTy->getDecl());
              }))
            return true;
        }
      }

      if (auto *opaque = type->getAs<OpaqueTypeArchetypeType>()) {
        if (signatureUses(
                opaque->getDecl()->getOpaqueInterfaceGenericSignature()))
          return true;
      }

      if (auto *nominal = type->getAnyNominal())
        return nominalUses(nominal);

      if (auto *funcType = type->getAs<AnyFunctionType>())
        return funcType->isNonTransferable();

      return false;
    });
  }

  static bool isTransferable(ProtocolDecl *proto) {
    return proto->isSpecificProtocol(KnownProtocolKind::Transferable);
  }

  static bool mentionsTransferable(ArrayRef<Requirement> reqs,
                                   ArrayRef<InverseRequirement> inverses) {
    return llvm::any_of(reqs,
                        [](const Requirement &req) {
                          return req.getKind() ==
                                     RequirementKind::Conformance &&
                                 isTransferable(req.getProtocolDecl());
                        }) ||
           llvm::any_of(inverses, [](const InverseRequirement &inverse) {
             return inverse.getKind() == InvertibleProtocolKind::Transferable;
           });
  }
};
} // end anonymous namespace

static bool usesFeatureNontransferableTypes(Decl *decl) {
  return TransferableUsage().declUses(decl);
}

static bool usesFeatureTransferableProtocol(Decl *decl) {
  auto *proto = dyn_cast<ProtocolDecl>(decl);
  if (!proto)
    return false;

  // The protocol is synthesized into the stdlib.
  if (proto->isSpecificProtocol(KnownProtocolKind::Transferable))
    return true;

  // Elsewhere, naming or suppressing Transferable requires
  // NontransferableTypes, which guards the declaration without a fallback.
  if (!proto->getParentModule()->isStdlibModule())
    return false;

  // Sendable inherits Transferable, and SendableMetatype suppresses it.
  InheritedTypes inherited(proto);
  return llvm::any_of(inherited.getIndices(), [&](unsigned i) {
    auto type = inherited.getResolvedType(i);
    if (!type)
      return false;
    if (auto *inheritedProto = type->getAs<ProtocolType>())
      if (inheritedProto->getDecl()->isSpecificProtocol(
              KnownProtocolKind::Transferable))
        return true;
    if (auto *pct = type->getCanonicalType()->getAs<ProtocolCompositionType>())
      return pct->getInverses().contains(InvertibleProtocolKind::Transferable);
    return false;
  });
}

// ----------------------------------------------------------------------------
// MARK: - FeatureSet
// ----------------------------------------------------------------------------

void FeatureSet::collectRequiredFeature(Feature feature,
                                        InsertOrRemove operation) {
  required.insertOrRemove(feature, operation == Insert);
}

void FeatureSet::collectSuppressibleFeature(Feature feature,
                                            InsertOrRemove operation) {
  suppressible.insertOrRemove(Feature::getNumFeatures() - size_t(feature),
                              operation == Insert);
}

static bool hasFeatureSuppressionAttribute(Decl *decl, StringRef featureName,
                                           bool inverted) {
  auto attr = decl->getAttrs().getAttribute<AllowFeatureSuppressionAttr>();
  if (!attr)
    return false;

  if (attr->getInverted() != inverted)
    return false;

  for (auto suppressedFeature : attr->getSuppressedFeatures()) {
    if (suppressedFeature.is(featureName))
      return true;
  }

  return false;
}

// These functions are only used when there suppressible language features
// defined, so suppress warnings about them being unused to avoid spam when
// there are none.
#pragma clang diagnostic push
#pragma clang diagnostic ignored "-Wunused"
static bool disallowFeatureSuppression(StringRef featureName, Decl *decl) {
  // Compilers without the Deinitable protocol must not see it at all. Only
  // protocols can be printed without their references to it.
  if (featureName == "DeinitableProtocol") {
    auto *proto = dyn_cast<ProtocolDecl>(decl);
    if (!proto || proto->isSpecificProtocol(KnownProtocolKind::Deinitable))
      return true;
  }

  // Compilers without the Transferable protocol must not see it at all.
  if (featureName == "TransferableProtocol") {
    if (auto *proto = dyn_cast<ProtocolDecl>(decl))
      if (proto->isSpecificProtocol(KnownProtocolKind::Transferable))
        return true;
  }

  return hasFeatureSuppressionAttribute(decl, featureName, true);
}

static bool allowFeatureSuppression(StringRef featureName, Decl *decl) {
  return hasFeatureSuppressionAttribute(decl, featureName, false);
}
#pragma clang diagnostic pop

/// Go through all the features used by the given declaration and
/// either add or remove them to this set.
void FeatureSet::collectFeaturesUsed(Decl *decl, InsertOrRemove operation) {
  // Count feature usage in an ABI decl as feature usage by the API, not itself,
  // since we can't use `#if` inside an @abi attribute.
  Decl *abiDecl = nullptr;
  if (auto abiAttr = getABIAttr(decl)) {
    abiDecl = abiAttr->abiDecl;
  }

#define CHECK(Function) (Function(decl) || (abiDecl && Function(abiDecl)))
#define CHECK_ARG(Function, Arg) (Function(Arg, decl) || (abiDecl && Function(Arg, abiDecl)))

  // Go through each of the features, checking whether the
  // declaration uses that feature.
#define LANGUAGE_FEATURE(FeatureName, SENumber, Description)                   \
  if (CHECK(usesFeature##FeatureName))                                         \
    collectRequiredFeature(Feature::FeatureName, operation);
#define SUPPRESSIBLE_LANGUAGE_FEATURE(FeatureName, SENumber, Description)      \
  if (CHECK(usesFeature##FeatureName)) {                                       \
    if (CHECK_ARG(disallowFeatureSuppression, #FeatureName))                   \
      collectRequiredFeature(Feature::FeatureName, operation);                 \
    else                                                                       \
      collectSuppressibleFeature(Feature::FeatureName, operation);             \
  }
#define CONDITIONALLY_SUPPRESSIBLE_LANGUAGE_FEATURE(FeatureName, SENumber, Description)      \
  if (CHECK(usesFeature##FeatureName)) {                                       \
    if (CHECK_ARG(allowFeatureSuppression, #FeatureName))                      \
      collectSuppressibleFeature(Feature::FeatureName, operation);             \
    else                                                                       \
      collectRequiredFeature(Feature::FeatureName, operation);                 \
  }
#include "swift/Basic/Features.def"
#undef CHECK
#undef CHECK_ARG
}

FeatureSet swift::getUniqueFeaturesUsed(Decl *decl) {
  // Add all the features used by this declaration.
  FeatureSet features;
  features.collectFeaturesUsed(decl, FeatureSet::Insert);

  // Remove all the features used by all enclosing declarations.
  Decl *enclosingDecl = decl;
  while (!features.empty()) {
    // If we were in an @abi attribute, collect from the API counterpart.
    auto abiRole = ABIRoleInfo(enclosingDecl);
    if (!abiRole.providesAPI() && abiRole.getCounterpart())
      enclosingDecl = abiRole.getCounterpart();
    // Find the next outermost enclosing declaration.
    else if (auto accessor = dyn_cast<AccessorDecl>(enclosingDecl))
      enclosingDecl = accessor->getStorage();
    else
      enclosingDecl = enclosingDecl->getDeclContext()->getAsDecl();
    if (!enclosingDecl)
      break;

    features.collectFeaturesUsed(enclosingDecl, FeatureSet::Remove);
  }

  return features;
}
