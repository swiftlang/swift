//===--- TypeCheckDeclObjC.cpp - Type Checking for ObjC Declarations ------===//
//
// This source file is part of the Swift.org open source project
//
// Copyright (c) 2014 - 2025 Apple Inc. and the Swift project authors
// Licensed under Apache License v2.0 with Runtime Library Exception
//
// See https://swift.org/LICENSE.txt for license information
// See https://swift.org/CONTRIBUTORS.txt for the list of Swift project authors
//
//===----------------------------------------------------------------------===//
//
// This file implements semantic analysis for Objective-C-specific
// aspects of declarations.
//
//===----------------------------------------------------------------------===//
#include "TypeCheckAvailability.h"
#include "TypeCheckConcurrency.h"
#include "TypeCheckObjC.h"
#include "TypeCheckProtocol.h"
#include "TypeChecker.h"
#include "swift/AST/ASTContext.h"
#include "swift/AST/ASTPrinter.h"
#include "swift/AST/AvailabilityRestriction.h"
#include "swift/AST/CArrayProjection.h"
#include "swift/AST/Decl.h"
#include "swift/AST/ExistentialLayout.h"
#include "swift/AST/ForeignErrorConvention.h"
#include "swift/AST/ImportCache.h"
#include "swift/AST/ParameterList.h"
#include "swift/AST/PrettyStackTrace.h"
#include "swift/AST/SourceFile.h"
#include "swift/AST/TypeCheckRequests.h"
#include "swift/Basic/Assertions.h"
#include "swift/Basic/StringExtras.h"
#include "swift/ClangImporter/ClangImporter.h"
#include "swift/ClangImporter/ClangImporterRequests.h"
#include "swift/Parse/Lexer.h"

#include "clang/AST/DeclCXX.h"
#include "clang/AST/DeclObjC.h"

using namespace swift;

#pragma mark Determine whether an entity is representable in Objective-C.

DiagnosticBehavior
swift::behaviorLimitForObjCReason(ObjCReason reason, ASTContext &ctx) {
  switch(reason) {
  case ObjCReason::MemberOfObjCImplementationExtension:
    // If they're using the old syntax, soften to a warning.
    if (cast<ObjCImplementationAttr>(reason.getAttr())->isEarlyAdopter())
      return DiagnosticBehavior::Warning;

    LLVM_FALLTHROUGH;

  case ObjCReason::ExplicitlyCDecl:
  case ObjCReason::ExplicitlyCxxDecl:
  case ObjCReason::ExplicitlyUnderscoreCDecl:
  case ObjCReason::ExplicitlyDynamic:
  case ObjCReason::ExplicitlyObjC:
  case ObjCReason::ExplicitlyObjCMembers:
  case ObjCReason::ExplicitlyIBOutlet:
  case ObjCReason::ExplicitlyIBAction:
  case ObjCReason::ExplicitlyIBSegueAction:
  case ObjCReason::ExplicitlyNSManaged:
  case ObjCReason::MemberOfObjCProtocol:
  case ObjCReason::OverridesObjC:
  case ObjCReason::WitnessToObjC:
  case ObjCReason::ImplicitlyObjC:
  case ObjCReason::MemberOfObjCExtension:
    return DiagnosticBehavior::Unspecified;

  case ObjCReason::ExplicitlyIBInspectable:
  case ObjCReason::ExplicitlyGKInspectable:
    return DiagnosticBehavior::Unspecified;

  case ObjCReason::ExplicitlyObjCByAccessNote:
    return ctx.LangOpts.getAccessNoteFailureLimit();

  case ObjCReason::MemberOfObjCSubclass:
  case ObjCReason::MemberOfObjCMembersClass:
  case ObjCReason::ElementOfObjCEnum:
  case ObjCReason::Accessor:
    return DiagnosticBehavior::Ignore;
  }
  llvm_unreachable("unhandled reason");
}

unsigned swift::getObjCDiagnosticAttrKind(ObjCReason reason) {
  switch (reason) {
  case ObjCReason::ExplicitlyCDecl:
  case ObjCReason::ExplicitlyCxxDecl:
  case ObjCReason::ExplicitlyUnderscoreCDecl:
  case ObjCReason::ExplicitlyDynamic:
  case ObjCReason::ExplicitlyObjC:
  case ObjCReason::ExplicitlyObjCMembers:
  case ObjCReason::ExplicitlyIBOutlet:
  case ObjCReason::ExplicitlyIBAction:
  case ObjCReason::ExplicitlyIBSegueAction:
  case ObjCReason::ExplicitlyNSManaged:
  case ObjCReason::MemberOfObjCProtocol:
  case ObjCReason::OverridesObjC:
  case ObjCReason::WitnessToObjC:
  case ObjCReason::ImplicitlyObjC:
  case ObjCReason::ExplicitlyIBInspectable:
  case ObjCReason::ExplicitlyGKInspectable:
  case ObjCReason::MemberOfObjCExtension:
  case ObjCReason::MemberOfObjCImplementationExtension:
  case ObjCReason::ExplicitlyObjCByAccessNote:
    return static_cast<unsigned>(reason);

  case ObjCReason::MemberOfObjCSubclass:
  case ObjCReason::MemberOfObjCMembersClass:
  case ObjCReason::ElementOfObjCEnum:
  case ObjCReason::Accessor:
    // Diagnostics involving these ObjCReasons should always be ignored, so we
    // deliberately return a value which is out of bounds for the `%select` in
    // `OBJC_ATTR_SELECT`.
    return ~static_cast<unsigned>(0);
  }
  llvm_unreachable("unhandled reason");
}

void ObjCReason::describe(const Decl *D) const {
  switch (kind) {
  case ObjCReason::MemberOfObjCProtocol:
    D->diagnose(diag::objc_inferring_on_objc_protocol_member);
    break;

  case ObjCReason::OverridesObjC: {
    auto overridden = cast<ValueDecl>(D)->getOverriddenDecl();
    overridden->diagnose(diag::objc_overriding_objc_decl, overridden);
    break;
  }

  case ObjCReason::WitnessToObjC: {
    auto requirement = getObjCRequirement();
    requirement->diagnose(diag::objc_witness_objc_requirement, requirement,
                          cast<ProtocolDecl>(requirement->getDeclContext()));
    break;
  }

  case ObjCReason::ExplicitlyObjCByAccessNote:
  case ObjCReason::ExplicitlyCDecl:
  case ObjCReason::ExplicitlyCxxDecl:
  case ObjCReason::ExplicitlyUnderscoreCDecl:
  case ObjCReason::ExplicitlyDynamic:
  case ObjCReason::ExplicitlyObjC:
  case ObjCReason::ExplicitlyObjCMembers:
  case ObjCReason::ExplicitlyIBOutlet:
  case ObjCReason::ExplicitlyIBAction:
  case ObjCReason::ExplicitlyIBSegueAction:
  case ObjCReason::ExplicitlyNSManaged:
  case ObjCReason::ImplicitlyObjC:
  case ObjCReason::ExplicitlyIBInspectable:
  case ObjCReason::ExplicitlyGKInspectable:
  case ObjCReason::MemberOfObjCExtension:
  case ObjCReason::MemberOfObjCMembersClass:
  case ObjCReason::MemberOfObjCSubclass:
  case ObjCReason::MemberOfObjCImplementationExtension:
  case ObjCReason::ElementOfObjCEnum:
  case ObjCReason::Accessor:
    // No additional note required.
    break;
  }
}

void ObjCReason::setAttrInvalid() const {
  if (!requiresAttr(kind))
    return;

  if (kind == MemberOfObjCImplementationExtension)
    cast<ObjCImplementationAttr>(getAttr())->setHasInvalidImplicitLangAttrs();
  else
    getAttr()->setInvalid();
}

static void diagnoseTypeNotRepresentableInObjC(const DeclContext *DC,
                                               Type T,
                                               SourceRange TypeRange,
                                               DiagnosticBehavior behavior,
                                               ObjCReason reason) {
  auto &diags = DC->getASTContext().Diags;
  auto language = reason.getForeignLanguage();

  // Special diagnostic for tuples.
  if (T->is<TupleType>()) {
    if (T->isVoid())
      diags.diagnose(TypeRange.Start, diag::not_objc_empty_tuple, language)
          .highlight(TypeRange)
          .limitBehavior(behavior);
    else
      diags.diagnose(TypeRange.Start, diag::not_objc_tuple, language)
          .highlight(TypeRange)
          .limitBehavior(behavior);
    return;
  }

  // Special diagnostic for classes.
  if (auto *CD = T->getClassDecl()) {
    if (language == ForeignLanguage::C) {
      diags.diagnose(TypeRange.Start, diag::cdecl_incompatible_with_classes)
          .highlight(TypeRange)
          .limitBehavior(behavior);
      return;
    }

    if (!CD->isObjC())
      diags.diagnose(TypeRange.Start, diag::not_objc_swift_class)
          .highlight(TypeRange)
          .limitBehavior(behavior);
    return;
  }

  // Special diagnostic for structs.
  if (auto *SD = T->getStructDecl()) {
    if (isa_and_nonnull<clang::CXXRecordDecl>(SD->getClangDecl())) {
      // This can be a non-trivial C++ record.
      diags.diagnose(TypeRange.Start, diag::not_objc_non_trivial_cxx_class,
                     language)
          .highlight(TypeRange)
          .limitBehavior(behavior);
      return;
    }
    diags.diagnose(TypeRange.Start, diag::not_objc_swift_struct,
                   language)
        .highlight(TypeRange)
        .limitBehavior(behavior);
    return;
  }

  // Special diagnostic for non-generic enums.
  if (auto enumTy = T->getAs<EnumType>();
      enumTy && !enumTy->hasGenericArgs()) {
    // New dialog mentioning @c.
    diags.diagnose(TypeRange.Start, diag::not_cdecl_or_objc_swift_enum,
                   language)
        .highlight(TypeRange)
        .limitBehavior(behavior);
    return;
  }

  // Special diagnostic for protocols and protocol compositions.
  if (T->isExistentialType()) {
    // No protocol is representable in C.
    if (language == ForeignLanguage::C) {
      diags.diagnose(TypeRange.Start, diag::cdecl_incompatible_with_protocols)
          .highlight(TypeRange)
          .limitBehavior(behavior);
      return;
    }

    if (T->isAny()) {
      // Any is not @objc.
      diags.diagnose(TypeRange.Start,
                     diag::not_objc_empty_protocol_composition)
          .limitBehavior(behavior);
      return;
    }

    auto layout = T->getExistentialLayout();

    // See if the superclass is not @objc.
    if (auto superclass = layout.explicitSuperclass) {
      if (!superclass->getClassDecl()->isObjC()) {
        diags.diagnose(TypeRange.Start, diag::not_objc_class_constraint,
                       superclass)
            .limitBehavior(behavior);
        return;
      }
    }

    // Find a protocol that is not @objc.
    bool sawErrorProtocol = false;
    for (auto PD : layout.getProtocols()) {
      if (PD->isSpecificProtocol(KnownProtocolKind::Error)) {
        sawErrorProtocol = true;
        break;
      }

      if (!PD->isObjC()) {
        diags.diagnose(TypeRange.Start, diag::not_objc_protocol,
                       PD->getDeclaredInterfaceType())
            .limitBehavior(behavior);
        return;
      }
    }

    if (sawErrorProtocol) {
      diags.diagnose(TypeRange.Start,
                     diag::not_objc_error_protocol_composition)
          .limitBehavior(behavior);
      return;
    }

    return;
  }

  if (T->is<ArchetypeType>() || T->isTypeParameter()) {
    diags.diagnose(TypeRange.Start, diag::not_objc_generic_type_param,
                   language)
        .highlight(TypeRange)
        .limitBehavior(behavior);
    return;
  }

  if (auto fnTy = T->getAs<FunctionType>()) {
    if (fnTy->getExtInfo().isAsync()) {
      diags.diagnose(TypeRange.Start, diag::not_objc_function_type_async,
                     language)
        .highlight(TypeRange)
        .limitBehavior(behavior);
      return;
    }

    if (fnTy->getExtInfo().isThrowing()) {
      diags.diagnose(TypeRange.Start, diag::not_objc_function_type_throwing,
                     language)
        .highlight(TypeRange)
        .limitBehavior(behavior);
      return;
    }

    diags.diagnose(TypeRange.Start, diag::not_objc_function_type_param,
                   language)
      .highlight(TypeRange)
      .limitBehavior(behavior);
    return;
  }
}

static void diagnoseFunctionParamNotRepresentable(
    const AbstractFunctionDecl *AFD, unsigned NumParams,
    unsigned ParamIndex, const ParamDecl *P, ObjCReason Reason) {
  auto behavior = behaviorLimitForObjCReason(Reason, AFD->getASTContext());
  auto language = Reason.getForeignLanguage();

  if (NumParams == 1) {
    softenIfAccessNote(AFD, Reason.getAttr(),
      AFD->diagnose(diag::objc_invalid_on_func_single_param_type,
                    AFD, getObjCDiagnosticAttrKind(Reason),
                    language)
          .limitBehavior(behavior));
  } else {
    softenIfAccessNote(AFD, Reason.getAttr(),
      AFD->diagnose(diag::objc_invalid_on_func_param_type,
                    AFD, ParamIndex + 1, getObjCDiagnosticAttrKind(Reason),
                    language)
          .limitBehavior(behavior));
  }
  SourceRange SR;

  if (P->hasAttachedPropertyWrapper()) {
    auto wrapperTy = P->getPropertyWrapperBackingPropertyType();
    SR = P->getOutermostAttachedPropertyWrapper()->getRange();
    diagnoseTypeNotRepresentableInObjC(AFD, wrapperTy, SR, behavior, Reason);
  } else {
    if (auto typeRepr = P->getTypeRepr())
      SR = typeRepr->getSourceRange();
    diagnoseTypeNotRepresentableInObjC(AFD, P->getTypeInContext(), SR,
                                       behavior, Reason);
  }
  Reason.describe(AFD);
}

static bool isParamListRepresentableInLanguage(const AbstractFunctionDecl *AFD,
                                               const ParameterList *PL,
                                               ObjCReason Reason) {
  // If you change this function, you must add or modify a test in PrintAsClang.
  ASTContext &ctx = AFD->getASTContext();
  auto &diags = ctx.Diags;
  auto behavior = behaviorLimitForObjCReason(Reason, ctx);
  auto language = Reason.getForeignLanguage();
  bool IsObjC = true;
  unsigned NumParams = PL->size();
  for (unsigned ParamIndex = 0; ParamIndex != NumParams; ++ParamIndex) {
    auto param = PL->get(ParamIndex);

    // Swift Varargs are not representable in Objective-C.
    if (param->isVariadic()) {
      softenIfAccessNote(AFD, Reason.getAttr(),
        diags.diagnose(param->getStartLoc(), diag::objc_invalid_on_func_variadic,
                       AFD, getObjCDiagnosticAttrKind(Reason))
          .highlight(param->getSourceRange())
          .limitBehavior(behavior));
      Reason.describe(AFD);

      return false;
    }

    // Swift inout parameters are not representable in Objective-C or C. In
    // C++, an inout parameter is representable as a mutable reference.
    if (param->isInOut() && language != ForeignLanguage::Cxx) {
      softenIfAccessNote(AFD, Reason.getAttr(),
        diags.diagnose(param->getStartLoc(), diag::objc_invalid_on_func_inout,
                       AFD, getObjCDiagnosticAttrKind(Reason),
                       language)
          .highlight(param->getSourceRange())
          .limitBehavior(behavior));
      Reason.describe(AFD);

      return false;
    }

    if (param->getTypeInContext()->hasError())
      return false;

    // A `Ref` of a `MutableCell<T>` or `Cell<T>` spells a reference or
    // `__single` pointer to `T` of the declaration that the function
    // implements.
    Type paramType = param->getTypeInContext();
    bool isConst;
    if (language == ForeignLanguage::Cxx ||
        (language == ForeignLanguage::C && AFD->isObjCImplementation()))
      if (Type referent = importer::getCellReferent(paramType, isConst))
        paramType = referent;

    if (param->hasAttachedPropertyWrapper()) {
      if (param->getPropertyWrapperBackingPropertyType()->isRepresentableIn(
          language,
          const_cast<AbstractFunctionDecl *>(AFD)))
        continue;
    } else if (paramType->isRepresentableIn(
                   language, const_cast<AbstractFunctionDecl *>(AFD))) {
      // Warn about Unicode.Scalar parameters in C/Objective-C-bound decl,
      // which is exposed as 'char32_t' and can hold invalid Unicode values.
      if (param->getTypeInContext()->getCanonicalType()->isUnicodeScalar()) {
        param->diagnose(diag::c_unicode_scalar_param_unsound, param->getName());
        auto note = param->diagnose(diag::c_unicode_scalar_param_unsound_fixit);
        if (auto *typeRepr = param->getTypeRepr())
          note.fixItReplace(typeRepr->getSourceRange(), "UInt32");
      }
      continue;
    }

    // Permit '()' when this method overrides a method with a
    // foreign error convention that replaces NSErrorPointer with ()
    // and this is the replaced parameter.
    AbstractFunctionDecl *overridden = nullptr;
    if (param->getTypeInContext()->isVoid() && AFD->hasThrows() &&
        (overridden = AFD->getOverriddenDecl())) {
      auto foreignError = overridden->getForeignErrorConvention();
      if (foreignError &&
          foreignError->isErrorParameterReplacedWithVoid() &&
          foreignError->getErrorParameterIndex() == ParamIndex) {
        continue;
      }
    }

    IsObjC = false;
    diagnoseFunctionParamNotRepresentable(AFD, NumParams, ParamIndex,
                                          param, Reason);
  }
  return IsObjC;
}

/// Check whether the given declaration contains its own generic parameters,
/// and therefore is not representable in Objective-C.
static bool checkObjCWithGenericParams(const ValueDecl *VD, ObjCReason Reason) {
  auto behavior = behaviorLimitForObjCReason(Reason, VD->getASTContext());

  auto *GC = VD->getAsGenericContext();
  assert(GC);
  if (GC->getGenericParams()) {
    softenIfAccessNote(VD, Reason.getAttr(),
                       VD->diagnose(diag::objc_invalid_with_generic_params, VD,
                                    getObjCDiagnosticAttrKind(Reason))
                           .limitBehavior(behavior));
    Reason.describe(VD);

    return true;
  }

  if (GC->getTrailingWhereClause()) {
    softenIfAccessNote(
        VD, Reason.getAttr(),
        VD->diagnose(diag::objc_invalid_with_generic_requirements, VD,
                     getObjCDiagnosticAttrKind(Reason))
            .limitBehavior(behavior));
    Reason.describe(VD);

    return true;
  }

  return false;
}

/// CF types cannot have @objc methods, because they don't have real class
/// objects.
static bool checkObjCInForeignClassContext(const ValueDecl *VD,
                                           ObjCReason Reason) {
  auto behavior = behaviorLimitForObjCReason(Reason, VD->getASTContext());

  auto type = VD->getDeclContext()->getDeclaredInterfaceType();
  if (!type)
    return false;

  auto clazz = type->getClassDecl();
  if (!clazz)
    return false;

  switch (clazz->getForeignClassKind()) {
  case ClassDecl::ForeignKind::Normal:
    return false;

  case ClassDecl::ForeignKind::CFType:
    VD->diagnose(diag::objc_invalid_on_foreign_class,
                 getObjCDiagnosticAttrKind(Reason))
        .limitBehavior(behavior);
    Reason.describe(VD);
    break;

  case ClassDecl::ForeignKind::RuntimeOnly:
    VD->diagnose(diag::objc_in_objc_runtime_visible, VD,
                 getObjCDiagnosticAttrKind(Reason), clazz)
        .limitBehavior(behavior);
    Reason.describe(VD);
    break;
  }

  return true;
}

/// Whether the given declaration can be exposed as Objective-C.
static bool canExposeActorIsolatedAsObjC(
    const ValueDecl *value, const ActorIsolation &isolation) {
  if (isAccessibleAcrossActors(
          const_cast<ValueDecl *>(value), isolation, value->getDeclContext()))
    return true;

  // An async function can be exposed as Objective-C.
  if (auto func = dyn_cast<AbstractFunctionDecl>( value))
    return func->hasAsync();

  return false;
}

/// Actor-isolated declarations cannot be @objc.
static bool checkObjCActorIsolation(const ValueDecl *VD, ObjCReason Reason) {
  // Check actor isolation.
  switch (auto isolation = getActorIsolation(const_cast<ValueDecl *>(VD))) {
  case ActorIsolation::ActorInstance:
    if (!canExposeActorIsolatedAsObjC(VD, isolation)) {
      // Actor-isolated functions cannot be @objc.
      VD->diagnose(diag::actor_isolated_objc, VD);
      Reason.describe(VD);
      if (auto FD = dyn_cast<FuncDecl>(VD)) {
        addAsyncNotes(const_cast<FuncDecl *>(FD));
      }

      return true;
    }

    // FIXME: Substitution map?
    diagnoseNonSendableTypesInReference(
        /*base=*/nullptr, const_cast<ValueDecl *>(VD), VD->getDeclContext(),
        VD->getLoc(), SendableCheckReason::ObjC);
    return false;

  case ActorIsolation::GlobalActor:
    // FIXME: Consider whether to limit @objc on global-actor-qualified
    // declarations. Perhaps only allow main actor, which we can reflect
    // in the generated header.
    return false;

  case ActorIsolation::Erased:
    llvm_unreachable("decl cannot have dynamic isolation");

  case ActorIsolation::Nonisolated:
  case ActorIsolation::NonisolatedConcurrent:
  case ActorIsolation::NonisolatedNonsending:
  case ActorIsolation::NonisolatedUnsafe:
  case ActorIsolation::Unspecified:
    return false;
  }
  llvm_unreachable("covered switch");
}

static AvailabilityRange getObjCClassStubAvailability(ASTContext &ctx) {
  // FIXME: This should just be ctx.getSwift51Availability(), but that breaks
  // tests on arm64 arches.
  const llvm::Triple &target = ctx.LangOpts.Target;
  if (target.isMacOSX())
    return AvailabilityRange(llvm::VersionTuple(10, 15, 0));
  if (target.isiOS()) // also returns true on tvOS
    return AvailabilityRange(llvm::VersionTuple(13, 0, 0));
  if (target.isWatchOS())
    return AvailabilityRange(llvm::VersionTuple(6, 0, 0));
  if (target.isXROS())
    return AvailabilityRange(llvm::VersionTuple(1, 0, 0));
  if (target.isAppleFirmware())
    return AvailabilityRange(llvm::VersionTuple(1, 0, 0));
  return AvailabilityRange::alwaysAvailable();
}

static bool checkObjCClassStubAvailability(ASTContext &ctx, const Decl *decl) {
  auto stubAvailability = AvailabilityContext::forPlatformRange(
      getObjCClassStubAvailability(ctx), ctx);

  auto deploymentTarget = AvailabilityContext::forDeploymentTarget(ctx);
  if (deploymentTarget.isContainedIn(stubAvailability))
    return true;

  auto declAvailability = AvailabilityContext::forDeclSignature(decl);
  return declAvailability.isContainedIn(stubAvailability);
}

static const ClassDecl *getResilientAncestor(ModuleDecl *mod,
                                             const ClassDecl *classDecl) {
  auto *superclassDecl = classDecl;

  for (;;) {
    if (superclassDecl->hasResilientMetadata(mod,
                                             ResilienceExpansion::Maximal))
      return superclassDecl;

    superclassDecl = superclassDecl->getSuperclassDecl();
  }
}

/// Check whether the given declaration occurs within a constrained
/// extension, or an extension of a generic class, or an
/// extension of an Objective-C runtime visible class, and
/// therefore is not representable in Objective-C.
static bool checkObjCInExtensionContext(const ValueDecl *value,
                                        ObjCReason reason) {
  auto behavior = behaviorLimitForObjCReason(reason, value->getASTContext());
  auto DC = value->getDeclContext();

  if (auto ED = dyn_cast<ExtensionDecl>(DC)) {
    if (ED->getTrailingWhereClause()) {
      softenIfAccessNote(value, reason.getAttr(),
        value->diagnose(diag::objc_in_extension_context)
            .limitBehavior(behavior));
      reason.describe(value);
      return true;
    }

    if (auto classDecl = ED->getSelfClassDecl()) {
      auto *mod = value->getModuleContext();
      auto &ctx = mod->getASTContext();

      if (!checkObjCClassStubAvailability(ctx, value)) {
        if (classDecl->checkAncestry().contains(
              AncestryFlags::ResilientOther) ||
            classDecl->hasResilientMetadata(mod,
                                            ResilienceExpansion::Maximal)) {
          auto stubAvailability = getObjCClassStubAvailability(ctx);
          auto *ancestor = getResilientAncestor(mod, classDecl);
          softenIfAccessNote(value, reason.getAttr(),
                             value
                                 ->diagnose(diag::objc_in_resilient_extension,
                                            value, ancestor,
                                            ctx.getTargetAvailabilityDomain(),
                                            stubAvailability)
                                 .limitBehavior(behavior));
          reason.describe(value);
          return true;
        }
      }

      if (classDecl->isGenericContext()) {
        // We do allow one special case. A @_dynamicReplacement(for:) function.
        // Currently, this is only supported if the replaced decl is from a
        // module compiled with -enable-implicit-dynamic.
        if (value->getDynamicallyReplacedDecl() &&
            value->getDynamicallyReplacedDecl()
                ->getModuleContext()
                ->isImplicitDynamicEnabled())
          return false;
        if (!classDecl->isTypeErasedGenericClass()) {
          softenIfAccessNote(value, reason.getAttr(),
                             value
                                 ->diagnose(diag::objc_in_generic_extension,
                                            classDecl->hasGenericParamList())
                                 .limitBehavior(behavior));
          reason.describe(value);
          return true;
        }
      }
    }
  }

  return false;
}

/// Determines whether the given type is a valid Objective-C class type that
/// can be returned as a result of a throwing function.
static bool isValidObjectiveCErrorResultType(DeclContext *dc, Type type) {
  switch (type->getForeignRepresentableIn(ForeignLanguage::ObjectiveC, dc)
            .first) {
  case ForeignRepresentableKind::Trivial:
  case ForeignRepresentableKind::None:
    // Special case: If the type is Unmanaged<T>, then return true, because
    // Unmanaged<T> can be represented in Objective-C (if T can be).
    if (type->isUnmanaged()) {
      return true;
    }
    return false;

  case ForeignRepresentableKind::Object:
  case ForeignRepresentableKind::Bridged:
  case ForeignRepresentableKind::BridgedError:
  case ForeignRepresentableKind::StaticBridged:
    return true;
  }

  llvm_unreachable("Unhandled ForeignRepresentableKind in switch.");
}

/// Check if \p AFD is a top-level \c @c function that would be valid if
/// switched to \c @objc , and if so, emit a note and fix-it suggesting it.
static void suggestObjCForCFunction(const AbstractFunctionDecl *AFD,
                                    ObjCReason reason) {
  auto &ctx = AFD->getASTContext();
  auto *cdeclAttr = dyn_cast_or_null<CDeclAttr>(reason.getAttr());
  if (reason != ObjCReason::ExplicitlyCDecl || !cdeclAttr ||
      cdeclAttr->Underscored ||
      !AFD->getDeclContext()->isModuleScopeContext() ||
      !ctx.LangOpts.EnableObjCInterop ||
      AFD->getAttrs().hasAttribute<ObjCImplementationAttr>())
    return;

  // Probe ObjC representability without emitting diagnostics.
  DiagnosticTransaction transaction(ctx.Diags);
  auto objcReason = ObjCReason(ObjCReason::ExplicitlyUnderscoreCDecl,
                               cdeclAttr);
  std::optional<ForeignAsyncConvention> asyncConv;
  std::optional<ForeignErrorConvention> errorConv;
  bool validInObjC =
      isRepresentableInLanguage(AFD, objcReason, asyncConv, errorConv);
  transaction.abort();
  if (!validInObjC)
    return;

  // Build the replacement text: @objc or @objc(name).
  std::string replacement;
  if (cdeclAttr->Name.empty())
    replacement = "@objc";
  else
    replacement = ("@objc(" + cdeclAttr->Name + ")").str();
  ctx.Diags.diagnose(cdeclAttr->getLocation(), diag::cdecl_suggest_objc)
      .fixItReplace(cdeclAttr->getRangeWithAt(), replacement);
}

bool swift::isRepresentableInLanguage(
    const AbstractFunctionDecl *AFD, ObjCReason Reason,
    std::optional<ForeignAsyncConvention> &asyncConvention,
    std::optional<ForeignErrorConvention> &errorConvention) {
  if (auto *api = ABIRoleInfo(AFD).getAPICounterpart())
    return isRepresentableInLanguage(api, Reason, asyncConvention,
                                     errorConvention);

  // Clear out the async and error conventions. They will be added later if
  // needed.
  asyncConvention = std::nullopt;
  errorConvention = std::nullopt;

  // If you change this function, you must add or modify a test in PrintAsClang.
  ASTContext &ctx = AFD->getASTContext();
  auto language = Reason.getForeignLanguage();

  DiagnosticStateRAII diagState(ctx.Diags);

  /// Emit general notes for a failure and return \c false . Call this instead
  /// of returning \c false directly.
  auto failure = [&]() -> bool {
    // Must be emitted in the scope of `diagState`.
    suggestObjCForCFunction(AFD, Reason);
    return false;
  };

  if (checkObjCInForeignClassContext(AFD, Reason))
    return failure();
  if (checkObjCWithGenericParams(AFD, Reason))
    return failure();
  // A `@cxx` method whose `self` is a `Ref` of a cell is declared in an
  // extension of `Ref` that binds `Value`.
  bool isConstCell;
  bool hasCellSelf =
      language == ForeignLanguage::Cxx &&
      importer::getCellSelfRecord(AFD->getDeclContext(), isConstCell);
  if (!hasCellSelf && checkObjCInExtensionContext(AFD, Reason))
    return failure();
  if (checkObjCActorIsolation(AFD, Reason))
    return failure();

  auto behavior = behaviorLimitForObjCReason(Reason, ctx);
  // A `@cxx` implementation of a C++ operator may be a Swift operator.
  if (AFD->isOperator() && language != ForeignLanguage::Cxx) {
    AFD->diagnose((isa<ProtocolDecl>(AFD->getDeclContext())
                    ? diag::objc_operator_proto
                    : diag::objc_operator))
        .limitBehavior(behavior);
    return failure();
  }

  if (auto accessor = dyn_cast<AccessorDecl>(AFD)) {
    // Accessors can only be @objc if the storage declaration is.
    // Global computed properties may however @_cdecl their accessors.
    auto storage = accessor->getStorage();
    bool storageIsObjC = storage->isObjC()
        || Reason == ObjCReason::ExplicitlyCDecl
        || Reason == ObjCReason::ExplicitlyUnderscoreCDecl
        || Reason == ObjCReason::WitnessToObjC
        || Reason == ObjCReason::MemberOfObjCProtocol;

    switch (accessor->getAccessorKind()) {
    case AccessorKind::DidSet:
    case AccessorKind::WillSet: {
      // willSet/didSet implementations are never exposed to objc, they are
      // always directly dispatched from the synthesized setter.
      diagnoseAndRemoveAttr(accessor, Reason.getAttr(),
                            diag::objc_observing_accessor, accessor)
          .limitBehavior(behavior);
      Reason.describe(accessor);
      return failure();
    }

    case AccessorKind::Get:
      if (!storageIsObjC) {
        auto error = isa<VarDecl>(storage)
                       ? diag::objc_getter_for_nonobjc_property
                       : diag::objc_getter_for_nonobjc_subscript;

        diagnoseAndRemoveAttr(accessor, Reason.getAttr(), error)
            .limitBehavior(behavior);
        Reason.describe(accessor);
        return failure();
      }
      return true;
    case AccessorKind::DistributedGet:
      return failure();

    case AccessorKind::Set:
      if (!storageIsObjC) {
        auto error = isa<VarDecl>(storage)
                       ? diag::objc_setter_for_nonobjc_property
                       : diag::objc_setter_for_nonobjc_subscript;

        diagnoseAndRemoveAttr(accessor, Reason.getAttr(), error)
            .limitBehavior(behavior);
        Reason.describe(accessor);
        return failure();
      }
      return true;

    case AccessorKind::Address:
    case AccessorKind::MutableAddress:
      diagnoseAndRemoveAttr(accessor, Reason.getAttr(), diag::objc_addressor)
          .limitBehavior(behavior);
      Reason.describe(accessor);
      return failure();
    case AccessorKind::Borrow:
    case AccessorKind::Mutate:
      diagnoseAndRemoveAttr(accessor, Reason.getAttr(),
                            diag::objc_borrow_mutate_accessor)
          .limitBehavior(behavior);
      Reason.describe(accessor);
      return failure();
    case AccessorKind::Read:
    case AccessorKind::YieldingBorrow:
    case AccessorKind::Modify:
    case AccessorKind::YieldingMutate:
      diagnoseAndRemoveAttr(accessor, Reason.getAttr(),
                            diag::objc_coroutine_accessor)
          .limitBehavior(behavior);
      Reason.describe(accessor);
      return failure();

    case AccessorKind::Init:
      diagnoseAndRemoveAttr(accessor, Reason.getAttr(),
                            diag::objc_init_accessor)
          .limitBehavior(behavior);
      Reason.describe(accessor);
      return failure();
    }
    llvm_unreachable("bad kind");
  }

  // A C++ method receives `this` from its caller, so a `@cxx` implementation
  // takes `self` with default ownership: `mutating` for a non-const method
  // and nothing for a const one. A `self` that is a `Ref` of a cell is the
  // `this` pointer, so it is never `mutating`.
  if (language == ForeignLanguage::Cxx) {
    if (auto *FD = dyn_cast<FuncDecl>(AFD); FD && FD->isInstanceMember()) {
      auto selfAccess = FD->getSelfAccessKind();
      bool isConsuming = selfAccess == SelfAccessKind::Consuming ||
                         selfAccess == SelfAccessKind::LegacyConsuming;
      bool isMutatingRef =
          hasCellSelf && selfAccess == SelfAccessKind::Mutating;
      if (isConsuming || selfAccess == SelfAccessKind::Borrowing ||
          isMutatingRef) {
        softenIfAccessNote(AFD, Reason.getAttr(),
                           AFD->diagnose(diag::cxx_self_ownership_unsupported,
                                         AFD, isMutatingRef ? 2 : isConsuming)
                               .limitBehavior(behavior));
        Reason.describe(AFD);
        return failure();
      }
    }
  }

  // As a special case, an initializer with a single, named parameter of type
  // '()' is always representable in Objective-C. This allows us to cope with
  // zero-parameter methods with selectors that are longer than "init". For
  // example, this allows:
  //
  // \code
  // class Foo {
  //   @objc init(malice: ()) { } // selector is "initWithMalice"
  // }
  // \endcode
  bool isSpecialInit = false;
  if (auto init = dyn_cast<ConstructorDecl>(AFD))
    isSpecialInit = init->isObjCZeroParameterWithLongSelector();

  if (!isSpecialInit &&
      !isParamListRepresentableInLanguage(AFD,
                                          AFD->getParameters(),
                                          Reason)) {
    return failure();
  }

  if (auto FD = dyn_cast<FuncDecl>(AFD)) {
    Type ResultType = FD->mapTypeIntoEnvironment(FD->getResultInterfaceType());
    if (!FD->hasAsync() && !ResultType->hasError() && !ResultType->isVoid() &&
        !ResultType->isUninhabitedInDefiningModule() &&
        !ResultType->isRepresentableIn(language, const_cast<FuncDecl *>(FD))) {
      softenIfAccessNote(AFD, Reason.getAttr(),
       AFD->diagnose(diag::objc_invalid_on_func_result_type,
                     FD, getObjCDiagnosticAttrKind(Reason),
                     language)
            .limitBehavior(behavior));
      diagnoseTypeNotRepresentableInObjC(FD, ResultType,
                                         FD->getResultTypeSourceRange(),
                                         behavior, Reason);
      Reason.describe(FD);
      return failure();
    }
  }

  // Check that @objc functions can't have typed throw.
  if (!AFD->getDeclContext()->isInSwiftinterface() && AFD->hasThrows()) {
    Type thrownType = AFD->getThrownInterfaceType();
    // TODO: only `throws(Error)` is allowed.
    // Throwing `any MyError` that confronts `Error` is not implemented yet.
    // Shall we allow `any MyError` in the future, we should check against
    // `isExistentialType` instead, and other type checks will make sure it
    // confrons to `Error`.
    if (thrownType && !thrownType->isErrorExistentialType()) {
      softenIfAccessNote(AFD, Reason.getAttr(),
                         AFD->diagnose(diag::typed_throw_in_objc_forbidden, AFD)
                             .limitBehavior(behavior));
      Reason.describe(AFD);
      return failure();
    }
  }

  if (AFD->hasAsync()) {
    // Asynchronous functions move all of the result value and thrown error
    // information into a completion handler.
    auto FD = dyn_cast<FuncDecl>(AFD);
    if (!FD) {
      softenIfAccessNote(AFD, Reason.getAttr(),
                         AFD->diagnose(diag::not_objc_function_async, AFD)
                             .highlight(AFD->getAsyncLoc())
                             .limitBehavior(behavior));
      Reason.describe(AFD);

      return failure();
    }

    // The completion handler transformation cannot properly represent a
    // dynamic 'Self' type, so disallow @objc for such methods.
    if (FD->getResultInterfaceType()->hasDynamicSelfType()) {
      AFD->diagnose(diag::async_objc_dynamic_self)
          .highlight(AFD->getAsyncLoc())
          .limitBehavior(behavior);
      Reason.describe(AFD);

      return failure();
    }

    // The completion handler parameter always goes at the end.
    unsigned completionHandlerParamIndex = AFD->getParameters()->size();

    // Decompose the return type to form the parameter type of the completion
    // handler.
    SmallVector<AnyFunctionType::Param, 2> completionHandlerParams;
    auto addCompletionHandlerParam = [&](Type type) {
      // For a throwing asynchronous function, make each parameter type optional
      // if that's representable in Objective-C.
      if (AFD->hasThrows() &&
          !type->getOptionalObjectType() &&
          isValidObjectiveCErrorResultType(const_cast<FuncDecl *>(FD), type)) {
        type = OptionalType::get(type);
      }

      completionHandlerParams.push_back(
          AnyFunctionType::Param::bodyAccess(type));

      // Make sure that the parameter type is representable in Objective-C.
      if (!type->isRepresentableIn(language, const_cast<FuncDecl *>(FD))) {
        softenIfAccessNote(AFD, Reason.getAttr(),
          AFD->diagnose(diag::objc_invalid_on_func_result_type,
                        FD, getObjCDiagnosticAttrKind(Reason),
                        language)
              .limitBehavior(behavior));
        diagnoseTypeNotRepresentableInObjC(FD, type,
                                           FD->getResultTypeSourceRange(),
                                           behavior, Reason);
        Reason.describe(FD);

        return true;
      }

      return false;
    };

    // Translate the result type of the function into parameters for the
    // completion handler parameter, exploding one level of tuple if needed.
    Type resultType = FD->mapTypeIntoEnvironment(FD->getResultInterfaceType());
    if (auto tupleType = resultType->getAs<TupleType>()) {
      for (const auto &tupleElt : tupleType->getElements()) {
        if (addCompletionHandlerParam(tupleElt.getType()))
          return failure();
      }
    } else {
      if (addCompletionHandlerParam(resultType))
        return failure();
    }

    // For a throwing asynchronous function, an Error? parameter is added
    // to the completion handler parameter, and will be non-nil to signal
    // a thrown error.
    std::optional<unsigned> completionHandlerErrorParamIndex;
    if (FD->hasThrows()) {
      completionHandlerErrorParamIndex = completionHandlerParams.size();
      auto errorType = ctx.getErrorExistentialType();
      addCompletionHandlerParam(OptionalType::get(errorType));
    }

    Type completionHandlerType = FunctionType::get(
        completionHandlerParams, {}, TupleType::getEmpty(ctx),
        ASTExtInfoBuilder(FunctionTypeRepresentation::Block, false, Type())
            .build());

    // @objcImpl member implementations need to allow a nil completion handler.
    if (AFD->isObjCMemberImplementation())
      completionHandlerType = OptionalType::get(completionHandlerType);

    asyncConvention = ForeignAsyncConvention(
        completionHandlerType->getCanonicalType(), completionHandlerParamIndex,
        completionHandlerErrorParamIndex,
        /* no flag argument */ std::nullopt, false);
  } else if (AFD->hasThrows()) {
    // Synchronous throwing functions must map to a particular error convention.
    DeclContext *dc = const_cast<AbstractFunctionDecl *>(AFD);
    SourceLoc throwsLoc;
    Type resultType;

    const ConstructorDecl *ctor = nullptr;
    if (auto func = dyn_cast<FuncDecl>(AFD)) {
      resultType = func->getResultInterfaceType();
      throwsLoc = func->getThrowsLoc();
    } else {
      ctor = cast<ConstructorDecl>(AFD);
      throwsLoc = ctor->getThrowsLoc();
    }

    ForeignErrorConvention::Kind kind;
    CanType errorResultType;
    Type optOptionalType;
    if (ctor) {
      // Initializers always use the nil result convention.
      kind = ForeignErrorConvention::NilResult;

      // Only non-failing initializers can throw.
      if (ctor->isFailable()) {
        softenIfAccessNote(AFD, Reason.getAttr(),
          AFD->diagnose(diag::objc_invalid_on_failing_init,
                        getObjCDiagnosticAttrKind(Reason))
            .highlight(throwsLoc)
            .limitBehavior(behavior));
        Reason.describe(AFD);

        return failure();
      }
    } else if (resultType->isVoid()) {
      // Functions that return nothing (void) can be throwing; they indicate
      // failure with a 'false' result.
      kind = ForeignErrorConvention::ZeroResult;
      NominalTypeDecl *boolDecl = ctx.getObjCBoolDecl();
      // On Linux, we might still run @objc tests even though there's
      // no ObjectiveC Foundation, so use Swift.Bool instead of crapping
      // out.
      if (boolDecl == nullptr)
        boolDecl = ctx.getBoolDecl();

      if (boolDecl == nullptr) {
        AFD->diagnose(diag::broken_stdlib_type, "Bool");
        return failure();
      }

      errorResultType = boolDecl->getDeclaredInterfaceType()->getCanonicalType();
    } else if (!resultType->getOptionalObjectType() &&
               isValidObjectiveCErrorResultType(dc, resultType)) {
      // Functions that return a (non-optional) type bridged to Objective-C
      // can be throwing; they indicate failure with a nil result.
      kind = ForeignErrorConvention::NilResult;
    } else if ((optOptionalType = resultType->getOptionalObjectType()) &&
               isValidObjectiveCErrorResultType(dc, optOptionalType)) {
      // Cannot return an optional bridged type, because 'nil' is reserved
      // to indicate failure. Call this out in a separate diagnostic.
      softenIfAccessNote(AFD, Reason.getAttr(),
        AFD->diagnose(diag::objc_invalid_on_throwing_optional_result,
                      getObjCDiagnosticAttrKind(Reason),
                      resultType)
          .highlight(throwsLoc)
          .limitBehavior(behavior));
      Reason.describe(AFD);
      return failure();
    } else {
      // Other result types are not permitted.
      softenIfAccessNote(AFD, Reason.getAttr(),
        AFD->diagnose(diag::objc_invalid_on_throwing_result,
                      getObjCDiagnosticAttrKind(Reason), resultType)
          .highlight(throwsLoc)
          .limitBehavior(behavior));
      Reason.describe(AFD);
      return failure();
    }

    // The error type is always 'AutoreleasingUnsafeMutablePointer<NSError?>?'.
    auto nsErrorTy = ctx.getNSErrorType();
    Type errorParameterType;
    if (nsErrorTy) {
      errorParameterType = OptionalType::get(nsErrorTy);
      errorParameterType
        = NominalType::get(
            ctx.getAutoreleasingUnsafeMutablePointerDecl(),
            nullptr,
            errorParameterType, ctx);
      errorParameterType = OptionalType::get(errorParameterType);
    }

    // Determine the parameter index at which the error will go.
    std::optional<unsigned> errorParameterIndex;

    // If there is an explicit @objc attribute with a name, look for
    // the "error" selector piece.
    if (auto objc = AFD->getAttrs().getAttribute<ObjCAttr>()) {
      if (auto objcName = objc->getName()) {
        auto selectorPieces = objcName->getSelectorPieces();
        for (unsigned i = selectorPieces.size(); i > 0; --i) {
          // If the selector piece is "error", this is the location of
          // the error parameter.
          auto piece = selectorPieces[i-1];
          if (piece == ctx.Id_error) {
            errorParameterIndex = i - 1;
            break;
          }

          // If the first selector piece ends with "Error", it's here.
          if (i == 1 && camel_case::getLastWord(piece.str()) == "Error") {
            errorParameterIndex = i - 1;
            break;
          }
        }
      }
    }

    // If the selector did not provide an index for the error, find
    // the last parameter that is not a trailing closure.
    if (!errorParameterIndex) {
      auto *paramList = AFD->getParameters();
      errorParameterIndex = paramList->size();

      // Note: the errorParameterIndex is actually a SIL function
      // parameter index, which means tuples are exploded. Normally
      // tuple types cannot be bridged to Objective-C, except for
      // one special case -- a constructor with a single named parameter
      // 'foo' of tuple type becomes a zero-argument selector named
      // 'initFoo'.
      if (auto *CD = dyn_cast<ConstructorDecl>(AFD))
        if (CD->isObjCZeroParameterWithLongSelector())
          --errorParameterIndex.value();

      while (errorParameterIndex > 0) {
        // Skip over trailing closures.
        auto type =
            paramList->get(errorParameterIndex.value() - 1)->getTypeInContext();

        // It can't be a trailing closure unless it has a specific form.
        // Only consider the rvalue type.
        type = type->getRValueType();

        // Look through one level of optionality.
        if (auto objectType = type->getOptionalObjectType())
          type = objectType;

        // Is it a function type?
        if (!type->is<AnyFunctionType>()) break;
        --errorParameterIndex.value();
      }
    }

    // Form the error convention.
    CanType canErrorParameterType;
    if (errorParameterType)
      canErrorParameterType = errorParameterType->getCanonicalType();
    switch (kind) {
    case ForeignErrorConvention::ZeroResult:
      errorConvention = ForeignErrorConvention::getZeroResult(
                          errorParameterIndex.value(),
                          ForeignErrorConvention::IsNotOwned,
                          ForeignErrorConvention::IsNotReplaced,
                          canErrorParameterType,
                          errorResultType);
      break;

    case ForeignErrorConvention::NonZeroResult:
      errorConvention = ForeignErrorConvention::getNonZeroResult(
                          errorParameterIndex.value(),
                          ForeignErrorConvention::IsNotOwned,
                          ForeignErrorConvention::IsNotReplaced,
                          canErrorParameterType,
                          errorResultType);
      break;

    case ForeignErrorConvention::ZeroPreservedResult:
      errorConvention = ForeignErrorConvention::getZeroPreservedResult(
                          errorParameterIndex.value(),
                          ForeignErrorConvention::IsNotOwned,
                          ForeignErrorConvention::IsNotReplaced,
                          canErrorParameterType);
      break;

    case ForeignErrorConvention::NilResult:
      errorConvention = ForeignErrorConvention::getNilResult(
                          errorParameterIndex.value(),
                          ForeignErrorConvention::IsNotOwned,
                          ForeignErrorConvention::IsNotReplaced,
                          canErrorParameterType);
      break;

    case ForeignErrorConvention::NonNilError:
      errorConvention = ForeignErrorConvention::getNilResult(
                          errorParameterIndex.value(),
                          ForeignErrorConvention::IsNotOwned,
                          ForeignErrorConvention::IsNotReplaced,
                          canErrorParameterType);
      break;
    }
  }

  return true;
}

/// Check whether the given declaration lacks an Objective-C-representable
/// accessor -- Objective-C reaches storage through a getter, and a setter when
/// it is mutable, so storage read through a 'borrow'/'yielding borrow' accessor
/// (which has no getter) or written only through a 'mutate' accessor (which has
/// no setter) has no Objective-C entry point and is not representable.
/// ('_read'/'_modify' and 'yielding mutate' synthesize an ordinary
/// getter/setter, and '@_borrowed' keeps its explicit getter, so those remain
/// representable.)  Note: a missing getter always comes from a 'borrow'/
/// 'yielding borrow' accessor (the only no-setter case, 'mutate', requires a
/// 'borrow'), so the diagnostic names those; revisit its wording if another
/// non-representable accessor is ever added.
static bool
checkObjCWithNoRepresentableAccessor(const AbstractStorageDecl *storage,
                                     ObjCReason Reason) {
  bool hasGetter = storage->requiresOpaqueGetter() ||
                   storage->getParsedAccessor(AccessorKind::Get);
  bool hasSetterIfNeeded = !storage->supportsMutation() ||
                           storage->requiresOpaqueSetter() ||
                           storage->getParsedAccessor(AccessorKind::Set);
  if (hasGetter && hasSetterIfNeeded)
    return false;

  auto behavior = behaviorLimitForObjCReason(Reason, storage->getASTContext());
  softenIfAccessNote(storage, Reason.getAttr(),
                     storage->diagnose(diag::objc_borrowing_accessor)
                         .limitBehavior(behavior));
  Reason.describe(storage);
  return true;
}

bool swift::isRepresentableInObjC(const VarDecl *VD, ObjCReason Reason) {
  // If you change this function, you must add or modify a test in PrintAsClang.
  
  if (VD->isInvalid())
    return false;

  if (auto *api = ABIRoleInfo(VD).getAPICounterpart())
    return isRepresentableInObjC(api, Reason);

  Type T = VD->getDeclContext()->mapTypeIntoEnvironment(VD->getInterfaceType());
  if (auto *RST = T->getAs<ReferenceStorageType>()) {
    // In-memory layout of @weak and @unowned does not correspond to anything
    // in Objective-C, but this does not really matter here, since Objective-C
    // uses getters and setters to operate on the property.
    // Because of this, look through @weak and @unowned.
    T = RST->getReferentType();
  }
  ASTContext &ctx = VD->getASTContext();
  DiagnosticStateRAII diagState(ctx.Diags);

  bool Result = T->isRepresentableIn(ForeignLanguage::ObjectiveC,
                                     VD->getDeclContext());

  if (Result && checkObjCInExtensionContext(VD, Reason))
    return false;

  if (checkObjCInForeignClassContext(VD, Reason))
    return false;
  if (checkObjCActorIsolation(VD, Reason))
    return false;

  auto behavior = behaviorLimitForObjCReason(Reason, ctx);

  // effectful computed properties cannot be represented, and its an error
  // to mark them as @objc
  if (VD->getEffectfulGetAccessor()) {
    softenIfAccessNote(VD, Reason.getAttr(),
                       VD->diagnose(diag::effectful_not_representable_objc, VD)
                           .limitBehavior(behavior));
    Reason.describe(VD);
    return false;
  }

  if (checkObjCWithNoRepresentableAccessor(VD, Reason))
    return false;

  if (!Result) {
    SourceRange TypeRange = VD->getTypeSourceRangeForDiagnostics();
    // TypeRange can be invalid; e.g. '@objc let foo = SwiftType()'
    if (TypeRange.isInvalid())
      TypeRange = VD->getNameLoc();

    softenIfAccessNote(VD, Reason.getAttr(),
      VD->diagnose(diag::objc_invalid_on_var, getObjCDiagnosticAttrKind(Reason))
          .highlight(TypeRange)
          .limitBehavior(behavior));
    diagnoseTypeNotRepresentableInObjC(VD->getDeclContext(),
                                       VD->getInterfaceType(),
                                       TypeRange, behavior, Reason);
    Reason.describe(VD);
  }

  return Result;
}

bool swift::isRepresentableInObjC(const SubscriptDecl *SD, ObjCReason Reason) {
  // If you change this function, you must add or modify a test in PrintAsClang.
  if (auto *api = ABIRoleInfo(SD).getAPICounterpart())
    return isRepresentableInObjC(api, Reason);

  ASTContext &ctx = SD->getASTContext();
  DiagnosticStateRAII diagState(ctx.Diags);
  auto behavior = behaviorLimitForObjCReason(Reason, ctx);

  if (checkObjCInForeignClassContext(SD, Reason))
    return false;
  if (checkObjCWithGenericParams(SD, Reason))
    return false;
  if (checkObjCActorIsolation(SD, Reason))
    return false;

  // effectful subscripts cannot be represented, and its an error
  // to mark them as @objc
  if (SD->getEffectfulGetAccessor()) {
    softenIfAccessNote(SD, Reason.getAttr(),
                       SD->diagnose(diag::effectful_not_representable_objc, SD)
                           .limitBehavior(behavior));
    Reason.describe(SD);
    return false;
  }

  if (checkObjCWithNoRepresentableAccessor(SD, Reason))
    return false;

  // ObjC doesn't support class subscripts.
  if (!SD->isInstanceMember()) {
    softenIfAccessNote(
        SD, Reason.getAttr(),
        SD->diagnose(diag::objc_invalid_on_static_subscript, SD, Reason)
            .limitBehavior(behavior));
    Reason.describe(SD);
    Reason.setAttrInvalid();
    return true;
  }

  // Figure out the type of the indices.
  auto SubscriptType = SD->getInterfaceType()->getAs<AnyFunctionType>();
  if (!SubscriptType)
    return false;

  if (SubscriptType->getParams().size() != 1)
    return false;

  auto IndexParam = SubscriptType->getParams()[0];

  // Swift inout parameters are not representable in Objective-C.
  if (IndexParam.isInOut()) {
    auto *indexDecl = SD->getIndices()->get(0);
    softenIfAccessNote(
        SD, Reason.getAttr(),
        SD->diagnose(diag::objc_invalid_on_func_inout, SD,
                     getObjCDiagnosticAttrKind(Reason),
                     ForeignLanguage::ObjectiveC)
            .highlight(indexDecl->getSourceRange())
            .limitBehavior(behavior));
    Reason.describe(SD);
    return false;
  }

  Type IndexType = SubscriptType->getParams()[0].getParameterType();
  if (IndexType->hasError())
    return false;

  bool IndexResult =
    IndexType->isRepresentableIn(ForeignLanguage::ObjectiveC,
                                 SD->getDeclContext());

  Type ElementType = SD->getElementInterfaceType();
  bool ElementResult = ElementType->isRepresentableIn(
        ForeignLanguage::ObjectiveC, SD->getDeclContext());
  bool Result = IndexResult && ElementResult;

  if (Result && checkObjCInExtensionContext(SD, Reason))
    return false;

  if (!Result) {
    SourceRange TypeRange;
    if (!IndexResult)
      TypeRange = SD->getIndices()->getSourceRange();
    else
      TypeRange = SD->getElementTypeSourceRange();
    softenIfAccessNote(SD, Reason.getAttr(),
      SD->diagnose(diag::objc_invalid_on_subscript,
                   getObjCDiagnosticAttrKind(Reason))
        .highlight(TypeRange)
        .limitBehavior(behavior));

    diagnoseTypeNotRepresentableInObjC(SD->getDeclContext(),
                                       !IndexResult ? IndexType
                                                    : ElementType,
                                       TypeRange, behavior, Reason);
    Reason.describe(SD);
  }

  return Result;
}

bool swift::canBeRepresentedInObjC(const ValueDecl *decl) {
  ASTContext &ctx = decl->getASTContext();
  if (!ctx.LangOpts.EnableObjCInterop)
    return false;

  if (auto func = dyn_cast<AbstractFunctionDecl>(decl)) {
    std::optional<ForeignAsyncConvention> asyncConvention;
    std::optional<ForeignErrorConvention> errorConvention;
    return isRepresentableInLanguage(func,
                                     ObjCReason::MemberOfObjCMembersClass,
                                     asyncConvention, errorConvention);
  }

  if (auto var = dyn_cast<VarDecl>(decl))
    return isRepresentableInObjC(var, ObjCReason::MemberOfObjCMembersClass);

  if (auto subscript = dyn_cast<SubscriptDecl>(decl))
    return isRepresentableInObjC(subscript,
                                 ObjCReason::MemberOfObjCMembersClass);

  return false;
}

#pragma mark "@objc declaration handling"

enum class ObjCExtensionKind : uint8_t {
  /// Not an @objc extension of any kind.
  None,
  /// This should be treated as an @objc @implementation extension.
  ImplementationExtension,
  /// This should be treated as an ordinary @objc extension.
  NormalExtension,
};

static ObjCExtensionKind
classifyObjCExtensionContext(const ValueDecl *VD, bool isEarlyAdopter) {
  auto ext = dyn_cast<ExtensionDecl>(VD->getDeclContext());
  if (!ext || !ext->getSelfClassDecl())
    return ObjCExtensionKind::None;

  auto objCAttr = ext->getAttrs().getAttribute<ObjCAttr>();
  if (!objCAttr)
    return ObjCExtensionKind::None;

  if (ext->isObjCImplementation()) {
    // Only apply objcImpl-specific logic at this point in the algorithm if the
    // user wrote the new syntax.
    if (!isEarlyAdopter)
      return ObjCExtensionKind::ImplementationExtension;

    // Here's the tricky case: If the `@objc` attribute is implicit, then it was
    // added by the parser when it saw the early adopter syntax, so we should
    // pretend it isn't there!
    if (objCAttr->isImplicit())
      return ObjCExtensionKind::None;
  }

  return ObjCExtensionKind::NormalExtension;
}

/// Whether this declaration is a member of a class with the `@objcMembers`
/// attribute.
static bool isMemberOfObjCMembersClass(const ValueDecl *VD) {
  auto classDecl = VD->getDeclContext()->getSelfClassDecl();
  if (!classDecl) return false;

  return classDecl->checkAncestry(AncestryFlags::ObjCMembers);
}

ObjCReason swift::objCReasonForObjCAttr(const ObjCAttr *attr) {
  if (attr->getAddedByAccessNote())
    return ObjCReason(ObjCReason::ExplicitlyObjCByAccessNote, attr);

  return ObjCReason(ObjCReason::ExplicitlyObjC, attr);
}

// A class is @objc if it does not have generic ancestry, and it either has
// an explicit @objc attribute, or its superclass is @objc.
static std::optional<ObjCReason> shouldMarkClassAsObjC(const ClassDecl *CD) {
  ASTContext &ctx = CD->getASTContext();
  auto ancestry = CD->checkAncestry();

  if (auto attr = CD->getAttrs().getAttribute<ObjCAttr>()) {
    auto reason = objCReasonForObjCAttr(attr);
    auto behavior = behaviorLimitForObjCReason(reason, ctx);

    if (ancestry.contains(AncestryFlags::Generic)) {
      if (attr->hasName() && !CD->isGenericContext()) {
        // @objc with a name on a non-generic subclass of a generic class is
        // just controlling the runtime name. Don't diagnose this case.
        const_cast<ClassDecl *>(CD)->addAttribute(
            new (ctx) ObjCRuntimeNameAttr(*attr));
        return std::nullopt;
      }

      swift::diagnoseAndRemoveAttr(CD, attr, diag::objc_for_generic_class)
        .limitBehavior(behavior);
      reason.describe(CD);
    }

    // If the class has resilient ancestry, @objc just controls the runtime
    // name unless all targets where the class is available support
    // class stubs.
    if (ancestry.contains(AncestryFlags::ResilientOther) &&
        !checkObjCClassStubAvailability(ctx, CD)) {
      if (attr->hasName()) {
        const_cast<ClassDecl *>(CD)->addAttribute(
            new (ctx) ObjCRuntimeNameAttr(*attr));
        return std::nullopt;
      }

      auto stubAvailability = getObjCClassStubAvailability(ctx);
      auto *ancestor = getResilientAncestor(CD->getParentModule(), CD);
      swift::diagnoseAndRemoveAttr(
          CD, attr, diag::objc_for_resilient_class, ancestor->getName(),
          ctx.getTargetAvailabilityDomain(), stubAvailability)
          .limitBehavior(behavior);
      reason.describe(CD);
    }

    // Only allow actors and ObjC-rooted classes to be @objc.
    // (Leave a hole for test cases.)
    if (ancestry.contains(AncestryFlags::ObjC) &&
        !ancestry.contains(AncestryFlags::ClangImported) &&
        !CD->isActor()) {
      if (ctx.LangOpts.EnableObjCAttrRequiresFoundation) {
        swift::diagnoseAndRemoveAttr(CD, attr,
                                     diag::invalid_objc_swift_rooted_class)
          .limitBehavior(behavior);
        reason.describe(CD);
        // If the user has not spelled out a superclass, offer to insert
        // 'NSObject'. We could also offer to replace the existing superclass,
        // but that's a touch aggressive.
         if (CD->getInherited().empty()) {
           auto nameEndLoc = Lexer::getLocForEndOfToken(ctx.SourceMgr,
                                                        CD->getNameLoc());
           CD->diagnose(diag::invalid_objc_swift_root_class_insert_nsobject)
             .fixItInsert(nameEndLoc, ": NSObject")
             .limitBehavior(behavior);
         } else if (CD->getSuperclass().isNull()) {
           CD->diagnose(diag::invalid_objc_swift_root_class_insert_nsobject)
               .fixItInsert(CD->getInherited().getEntry(0).getLoc(),
                            "NSObject, ")
               .limitBehavior(behavior);
         }
      }

      if (!ctx.LangOpts.EnableObjCInterop) {
        swift::diagnoseAndRemoveAttr(CD, attr, diag::objc_interop_disabled)
          .limitBehavior(behavior);
        reason.describe(CD);
      }
    }

    return reason;
  }

  if (ancestry.contains(AncestryFlags::ObjC)) {
    if (ancestry.contains(AncestryFlags::Generic)) {
      return std::nullopt;
    }

    if (ancestry.contains(AncestryFlags::ResilientOther) &&
        !checkObjCClassStubAvailability(ctx, CD)) {
      return std::nullopt;
    }

    return ObjCReason(ObjCReason::ImplicitlyObjC);
  }

  return std::nullopt;
}

/// Figure out if a declaration should be exported to Objective-C.
static std::optional<ObjCReason>
shouldMarkAsObjC(const ValueDecl *VD, bool allowImplicit,
                 ObjCImplementationAttr *implAttr, bool isImplEarlyAdopter) {
  // If Objective-C interoperability is disabled, nothing gets marked as @objc.
  if (!VD->getASTContext().LangOpts.EnableObjCInterop)
    return std::nullopt;

  if (auto classDecl = dyn_cast<ClassDecl>(VD)) {
    return shouldMarkClassAsObjC(classDecl);
  }

  // Infer @objc for @_dynamicReplacement(for:) when replaced decl is @objc.
  if (isa<AbstractFunctionDecl>(VD) || isa<AbstractStorageDecl>(VD))
    if (VD->getAttrs().hasAttribute<DynamicReplacementAttr>()) {
      if (auto *replaced = VD->getDynamicallyReplacedDecl()) {
        if (replaced->isObjC())
          return ObjCReason(ObjCReason::ImplicitlyObjC);
      }
    }

  // Destructors are always @objc, with -dealloc as their entry point.
  if (isa<DestructorDecl>(VD))
    return ObjCReason(ObjCReason::ImplicitlyObjC);

  ProtocolDecl *protocolContext =
      dyn_cast<ProtocolDecl>(VD->getDeclContext());
  bool isMemberOfObjCProtocol =
      protocolContext && protocolContext->isObjC();

  // Local function to determine whether we can implicitly infer @objc.
  auto canInferImplicitObjC = [&](bool allowAnyAccess) {
    if (VD->isInvalid())
      return false;
    if (VD->isOperator())
      return false;

    // Implicitly generated declarations are not @objc, except for constructors.
    if (!allowImplicit && VD->isImplicit())
      return false;

    if (!allowAnyAccess && VD->getFormalAccess() <= AccessLevel::FilePrivate)
      return false;

    if (auto accessor = dyn_cast<AccessorDecl>(VD)) {
      switch (accessor->getAccessorKind()) {
      case AccessorKind::DidSet:
      case AccessorKind::Modify:
      case AccessorKind::YieldingMutate:
      case AccessorKind::Read:
      case AccessorKind::YieldingBorrow:
      case AccessorKind::WillSet:
      case AccessorKind::Init:
      case AccessorKind::DistributedGet:
      case AccessorKind::Borrow:
      case AccessorKind::Mutate:
        return false;

      case AccessorKind::MutableAddress:
      case AccessorKind::Address:
      case AccessorKind::Get:
      case AccessorKind::Set:
        break;
      }
    }
    return true;
  };

  // explicitly declared @objc.
  if (auto attr = VD->getAttrs().getAttribute<ObjCAttr>())
    return objCReasonForObjCAttr(attr);
  // Getter or setter for an @objc property or subscript.
  if (auto accessor = dyn_cast<AccessorDecl>(VD)) {
    if (accessor->getAccessorKind() == AccessorKind::Get ||
        accessor->getAccessorKind() == AccessorKind::Set) {
      if (accessor->getStorage()->isObjC())
        return ObjCReason(ObjCReason::Accessor);

      return std::nullopt;
    }
  }
  // @IBOutlet, @IBAction, @IBSegueAction, @NSManaged, and @GKInspectable imply
  // @objc.
  //
  // @IBInspectable and @GKInspectable imply @objc quietly in Swift 3
  // (where they warn on failure) and loudly in Swift 4 (error on failure).
  if (auto attr = VD->getAttrs().getAttribute<IBOutletAttr>())
    return ObjCReason(ObjCReason::ExplicitlyIBOutlet, attr);
  if (auto attr = VD->getAttrs().getAttribute<IBActionAttr>())
    return ObjCReason(ObjCReason::ExplicitlyIBAction, attr);
  if (auto attr = VD->getAttrs().getAttribute<IBSegueActionAttr>())
    return ObjCReason(ObjCReason::ExplicitlyIBSegueAction, attr);
  if (auto attr = VD->getAttrs().getAttribute<IBInspectableAttr>())
    return ObjCReason(ObjCReason::ExplicitlyIBInspectable, attr);
  if (auto attr = VD->getAttrs().getAttribute<GKInspectableAttr>())
    return ObjCReason(ObjCReason::ExplicitlyGKInspectable, attr);
  if (auto attr = VD->getAttrs().getAttribute<NSManagedAttr>()) {
    // Make sure the implicit DynamicAttr gets added before we potentially
    // disable this attribute.
    (void) VD->isDynamic();
    return ObjCReason(ObjCReason::ExplicitlyNSManaged, attr);
  }
  // A member of an @objc protocol is implicitly @objc.
  if (isMemberOfObjCProtocol) {
    if (!VD->isProtocolRequirement())
      return std::nullopt;
    return ObjCReason(ObjCReason::MemberOfObjCProtocol);
  }

  // Emulating old logic:
  // A member implementation of an @objcImplementation extension is @objc...
  // for early adopters only. (There's new logic for non-early adopters below.)
  if (isImplEarlyAdopter && VD->isObjCMemberImplementation())
    return ObjCReason(ObjCReason::MemberOfObjCImplementationExtension,
                      implAttr);

  // A @nonobjc is not @objc, even if it is an override of an @objc, so check
  // for @nonobjc first.
  if (VD->getAttrs().hasAttribute<NonObjCAttr>() ||
      (isa<ExtensionDecl>(VD->getDeclContext()) &&
       cast<ExtensionDecl>(VD->getDeclContext())->getAttrs()
        .hasAttribute<NonObjCAttr>()))
    return std::nullopt;

  // Handle @objc extensions of various sorts.
  // The `ImplementationExtension` case is only taken if we are *not* an early
  // adopter, though which of the other two it will take instead is complicated.
  switch (classifyObjCExtensionContext(VD, isImplEarlyAdopter)) {
  case ObjCExtensionKind::None:
    break;

  case ObjCExtensionKind::ImplementationExtension:
    // A non-`final` member of an @objc @implementation extension is @objc
    // with a special reason.
    if (!VD->isFinal() && canInferImplicitObjC(/*allowAnyAccess*/true)) {
      if (!isImplEarlyAdopter)
        return ObjCReason(ObjCReason::MemberOfObjCImplementationExtension,
                          implAttr);
    }
    break;

  case ObjCExtensionKind::NormalExtension:
    if (canInferImplicitObjC(/*allowAnyAccess*/true))
      return ObjCReason(ObjCReason::MemberOfObjCExtension);
    break;
  }

  if (isMemberOfObjCMembersClass(VD) &&
      canInferImplicitObjC(/*allowAnyAccess*/false))
    return ObjCReason(ObjCReason::MemberOfObjCMembersClass);

  // An override of an @objc declaration is implicitly @objc.
  if (VD->getOverriddenDecl() && VD->getOverriddenDecl()->isObjC())
    return ObjCReason(ObjCReason::OverridesObjC);
  // A witness to an @objc protocol requirement is implicitly @objc.
  if (VD->getDeclContext()->getSelfClassDecl()) {
    auto requirements =
      findWitnessedObjCRequirements(VD, /*anySingleRequirement=*/true);
    if (!requirements.empty())
      return ObjCReason::witnessToObjC(requirements.front());
  }

  return std::nullopt;
}

static std::optional<ObjCReason> shouldMarkAsObjC(const ValueDecl *VD,
                                                  bool allowImplicit) {
  // The real logic is in the four-argument version above. This wrapper just
  // detects future `@objc @implementation` behavior changes and warns about
  // them.

  ObjCImplementationAttr *implAttr = nullptr;
  if (auto ctxDecl = VD->getDeclContext()->getAsDecl())
    implAttr = ctxDecl->getAttrs().getAttribute<ObjCImplementationAttr>(
                                                 /*AllowInvalid=*/true);

  bool isEarlyAdopter = implAttr ? implAttr->isEarlyAdopter() : false;

  auto currentlyObjC = shouldMarkAsObjC(VD, allowImplicit,
                                        implAttr, isEarlyAdopter);

  // If we weren't an early adopter, there's no differences to detect.
  if (!isEarlyAdopter)
    return currentlyObjC;

  // Re-run the logic, but with the early adopter flag forced to `false`.
  auto eventuallyObjC = shouldMarkAsObjC(VD, allowImplicit,
                                         implAttr, /*isEarlyAdopter=*/false);

  // Would that have behaved differently? If so, warn about it so the developer
  // knows they should update their code.
  if (currentlyObjC.has_value() == eventuallyObjC.has_value())
    return currentlyObjC;

  bool suggestFinal = !isa<ConstructorDecl>(VD);

  if (eventuallyObjC.has_value()) {
    ASSERT(!currentlyObjC.has_value());

    VD->diagnose(diag::objc_implementation_will_become_objc, VD, suggestFinal)
      .fixItInsert(VD->getAttributeInsertionLoc(suggestFinal),
                   suggestFinal ? "final " : "@nonobjc ");

    VD->diagnose(diag::make_decl_objc, VD)
        .fixItInsert(VD->getAttributeInsertionLoc(false), "@objc ");
  } else {
    ASSERT(currentlyObjC.has_value());

    VD->diagnose(diag::objc_implementation_will_become_nonobjc, VD)
      .fixItInsert(VD->getAttributeInsertionLoc(false), "@objc ");

    VD->diagnose(diag::fixit_add_nonobjc_or_final_for_objc_implementation, VD,
                 suggestFinal)
        .fixItInsert(VD->getAttributeInsertionLoc(suggestFinal),
                     suggestFinal ? "final " : "@nonobjc ");
  }

  implAttr->setHasInvalidImplicitLangAttrs();

  return currentlyObjC;
}

/// Emits a diagnostic for an invalid `@objc` name.
static void diagnoseInvalidObjCName(ValueDecl *VD, ObjCAttr *attr) {
  if (attr && !attr->getNameLocs().empty()) {
    // Locate the diagnostic on the name itself if it was explicitly provided.
    VD->getDiags().diagnose(attr->getNameLocs().front(),
                            diag::objc_name_not_valid_identifier, VD);
  } else {
    switch (VD->getDescriptiveKind()) {
    case DescriptiveDeclKind::Getter:
    case DescriptiveDeclKind::Setter:
      // If the name of the getter or setter isn't provided explicitly
      // and the inferred name is invalid, then the property name must
      // also be invalid and we'll diagnose that. Don't emit redundant
      // diagnostics for the getter/setter.
      break;
    default:
      VD->diagnose(diag::objc_cannot_infer_name_raw_identifier, VD);
    }
  }
}

// Returns true if all of the selector pieces are Obj-C compatible (i.e., no
// raw identifiers with non-identifier characters).
static bool isObjCSelectorValid(ObjCSelector selector) {
  for (const auto &piece : selector.getSelectorPieces()) {
    if (!piece.empty() && piece.mustAlwaysBeEscaped()) {
      return false;
    }
  }
  return true;
}

/// Checks whether the `@objc` name of a declaration is valid and emits a
/// diagnostic if not.
static void checkObjCNameValidity(ValueDecl *VD, ObjCAttr *attr) {
  if (attr && attr->hasName()) {
    // The name was explicitly provided by the attribute, so check that.
    if (!isObjCSelectorValid(*attr->getName())) {
      diagnoseInvalidObjCName(VD, attr);
    }
  } else {
    // Check the original name of the declaration.
    if (VD->getName().mustAlwaysBeEscaped()) {
      diagnoseInvalidObjCName(VD, attr);
    }
  }
}

/// Determine whether the given type is a C integer type.
static bool isCIntegerType(Type type) {
  auto nominal = type->getAnyNominal();
  if (!nominal) return false;

  ASTContext &ctx = nominal->getASTContext();
  auto stdlibModule = ctx.getStdlibModule();
  if (nominal->getParentModule() != stdlibModule)
    return false;

  // Check for each of the C integer type equivalents in the standard library.
  auto matchesStdlibTypeNamed = [&](StringRef name) {
    auto identifier = ctx.getIdentifier(name);
    SmallVector<ValueDecl *, 2> foundDecls;
    stdlibModule->lookupValue(identifier, NLKind::UnqualifiedLookup,
                              foundDecls);
    for (auto found : foundDecls) {
      auto foundType = dyn_cast<TypeDecl>(found);
      if (!foundType)
        continue;

      if (foundType->getDeclaredInterfaceType()->isEqual(type))
        return true;
    }

    return false;
  };

#define MAP_BUILTIN_TYPE(_, __)
#define MAP_BUILTIN_INTEGER_TYPE(CLANG_BUILTIN_KIND, SWIFT_TYPE_NAME) \
  if (matchesStdlibTypeNamed(#SWIFT_TYPE_NAME))                       \
    return true;
#include "swift/ClangImporter/BuiltinMappedTypes.def"

  return false;
}

/// Determine whether the given enum should be @objc.
static bool isEnumObjC(EnumDecl *enumDecl, DeclAttribute *attr) {
  // FIXME: Use shouldMarkAsObjC once it loses it's TypeChecker argument.

  // If there is no @objc or @c attribute, skip it.
  if (!attr)
    return false;

  Type rawType = enumDecl->getRawType();

  // @objc/@c enums must have a raw type.
  if (!rawType) {
    enumDecl->diagnose(diag::objc_enum_no_raw_type, attr);
    return false;
  }

  // If the raw type contains an error, we've already diagnosed it.
  if (rawType->hasError())
    return false;

  // The raw type must be one of the C integer types.
  if (!isCIntegerType(rawType)) {
    SourceRange errorRange;
    if (!enumDecl->getInherited().empty())
      errorRange = enumDecl->getInherited().getEntry(0).getSourceRange();
    auto languageName = dyn_cast<ObjCAttr>(attr) ? "Objective-C" : "C";
    enumDecl->diagnose(diag::objc_enum_raw_type_not_integer, attr, rawType,
      languageName).highlight(errorRange);
    return false;
  }

  // We need at least one case to have a raw value.
  if (enumDecl->getAllElements().empty()) {
    enumDecl->diagnose(diag::empty_enum_raw_type);
  }

  if (auto objcAttr = dyn_cast<ObjCAttr>(attr))
    checkObjCNameValidity(enumDecl, objcAttr);
  return true;
}

/// Record that a declaration is @objc.
static void markAsObjC(ValueDecl *D, ObjCReason reason,
                       std::optional<ForeignAsyncConvention> asyncConvention,
                       std::optional<ForeignErrorConvention> errorConvention);

bool IsObjCRequest::evaluate(Evaluator &evaluator, ValueDecl *VD) const {
  DiagnosticStateRAII diagState(VD->getASTContext().Diags);

  // ABI-only decls inherit objc-ness from their API.
  if (auto *api = ABIRoleInfo(VD).getAPICounterpart())
    return api->isObjC();

  // Access notes may add attributes that affect this calculus.
  TypeChecker::applyAccessNote(VD);

  auto dc = VD->getDeclContext();
  std::optional<ObjCReason> isObjC;
  if (dc->getSelfClassDecl() && !isa<TypeDecl>(VD)) {
    // Members of classes can be @objc.
    isObjC = shouldMarkAsObjC(VD, isa<ConstructorDecl>(VD));
  }
  else if (auto classDecl = dyn_cast<ClassDecl>(VD)) {
    // Classes can be @objc.



    // Protocols and enums can also be @objc, but this is covered by the
    // isObjC() check at the beginning.
    isObjC = shouldMarkAsObjC(VD, /*allowImplicit=*/false);
    if (isObjC) {
      checkObjCNameValidity(classDecl,
                            classDecl->getAttrs().getAttribute<ObjCAttr>());
    }
  } else if (auto enumDecl = dyn_cast<EnumDecl>(VD)) {
    // Enums can be @objc so long as they have a raw type that is representable
    // as an arithmetic type in C.
    auto attr = enumDecl->getAttrs().getAttribute<ObjCAttr>();
    if (attr && isEnumObjC(enumDecl, attr))
      isObjC = objCReasonForObjCAttr(attr);
  } else if (auto enumElement = dyn_cast<EnumElementDecl>(VD)) {
    // Enum elements can be @objc so long as the containing enum is @objc.
    if (enumElement->getParentEnum()->isObjC()) {
      auto attr = enumElement->getAttrs().getAttribute<ObjCAttr>();
      checkObjCNameValidity(enumElement, attr);
      if (attr)
        isObjC = objCReasonForObjCAttr(attr);
      else
        isObjC = ObjCReason::ElementOfObjCEnum;
    }
  } else if (auto proto = dyn_cast<ProtocolDecl>(VD)) {
    auto attr = proto->getAttrs().getAttribute<ObjCAttr>();
    if (attr) {
      checkObjCNameValidity(proto, attr);
      isObjC = objCReasonForObjCAttr(attr);

      // If the protocol is @objc, it may only refine other @objc protocols and
      // marker protocols.
      // FIXME: Revisit this restriction.
      for (auto inherited : proto->getInheritedProtocols()) {
        if (!inherited->isObjC() && !inherited->isMarkerProtocol()) {
          proto->diagnose(diag::objc_protocol_inherits_non_objc_protocol,
                          proto->getDeclaredInterfaceType(),
                          inherited->getDeclaredInterfaceType());
          inherited->diagnose(diag::decl_declared_here_with_kind, inherited);
          isObjC = std::nullopt;
        }
      }
    }
  } else if (isa<ProtocolDecl>(dc) && cast<ProtocolDecl>(dc)->isObjC()) {
    // Members of @objc protocols are @objc.
    isObjC = shouldMarkAsObjC(VD, isa<ConstructorDecl>(VD));
  } else {
    // Cannot be @objc.
    //
    // Note: a top-level @objc function (SE-0495) is intentionally not marked
    // @objc here; like @c/@_cdecl it is a plain C entry point validated by
    // TypeCheckForeignFunctionRequest and identified via getCDeclKind().
  }

  // If this declaration should not be exposed to Objective-C, we're done.
  if (!isObjC)
    return false;

  // If needed, check whether this declaration is representable in Objective-C.
  std::optional<ForeignAsyncConvention> asyncConvention;
  std::optional<ForeignErrorConvention> errorConvention;
  if (auto var = dyn_cast<VarDecl>(VD)) {
    if (!isRepresentableInObjC(var, *isObjC)) {
      isObjC->setAttrInvalid();
      return false;
    }
  } else if (auto subscript = dyn_cast<SubscriptDecl>(VD)) {
    if (!isRepresentableInObjC(subscript, *isObjC)) {
      isObjC->setAttrInvalid();
      return false;
    }
  } else if (isa<DestructorDecl>(VD)) {
    // Destructors need no additional checking.
  } else if (auto func = dyn_cast<AbstractFunctionDecl>(VD)) {
    if (!isRepresentableInLanguage(
            func, *isObjC, asyncConvention, errorConvention)) {
      isObjC->setAttrInvalid();
      return false;
    }
  }

  // Note that this declaration is exposed to Objective-C.
  markAsObjC(VD, *isObjC, asyncConvention, errorConvention);

  return true;
}

/// Infer the Objective-C name for a given declaration.
static ObjCSelector inferObjCName(ValueDecl *decl) {
  if (auto destructor = dyn_cast<DestructorDecl>(decl))
    return destructor->getObjCSelector();

  auto attr = decl->getAttrs().getAttribute<ObjCAttr>();

  ASTContext &ctx = decl->getASTContext();

  /// Set the @objc name.
  auto setObjCName = [&](ObjCSelector selector) {
    // If there already is an @objc attribute, invalidate and remove it. (This
    // helps with access notes.)
    if (attr) {
      attr->setInvalid();
      decl->getAttrs().removeAttribute(attr);
    }

    // Create an @objc attribute with the implicit name.
    attr = ObjCAttr::create(ctx, selector, /*implicitName=*/true);
    decl->addAttribute(attr);
  };

  // If this declaration overrides an @objc declaration, use its name.
  if (auto overridden = decl->getOverriddenDecl()) {
    if (overridden->isObjC()) {
      // Handle methods first.
      if (auto overriddenFunc = dyn_cast<AbstractFunctionDecl>(overridden)) {
        // Determine the selector of the overridden method.
        ObjCSelector overriddenSelector = overriddenFunc->getObjCSelector();

        // Determine whether there is a name conflict.
        bool shouldFixName = !attr || !attr->hasName();
        if (attr && attr->hasName() && *attr->getName() != overriddenSelector) {
          auto reason = objCReasonForObjCAttr(attr);
          auto behavior = behaviorLimitForObjCReason(reason, ctx);

          // If the user explicitly wrote the incorrect name, complain.
          if (!attr->isNameImplicit()) {
            {
              auto diag = std::move(
                              ctx.Diags.diagnose(
                                attr->AtLoc,
                                diag::objc_override_method_selector_mismatch,
                                *attr->getName(), overriddenSelector)
                      .limitBehavior(behavior));
              fixDeclarationObjCName(diag, decl, attr->getName().value(),
                                     overriddenSelector);
            }

            overriddenFunc->diagnose(diag::overridden_here);
          }

          shouldFixName = true;
        }

        // If we have to set the name, do so.
        if (shouldFixName) {
          // Override the name on the attribute.
          setObjCName(overriddenSelector);
        }
        return overriddenSelector;
      }

      // Handle properties.
      if (auto overriddenProp = dyn_cast<VarDecl>(overridden)) {
        Identifier overriddenName = overriddenProp->getObjCPropertyName();
        ObjCSelector overriddenNameAsSel(ctx, 0, overriddenName);

        // Determine whether there is a name conflict.
        bool shouldFixName = !attr || !attr->hasName();
        if (attr && attr->hasName() &&
            *attr->getName() != overriddenNameAsSel) {
          auto reason = objCReasonForObjCAttr(attr);
          auto behavior = behaviorLimitForObjCReason(reason, ctx);

          // If the user explicitly wrote the wrong name, complain.
          if (!attr->isNameImplicit()) {
            SourceLoc diagLoc = attr->AtLoc, firstNameLoc;
            if (diagLoc.isInvalid())
              diagLoc = decl->getLoc();
            if (!attr->getNameLocs().empty())
              firstNameLoc = attr->getNameLocs().front();
            softenIfAccessNote(decl, attr,
              ctx.Diags.diagnose(diagLoc,
                          diag::objc_override_property_name_mismatch,
                          attr->getName()->getSelectorPieces()[0],
                          overriddenName)
                .fixItReplaceChars(firstNameLoc,
                                   attr->getRParenLoc(),
                                   overriddenName.str())
                .limitBehavior(behavior));
            overridden->diagnose(diag::overridden_here);
          }

          shouldFixName = true;
        }

        // Fix the name, if needed.
        if (shouldFixName) {
          setObjCName(overriddenNameAsSel);
        }
        return overriddenNameAsSel;
      }
    }
  }

  auto validateObjCSelector = [&](ObjCSelector selector) {
    if (!isObjCSelectorValid(selector)) {
      diagnoseInvalidObjCName(decl, attr);
    }
    return selector;
  };

  // If the decl already has a name, do nothing; the protocol conformance
  // checker will handle any mismatches.
  if (attr && attr->hasName())
    return validateObjCSelector(*attr->getName());

  // When no override determined the Objective-C name, look for
  // requirements for which this declaration is a witness.
  std::optional<ObjCSelector> requirementObjCName;
  ValueDecl *firstReq = nullptr;
  for (auto req : findWitnessedObjCRequirements(decl)) {
    // If this is the first requirement, take its name.
    if (!requirementObjCName) {
      requirementObjCName = req->getObjCRuntimeName();
      firstReq = req;
      continue;
    }

    // If this requirement has a different name from one we've seen,
    // note the ambiguity.
    if (*requirementObjCName != *req->getObjCRuntimeName()) {
      decl->diagnose(diag::objc_ambiguous_inference, decl,
                     *requirementObjCName, *req->getObjCRuntimeName());

      // Note the candidates and what Objective-C names they provide.
      auto diagnoseCandidate = [&](ValueDecl *req) {
        auto proto = cast<ProtocolDecl>(req->getDeclContext());
        auto diag = decl->diagnose(diag::objc_ambiguous_inference_candidate,
                                   req, proto, *req->getObjCRuntimeName());
        fixDeclarationObjCName(diag, decl,
                               decl->getObjCRuntimeName(/*skipIsObjC=*/true)
                                 .value_or(ObjCSelector()),
                               req->getObjCRuntimeName().value());
      };
      diagnoseCandidate(firstReq);
      diagnoseCandidate(req);

      // Suggest '@nonobjc' to suppress this error, and not try to
      // infer @objc for anything.
      decl->diagnose(diag::req_near_match_nonobjc, true)
        .fixItInsert(decl->getAttributeInsertionLoc(false), "@nonobjc ");
      break;
    }
  }

  // If we have a name, install it via an @objc attribute.
  if (requirementObjCName) {
    setObjCName(*requirementObjCName);
    return *requirementObjCName;
  }

  return validateObjCSelector(*decl->getObjCRuntimeName(true));
}

/// Mark the given declaration as being Objective-C compatible (or
/// not) as appropriate.
///
/// If the declaration has a @nonobjc attribute, diagnose an error
/// using the given Reason, if present.
void markAsObjC(ValueDecl *D, ObjCReason reason,
                std::optional<ForeignAsyncConvention> asyncConvention,
                std::optional<ForeignErrorConvention> errorConvention) {
  ASTContext &ctx = D->getASTContext();

  // By now, the caller will have handled the case where an implicit @objc
  // could be overridden by @nonobjc. If we see a @nonobjc and we are trying
  // to add an @objc for whatever reason, diagnose an error.
  if (auto *attr = D->getAttrs().getAttribute<NonObjCAttr>()) {
    if (behaviorLimitForObjCReason(reason, ctx) == DiagnosticBehavior::Ignore)
      reason = ObjCReason::ImplicitlyObjC;

    D->diagnose(diag::nonobjc_not_allowed,
                getObjCDiagnosticAttrKind(reason));

    attr->setInvalid();
  }

  if (auto method = dyn_cast<AbstractFunctionDecl>(D)) {
    // Determine the foreign async and error conventions.
    std::optional<ForeignAsyncConvention> inheritedAsyncConvention;
    AbstractFunctionDecl *declProvidingInheritedAsyncConvention = nullptr;
    std::optional<ForeignErrorConvention> inheritedErrorConvention;
    AbstractFunctionDecl *declProvidingInheritedErrorConvention = nullptr;
    if (auto baseMethod = method->getOverriddenDecl()) {
      // If the overridden method has a foreign async or error convention,
      // adopt it. Note that the foreign async or error convention affects the
      // selector, so we perform this before inferring a selector.
      if (method->hasAsync()) {
        if (auto baseAsyncConvention
              = baseMethod->getForeignAsyncConvention()) {
          inheritedAsyncConvention = baseAsyncConvention;
          declProvidingInheritedAsyncConvention = baseMethod;
        }
      }

      if (method->hasThrows()) {
        if (auto baseErrorConvention
              = baseMethod->getForeignErrorConvention()) {
          inheritedErrorConvention = baseErrorConvention;
          declProvidingInheritedErrorConvention = baseMethod;
        }
      }
    }
    
    for (auto req : findWitnessedObjCRequirements(method)) {
      auto reqMethod = dyn_cast<AbstractFunctionDecl>(req);
      if (!reqMethod) continue;

      // If the method witnesses an ObjC requirement that is async, adopt its
      // async convention.
      if (reqMethod->hasAsync()) {
        if (auto reqAsyncConvention = reqMethod->getForeignAsyncConvention()) {
          // Check for a conflict among protocol conformances or inherited
          // methods.
          if (declProvidingInheritedAsyncConvention
              && inheritedAsyncConvention != reqAsyncConvention) {
            method->diagnose(diag::objc_ambiguous_async_convention, method);
            declProvidingInheritedAsyncConvention->diagnose(
                diag::objc_ambiguous_async_convention_candidate,
                declProvidingInheritedAsyncConvention);
            reqMethod->diagnose(diag::objc_ambiguous_async_convention_candidate,
                                reqMethod);
            break;
          }

          inheritedAsyncConvention = reqAsyncConvention;
          declProvidingInheritedAsyncConvention = reqMethod;
        }
      }

      // If the method witnesses an ObjC requirement that throws, adopt its
      // error convention.
      if (reqMethod->hasThrows()) {
        if (auto reqErrorConvention = reqMethod->getForeignErrorConvention()) {
          // Check for a conflict among protocol conformances or inherited
          // methods.
          if (declProvidingInheritedErrorConvention
              && inheritedErrorConvention != reqErrorConvention) {
            method->diagnose(diag::objc_ambiguous_error_convention, method);
            declProvidingInheritedErrorConvention->diagnose(
                diag::objc_ambiguous_error_convention_candidate,
                declProvidingInheritedErrorConvention);
            reqMethod->diagnose(diag::objc_ambiguous_error_convention_candidate,
                                reqMethod);
            break;
          }

          inheritedErrorConvention = reqErrorConvention;
          declProvidingInheritedErrorConvention = reqMethod;
        }
      }
    }

    // Attach the foreign async convention.
    if (inheritedAsyncConvention) {
      assert(method->hasAsync() && "async objc req offered for sync witness?");
      method->setForeignAsyncConvention(*inheritedAsyncConvention);

    } else if (method->hasAsync()) {
      assert(asyncConvention && "Missing async convention");
      method->setForeignAsyncConvention(*asyncConvention);
    }

    // Attach the foreign error convention.
    if (inheritedErrorConvention) {
      // Diagnose if this is a method that does not throw
      // but inherits an ObjC error convention.
      if (!method->hasThrows())
        method->diagnose(diag::satisfy_throws_objc,
                         isa<ConstructorDecl>(method));
      else
        method->setForeignErrorConvention(*inheritedErrorConvention);

    } else if (method->hasThrows() && !method->hasAsync()) {
      assert(errorConvention && "Missing error convention");
      method->setForeignErrorConvention(*errorConvention);
    }

    // Infer the Objective-C name for this method.
    auto selector = inferObjCName(method);

    // Swift does not permit class methods with Objective-C selectors 'load',
    // 'alloc', or 'allocWithZone:'. Check for these cases.
    if (!method->isInstanceMember()) {
      auto isForbiddenSelector = [&](ObjCSelector sel)
          -> std::optional<Diag<unsigned, DeclName, ObjCSelector>> {
        switch (sel.getNumArgs()) {
        case 0:
          if (sel.getSelectorPieces().front() == ctx.Id_load ||
              sel.getSelectorPieces().front() == ctx.Id_alloc)
            return diag::objc_class_method_not_permitted;
          // Swift 3 and earlier allowed you to override `initialize`, but
          // Swift's semantics do not guarantee that it will be called at
          // the point you expect. It is disallowed in Swift 4 and later.
          if (sel.getSelectorPieces().front() == ctx.Id_initialize)
            return diag::objc_class_method_not_permitted;
          return std::nullopt;
        case 1:
          if (sel.getSelectorPieces().front() == ctx.Id_allocWithZone)
            return diag::objc_class_method_not_permitted;
          return std::nullopt;
        default:
          return std::nullopt;
        }
      };
      if (auto diagID = isForbiddenSelector(selector)) {
        auto diagInfo = getObjCMethodDiagInfo(method);
        method->diagnose(*diagID, diagInfo.first, diagInfo.second, selector);
      }
    }

    // Record the method in the type, if it's a member of one.
    if (auto tyDecl = D->getDeclContext()->getSelfNominalTypeDecl()) {
      tyDecl->recordObjCMethod(method, selector);
    }

    // Record the method in the source file.
    if (auto sourceFile = method->getParentSourceFile()) {
      sourceFile->ObjCMethods[selector].push_back(method);
    }
  } else if (isa<VarDecl>(D)) {
    // Infer the Objective-C name for this property.
    (void)inferObjCName(D);

    // FIXME: We should have a class-based table to check for conflicts.
  }

  // MemberOfObjCSubclass should have only been encountered when using Swift 3
  // @objc inference rules that are no longer supported in later versions of
  // Swift.
  assert(reason != ObjCReason::MemberOfObjCSubclass);
}

/// Compute the information used to describe an Objective-C redeclaration.
std::pair<unsigned, DeclName> swift::getObjCMethodDiagInfo(
                                AbstractFunctionDecl *member) {
  if (isa<ConstructorDecl>(member))
    return { 0 + member->isImplicit(), member->getName() };

  if (isa<DestructorDecl>(member))
    return { 2 + member->isImplicit(), member->getName() };

  if (auto accessor = dyn_cast<AccessorDecl>(member)) {
    switch (accessor->getAccessorKind()) {
#define OBJC_ACCESSOR(ID, KEYWORD)
#define ACCESSOR(ID, KEYWORD) case AccessorKind::ID:
    case AccessorKind::DistributedGet:
#include "swift/AST/AccessorKinds.def"
      llvm_unreachable("Not an Objective-C entry point");

    case AccessorKind::Get:
      if (auto var = dyn_cast<VarDecl>(accessor->getStorage()))
        return { 5, var->getName() };

      return { 6, Identifier() };

    case AccessorKind::Set:
      if (auto var = dyn_cast<VarDecl>(accessor->getStorage()))
        return { 7, var->getName() };
      return { 8, Identifier() };
    }

    llvm_unreachable("Unhandled AccessorKind in switch.");
  }

  // Normal method.
  auto func = cast<FuncDecl>(member);
  return { 4, func->getName() };
}

bool swift::fixDeclarationName(InFlightDiagnostic &diag, const ValueDecl *decl,
                               DeclName targetName) {
  if (decl->isImplicit()) return false;
  if (decl->getName() == targetName) return false;

  // Handle properties directly.
  if (auto var = dyn_cast<VarDecl>(decl)) {
    // Replace the name.
    SmallString<64> scratch;
    diag.fixItReplace(var->getNameLoc(), targetName.getString(scratch));
    return false;
  }

  // We only handle functions from here on.
  auto func = dyn_cast<AbstractFunctionDecl>(decl);
  if (!func) return true;

  const auto name = func->getName();

  // Fix the name of the function itself.
  if (name.getBaseName() != targetName.getBaseName()) {
    diag.fixItReplace(func->getLoc(), targetName.getBaseName().userFacingName());
  }

  // Fix the argument names that need fixing.
  if (name.getArgumentNames().size()
          != targetName.getArgumentNames().size())
    return false;
  
  auto params = func->getParameters();
  for (unsigned i = 0, n = name.getArgumentNames().size(); i != n; ++i) {
    auto origArg = name.getArgumentNames()[i];
    auto targetArg = targetName.getArgumentNames()[i];

    if (origArg == targetArg)
      continue;

    auto *param = params->get(i);

    // The parameter has an explicitly-specified API name, and it's wrong.
    if (param->getArgumentNameLoc() != param->getLoc() &&
        param->getArgumentNameLoc().isValid()) {
      // ... but the internal parameter name was right. Just zap the
      // incorrect explicit specialization.
      if (param->getName() == targetArg) {
        diag.fixItRemoveChars(param->getArgumentNameLoc(),
                              param->getLoc());
        continue;
      }

      // Fix the API name.
      StringRef targetArgStr = targetArg.empty()? "_" : targetArg.str();
      diag.fixItReplace(param->getArgumentNameLoc(), targetArgStr);
      continue;
    }

    // The parameter did not specify a separate API name. Insert one.
    if (targetArg.empty())
      diag.fixItInsert(param->getLoc(), "_ ");
    else {
      llvm::SmallString<8> targetArgStr;
      targetArgStr += targetArg.str();
      targetArgStr += ' ';
      diag.fixItInsert(param->getLoc(), targetArgStr);
    }
  }

  return false;
}

bool swift::fixDeclarationObjCName(InFlightDiagnostic &diag,
                                   const Decl *decl,
                                   ObjCSelector name,
                                   ObjCSelector targetName,
                                   bool ignoreImpliedName) {
  if (decl->isImplicit())
    return false;

  // Subscripts cannot be renamed, so handle them directly.
  if (isa<SubscriptDecl>(decl)) {
    diag.fixItInsert(decl->getAttributeInsertionLoc(/*forModifier=*/false),
                     "@objc ");
    return false;
  }

  // Dig out the existing '@objc' attribute on the witness. We don't care
  // about implicit ones because they don't have useful source location
  // information.
  auto attr = decl->getAttrs().getAttribute<ObjCAttr>();
  if (attr && (attr->isImplicit() || attr->getLocation().isInvalid()))
    attr = nullptr;

  // If there is an @objc attribute with an explicit, incorrect witness
  // name, go fix the witness name.
  if (attr && name != targetName &&
      attr->hasName() && !attr->isNameImplicit()) {
    // Find the source range covering the full name.
    SourceLoc startLoc;
    if (attr->getNameLocs().empty())
      startLoc = attr->getRParenLoc();
    else
      startLoc = attr->getNameLocs().front();

    // Replace the name with the name of the requirement.
    SmallString<64> scratch;
    diag.fixItReplaceChars(startLoc, attr->getRParenLoc(),
                           targetName.getString(scratch));
    return false;
  }

  // We need to create or amend an @objc attribute with the appropriate name.

  // Form the Fix-It text.
  SourceLoc startLoc;
  SmallString<64> fixItText;
  {
    assert((!attr || !attr->hasName() || attr->isNameImplicit() ||
            name == targetName) && "Nothing to diagnose!");
    llvm::raw_svector_ostream out(fixItText);

    // If there is no @objc attribute, we need to add our own '@objc'.
    if (!attr) {
      startLoc = decl->getAttributeInsertionLoc(/*forModifier=*/false);
      out << "@objc";
    } else {
      startLoc = Lexer::getLocForEndOfToken(decl->getASTContext().SourceMgr,
                                            attr->getRange().End);
    }

    // If the names of the witness and requirement differ, we need to
    // specify the name.
    if (targetName && (name != targetName || ignoreImpliedName)) {
      out << "(";
      out << targetName;
      out << ")";
    }

    if (!attr)
      out << " ";
  }

  diag.fixItInsert(startLoc, fixItText);
  return false;
}

namespace {
  /// Produce a deterministic ordering of the given declarations.
  struct OrderDeclarations {
    bool operator()(Decl *lhs, Decl *rhs) const {
      // If the declarations come from different modules, order based on the
      // module.
      ModuleDecl *lhsModule = lhs->getDeclContext()->getParentModule();
      ModuleDecl *rhsModule = rhs->getDeclContext()->getParentModule();
      if (lhsModule != rhsModule) {
        return lhsModule->getName().str() < rhsModule->getName().str();
      }

      // If the two declarations are in the same source file, order based on
      // location within that source file.
      SourceFile *lhsSF = lhs->getDeclContext()->getParentSourceFile();
      SourceFile *rhsSF = rhs->getDeclContext()->getParentSourceFile();
      if (lhsSF && lhsSF == rhsSF) {
        // If only one location is valid, the valid location comes first.
        if (lhs->getLoc().isValid() != rhs->getLoc().isValid()) {
          return lhs->getLoc().isValid();
        }

        // Prefer the declaration that comes first in the source file.
        const auto &SrcMgr = lhsSF->getASTContext().SourceMgr;
        return SrcMgr.isBeforeInBuffer(lhs->getLoc(), rhs->getLoc());
      }

      // The declarations are in different source files (or unknown source
      // files) of the same module. Let's just try to find *something* to
      // differentiate them.
      auto leftName = getName(lhs);
      auto rightName = getName(rhs);
      if (leftName != rightName) {
        // Order based on name, sorting named decls before unnamed decls.
        // (std::optional's < sorts nullopt before other values, which is the
        // opposite of what we want here.)
        if (!leftName.has_value() || !rightName.has_value())
          return leftName > rightName;
        return leftName.value() < rightName.value();
      }

      auto leftTy = getExtendedType(lhs);
      auto rightTy = getExtendedType(rhs);
      if (leftTy || rightTy) {
        // Order based on extended type, sorting extension decls before other
        // decls.
        if (!leftTy || !rightTy)
          return leftTy;

        auto normal = (*this)(leftTy, rightTy);
        auto opposite = (*this)(rightTy, leftTy);
        if (normal != opposite)
          return normal;
      }

      // Try to differentiate by parents.
      DeclContext *leftContext = lhs->getDeclContext();
      DeclContext *rightContext = rhs->getDeclContext();
      while (leftContext || rightContext) {
        if (!rightContext)
          return true;
        if (!leftContext)
          return false;

        auto leftDecl = leftContext->getAsDecl();
        auto rightDecl = rightContext->getAsDecl();
        if (!rightDecl)
          return true;
        if (!leftDecl)
          return false;

        auto normal = (*this)(leftDecl, rightDecl);
        auto opposite = (*this)(rightDecl, leftDecl);
        if (normal != opposite)
          return normal;

        leftContext = leftContext->getParent();
        rightContext = rightContext->getParent();
      }

      // Final tiebreaker: Kind
      // FIXME: This isn't a total ordering.
      return lhs->getKind() < rhs->getKind();
    }

  private:
    std::optional<DeclName> getName(Decl *D) const {
      if (auto VD = dyn_cast<ValueDecl>(D))
        return VD->getName();
      if (auto OD = dyn_cast<OperatorDecl>(D))
        return OD->getName();
      if (auto PD = dyn_cast<PrecedenceGroupDecl>(D))
        return PD->getName();
      if (auto MD = dyn_cast<MissingMemberDecl>(D))
        return MD->getName();
      return std::nullopt;
    }

    NominalTypeDecl *getExtendedType(Decl *D) const {
      if (auto ED = dyn_cast<ExtensionDecl>(D))
        return ED->getExtendedNominal();
      return nullptr;
    }
  };
} // end anonymous namespace

/// Lookup for an Objective-C method with the given selector in the
/// given class or any of its superclasses. We intentionally don't respect
/// access control, since everything is visible to the Objective-C runtime.
static AbstractFunctionDecl *
lookupOverriddenObjCMethod(ClassDecl *classDecl, AbstractFunctionDecl *method,
                          bool inheritingInits = true) {
  assert(classDecl);

  // Look for an Objective-C method in this class.
  auto methods = classDecl->lookupDirect(method->getObjCSelector(),
                                         method->isObjCInstanceMethod());
  if (!methods.empty()) {
    // If we aren't inheriting initializers, remove any initializers from the
    // list.
    if (!inheritingInits) {
      llvm::erase_if(methods, [](AbstractFunctionDecl *afd) {
        return isa<ConstructorDecl>(afd);
      });
      if (methods.empty())
        return nullptr;
    }
    return *std::min_element(methods.begin(), methods.end(),
                             OrderDeclarations());
  }

  // If we've reached the bottom of the inheritance hierarchy, we're done.
  if (!classDecl->hasSuperclass())
    return nullptr;

  // Determine whether we are (still) inheriting initializers.
  if (!classDecl->inheritsSuperclassInitializers())
    inheritingInits = false;

  if (isa<ConstructorDecl>(method) && !inheritingInits)
    return nullptr;

  return lookupOverriddenObjCMethod(classDecl->getSuperclassDecl(), method,
                                   inheritingInits);
}

bool swift::diagnoseUnintendedObjCMethodOverrides(SourceFile &sf) {
  auto &Ctx = sf.getASTContext();
  DiagnosticStateRAII diagState(Ctx.Diags);
  auto &methods = sf.ObjCMethodList;

  // If no Objective-C methods were defined in this file, we're done.
  if (methods.empty())
    return false;

  // Sort the methods by declaration order.
  std::sort(methods.begin(), methods.end(), OrderDeclarations());

  // For each Objective-C method declared in this file, check whether
  // it overrides something in one of its superclasses. We
  // intentionally don't respect access control here, since everything
  // is visible to the Objective-C runtime.
  bool diagnosedAny = false;
  for (auto method : methods) {
    // If the method has an @objc override, we don't need to do any
    // more checking.
    if (auto overridden = method->getOverriddenDecl()) {
      if (overridden->isObjC())
        continue;
    }

    // Skip deinitializers.
    if (isa<DestructorDecl>(method))
      continue;

    // Skip invalid declarations.
    if (method->isInvalid())
      continue;

    // Skip declarations with an invalid 'override' attribute on them.
    if (auto attr = method->getAttrs().getAttribute<OverrideAttr>(true)) {
      if (attr->isInvalid())
        continue;
    }

    // Skip declarations that are member implementations;
    // ObjCImplmentationChecker will ensure they match a redeclared method.
    if (method->isObjCMemberImplementation())
      continue;

    auto classDecl = method->getDeclContext()->getSelfClassDecl();
    if (!classDecl)
      continue; // error-recovery path, only

    if (!classDecl->hasSuperclass())
      continue;

    // Look for a method that we have overridden in one of our superclasses by
    // virtue of having the same selector.
    // Note: This should be treated as a lookup for intra-module dependency
    // purposes, but a subclass already depends on its superclasses and any
    // extensions for many other reasons.
    auto *overriddenMethod =
        lookupOverriddenObjCMethod(classDecl->getSuperclassDecl(), method);
    if (!overriddenMethod)
      continue;

    // Ignore stub implementations.
    if (auto overriddenCtor = dyn_cast<ConstructorDecl>(overriddenMethod)) {
      if (overriddenCtor->hasStubImplementation())
        continue;
    }

    // Require the declaration to actually come from a class. Selectors that
    // come from protocol requirements are not actually overrides.
    if (!overriddenMethod->getDeclContext()->getSelfClassDecl())
      continue;

    // Diagnose the override.
    auto methodDiagInfo = getObjCMethodDiagInfo(method);
    auto overriddenDiagInfo = getObjCMethodDiagInfo(overriddenMethod);

    Ctx.Diags.diagnose(
        method, diag::objc_override_other, methodDiagInfo.first,
        methodDiagInfo.second, overriddenDiagInfo.first,
        overriddenDiagInfo.second, method->getObjCSelector(),
        overriddenMethod->getDeclContext()->getDeclaredInterfaceType());

    const ValueDecl *overriddenDecl = overriddenMethod;
    if (overriddenMethod->isImplicit())
      if (auto accessor = dyn_cast<AccessorDecl>(overriddenMethod))
        overriddenDecl = accessor->getStorage();

    Ctx.Diags.diagnose(overriddenDecl, diag::objc_declared_here,
                       overriddenDiagInfo.first, overriddenDiagInfo.second);

    diagnosedAny = true;
  }

  return diagnosedAny;
}

static ObjCAttr *getObjCAttrIfFromAccessNote(ValueDecl *VD) {
  if (auto objc = VD->getAttrs().getAttribute<ObjCAttr>())
    if (objc->getAddedByAccessNote())
      return objc;

  if (auto accessor = dyn_cast<AccessorDecl>(VD))
    return getObjCAttrIfFromAccessNote(accessor->getStorage());

  return nullptr;
}

static bool hasCustomObjCName(Decl *D) {
  if (auto objc = D->getAttrs().getAttribute<ObjCAttr>())
    return objc->hasName();
  return false;
}

/// Retrieve the methods involved in a specific Objective-C selector
/// conflict. The list will be sorted so that the first method is the "best" one
/// and the others can be diagnosed as conflicts with that one.
static TinyPtrVector<AbstractFunctionDecl *>
getObjCMethodConflictDecls(const SourceFile::ObjCMethodConflict &conflict) {
  // Look up all methods involved in the conflict.
  auto methods = conflict.typeDecl->lookupDirect(conflict.selector,
                                                 conflict.isInstanceMethod);

  // Find async alternatives for each.
  llvm::SmallDenseMap<AbstractFunctionDecl *, AbstractFunctionDecl *>
    asyncAlternatives;
  for (auto method : methods) {
    if (isa<ProtocolDecl>(method->getDeclContext())) {
      if (auto alt = method->getAsyncAlternative())
        asyncAlternatives[method] = alt;
    }
  }

  // Erase any invalid or stub declarations. We don't want to complain about
  // them, because we might already have complained about redeclarations
  // based on Swift matching.
  llvm::erase_if(methods,
                 [&asyncAlternatives](AbstractFunctionDecl *afd) -> bool {
    if (afd->isInvalid())
      return true;

    // If there is an async alternative, remove this entry.
    if (asyncAlternatives.count(afd))
      return true;

    if (auto ad = dyn_cast<AccessorDecl>(afd))
      return ad->getStorage()->isInvalid();

    if (auto *ctor = dyn_cast<ConstructorDecl>(afd)) {
      if (ctor->hasStubImplementation())
        return true;
    }

    return false;
  });

  // Sort the conflicting methods from the "strongest" claim to the "weakest".
  // This puts the "best" method at methods.front() so that others will be
  // diagnosed as conflicts with that one, and it helps ensure that individual
  // methods in a conflict set are diagnosed in a deterministic order.
  llvm::stable_sort(methods,
                    [](AbstractFunctionDecl *a, AbstractFunctionDecl *b) {
    #define RULE(aCriterion, bCriterion) do { \
      bool _aCriterion = (aCriterion), _bCriterion = (bCriterion); \
      if (!_aCriterion && _bCriterion) \
        return false; \
      if (_aCriterion && !_bCriterion) \
        return true; \
    } while (0)

    // Is one of these from Objective-C and the other from Swift?
    // NOTE: Inserting another rule above this will break the hasClangNode()
    // filtering below.
    RULE(a->hasClangNode(),
         b->hasClangNode());

    // Is one of these async and the other not?
    RULE(a->hasAsync(),
         b->hasAsync());

    // Is one of these explicit and the other from an access note?
    RULE(!getObjCAttrIfFromAccessNote(a),
         !getObjCAttrIfFromAccessNote(b));

    // Is one of these from the main decl and the other an extension?
    RULE(!isa<ExtensionDecl>(a->getDeclContext()),
         !isa<ExtensionDecl>(b->getDeclContext()));

    // Does one of these use plain @objc and the other @objc(selector)?
    RULE(!hasCustomObjCName(a),
         !hasCustomObjCName(b));

    // Neither has a "stronger" claim, so just try to put them in some sort of
    // consistent order.
    OrderDeclarations ordering;
    return ordering(a, b);

    #undef RULE
  });

  // If the best method is imported from ObjC, eliminate any other imported ObjC
  // methods. Selector conflicts between imported ObjC methods are spurious;
  // they're just the same ObjC method being imported under different names with
  // different ImportNameVersions.
  if (!methods.empty() && methods.front()->hasClangNode())
    llvm::erase_if(methods, [&](AbstractFunctionDecl *afd) {
      return afd != methods.front() && afd->hasClangNode();
    });

  return methods;
}

bool swift::diagnoseObjCMethodConflicts(SourceFile &sf) {
  // If there were no conflicts, we're done.
  if (sf.ObjCMethodConflicts.empty())
    return false;

  auto &Ctx = sf.getASTContext();
  DiagnosticStateRAII diagState(Ctx.Diags);

  // Build a list of all the conflicts and the methods involved in them.
  using ConflictSet = std::pair<SourceFile::ObjCMethodConflict,
                                TinyPtrVector<AbstractFunctionDecl *>>;
  llvm::SmallVector<ConflictSet, 4> conflictSets;
  for (auto conflict : sf.ObjCMethodConflicts) {
    auto methods = getObjCMethodConflictDecls(conflict);
    if (methods.size() < 2)
      continue;
    conflictSets.emplace_back(conflict, methods);
  }

  // Sort the set of conflicts so the different conflict sets are diagnosed in
  // the same order. We use the first conflicting declaration in each set to
  // perform the sort.
  llvm::stable_sort(conflictSets,
                    [](const ConflictSet &lhs, const ConflictSet &rhs) {
                      OrderDeclarations ordering;
                      return ordering(lhs.second[1], rhs.second[1]);
                    });

  // Diagnose each conflict.
  bool anyConflicts = false;
  for (const auto &conflictSet : conflictSets) {
    // Diagnose the conflict.
    anyConflicts = true;
    
    const auto &conflict = conflictSet.first;
    const auto &methods = conflictSet.second;

    ArrayRef<AbstractFunctionDecl *> methodsRef(methods);
    auto originalMethod = methods.front();
    auto origDiagInfo = getObjCMethodDiagInfo(originalMethod);
    bool originalIsImportedAsync = originalMethod->hasClangNode() &&
                                     originalMethod->hasAsync();

    auto conflictingMethods = methodsRef.slice(1);
    for (auto conflictingDecl : conflictingMethods) {
      auto diagInfo = getObjCMethodDiagInfo(conflictingDecl);

      const ValueDecl *originalDecl = originalMethod;
      if (originalMethod->isImplicit())
        if (auto accessor = dyn_cast<AccessorDecl>(originalMethod))
          originalDecl = accessor->getStorage();

      // In Swift 5.7, we discovered cases which inadvertently bypassed selector
      // conflict checking and have to be diagnosed as warnings in Swift 5:

      // * Selectors for imported methods with async variants.
      bool breakingPreSwift6 = originalIsImportedAsync;

      // * Protocol requirements
      if (!isa<ClassDecl>(conflict.typeDecl))
        breakingPreSwift6 = true;

      bool redeclSame = (diagInfo == origDiagInfo);
      auto diag = Ctx.Diags.diagnose(conflictingDecl,
                                     redeclSame ? diag::objc_redecl_same
                                                : diag::objc_redecl,
                                     diagInfo.first, diagInfo.second,
                                     origDiagInfo.first, origDiagInfo.second,
                                     conflict.selector);
      diag.warnUntilLanguageModeIf(breakingPreSwift6, LanguageMode::v6);

      // Temporarily soften selector conflicts in objcImpl extensions; we're
      // seeing some that are caused by ObjCImplementationChecker improvements.
      if (conflictingDecl->getDeclContext()->getImplementedObjCContext()
            != conflictingDecl->getDeclContext())
        diag.wrapIn(diag::wrap_objc_implementation_will_become_error);

      auto objcAttr = getObjCAttrIfFromAccessNote(conflictingDecl);
      swift::softenIfAccessNote(conflictingDecl, objcAttr, diag);
      if (objcAttr)
        objcAttr->setInvalid();

      if (redeclSame)
        Ctx.Diags.diagnose(originalDecl, diag::invalid_redecl_prev,
                           originalDecl);
      else
        Ctx.Diags.diagnose(originalDecl, diag::objc_declared_here,
                           origDiagInfo.first, origDiagInfo.second);
    }
  }

  return anyConflicts;
}

/// Figure out how to resolve a specific Objective-C category name conflict.
/// The list will be sorted so that the first extension is the "best" one
/// and the others can be diagnosed as conflicts with that one.
/// Extensions which aren't really conflicting will be removed.
static void resolveObjCCategoryConflict(
      llvm::SmallVectorImpl<ExtensionDecl *> &exts) {
  assert(exts.size() > 1);

  // Sort the conflicting categories from the "strongest" claim to the "weakest".
  // This puts the "best" categories at exts.front() so that others will be
  // diagnosed as conflicts with that one, and it helps ensure that individual
  // categories in a conflict set are diagnosed in a deterministic order.
  llvm::stable_sort(exts, [](ExtensionDecl *a, ExtensionDecl *b) {
    #define RULE(aCriterion, bCriterion) do { \
      bool _aCriterion = (aCriterion), _bCriterion = (bCriterion); \
      if (!_aCriterion && _bCriterion) \
        return false; \
      if (_aCriterion && !_bCriterion) \
        return true; \
    } while (0)

    // Is one of these from Objective-C and the other from Swift?
    // NOTE: Inserting another rule above this will break the hasClangNode()
    // filtering below.
    RULE(a->hasClangNode(),
         b->hasClangNode());

    // Does one of these use plain @objc and the other @objc(selector)?
    RULE(!hasCustomObjCName(a),
         !hasCustomObjCName(b));

    // Neither has a "stronger" claim, so just try to put them in some sort of
    // consistent order.
    OrderDeclarations ordering;
    return ordering(a, b);

    #undef RULE
  });

  // If the best extension is imported from clang, remove some false conflicts.
  ExtensionDecl *best = exts.front();
  if (!best->hasClangNode())
    return;

  llvm::erase_if(exts, [&](ExtensionDecl *ext) {
    // If there are other extensions imported from ObjC, remove them; conflicts
    // purely involving ObjC headers are clang's to complain about.
    if (ext != best && ext->hasClangNode())
      return true;

    // If the best extension has an implementation that's also in the list,
    // remove the implementation; it's not a conflict.
    if (ext == best->getObjCImplementationDecl())
      return true;

    // If there's an @implementation attribute but something about the category
    // name has already been diagnosed, don't diagnose a conflict.
    auto implAttr = ext->getAttrs().getAttribute<ObjCImplementationAttr>(
                                                         /*AllowInvalid=*/true);
    if (implAttr && implAttr->isCategoryNameInvalid())
      return true;

    return false;
  });
}

bool swift::diagnoseObjCCategoryConflicts(SourceFile &sf) {
  // If there were no categories to check, we're done.
  if (sf.ObjCCategories.empty())
    return false;

  // Assume one category with a given name (no conflicts)
  using Categories = llvm::TinyPtrVector<ExtensionDecl *>;
  // Assume many categories on a given type
  using CategoriesByName = llvm::SmallDenseMap<Identifier, Categories, 8>;
  // Assume a couple of types in a given source file
  using CategoriesByNameAndClass =
    llvm::SmallDenseMap<ClassDecl *, CategoriesByName, 2>;

  auto &Ctx = sf.getASTContext();
  DiagnosticStateRAII diagState(Ctx.Diags);

  // Group together the categories we need to check.
  CategoriesByNameAndClass categoriesByClass;
  for (auto category : sf.ObjCCategories) {
    auto classDecl = category->getSelfClassDecl();
    auto catName = category->getObjCCategoryName();

    categoriesByClass[classDecl][catName].push_back(category);
  }

  bool anyConflicts = false;

  // Check each class's categories for conflicts.
  for (const auto &classPair : categoriesByClass) {
    ClassDecl *classDecl = classPair.first;
    const CategoriesByName &categoriesByNameToCheck = classPair.second;

    llvm::DenseMap<Identifier, llvm::TinyPtrVector<ExtensionDecl *>>
        categoryMap = classDecl->getObjCCategoryNameMap();

    for (const auto &namePair : categoriesByNameToCheck) {
      const auto &catName = namePair.first;
      const auto &categoriesToCheck = namePair.second;
      const llvm::TinyPtrVector<ExtensionDecl *> &allCategories = categoryMap[catName];

      if (allCategories.size() < 2)
        // Definitely no conflicts.
        continue;

      // Okay, figure out how to resolve this.
      llvm::SmallVector<ExtensionDecl *, 4> resolvedCategories;
      llvm::copy(allCategories, std::back_inserter(resolvedCategories));
      resolveObjCCategoryConflict(resolvedCategories);

      // Now figure out how to diagnose the categories that happen to be in this
      // file.
      for (auto catToCheck : categoriesToCheck) {
        auto it = llvm::find(resolvedCategories, catToCheck);

        // If this is the best category, or it's not in the list, nothing
        // to diagnose.
        if (it == resolvedCategories.begin() || it == resolvedCategories.end())
          continue;

        // Diagnose the conflict.
        anyConflicts = true;

        auto bestCat = resolvedCategories.front();
        if (auto implCat = dyn_cast_or_null<ExtensionDecl>(
                                       bestCat->getObjCImplementationDecl()))
          if (implCat != catToCheck)
            bestCat = implCat;

        Ctx.Diags
            .diagnose(catToCheck, diag::objc_redecl_category_name,
                      catToCheck->hasClangNode(), bestCat->hasClangNode(),
                      catName)
            .warnUntilLanguageMode(LanguageMode::v6);

        Ctx.Diags.diagnose(bestCat, diag::invalid_redecl_prev_name, catName);
      }
    }
  }

  return anyConflicts;
}

/// Retrieve the source location associated with this declaration
/// context.
static SourceLoc getDeclContextLoc(DeclContext *dc) {
  if (auto ext = dyn_cast<ExtensionDecl>(dc))
    return ext->getLoc();

  return cast<NominalTypeDecl>(dc)->getLoc();
}

bool swift::diagnoseObjCUnsatisfiedOptReqConflicts(SourceFile &sf) {
  // If there are no unsatisfied, optional @objc requirements, we're done.
  if (sf.ObjCUnsatisfiedOptReqs.empty())
    return false;

  auto &Ctx = sf.getASTContext();
  DiagnosticStateRAII diagState(Ctx.Diags);

  // Sort the set of local unsatisfied requirements, so we get a
  // deterministic order for diagnostics.
  auto &localReqs = sf.ObjCUnsatisfiedOptReqs;
  std::sort(localReqs.begin(), localReqs.end(),
            [&](const SourceFile::ObjCUnsatisfiedOptReq &lhs,
                const SourceFile::ObjCUnsatisfiedOptReq &rhs) -> bool {
              return Ctx.SourceMgr.isBeforeInBuffer(getDeclContextLoc(lhs.first),
                                                    getDeclContextLoc(rhs.first));
            });

  // Check each of the unsatisfied optional requirements.
  bool anyDiagnosed = false;
  for (const auto &unsatisfied : localReqs) {
    // Check whether there is a conflict here.
    ClassDecl *classDecl = unsatisfied.first->getSelfClassDecl();
    auto req = unsatisfied.second;
    auto selector = req->getObjCSelector();
    bool isInstanceMethod = req->isInstanceMember();
    // FIXME: Also look in superclasses?
    auto conflicts = classDecl->lookupDirect(selector, isInstanceMethod);
    if (conflicts.empty())
      continue;

    auto bestConflict = conflicts[0];
    for (auto conflict : conflicts) {
      if (conflict->getName().isCompoundName() &&
          conflict->getName().getArgumentNames().size() ==
            req->getName().getArgumentNames().size()) {
        bestConflict = conflict;
        break;
      }
    }
    assert(req != bestConflict && "requirement conflicts with itself?");

    // Diagnose the conflict.
    auto reqDiagInfo = getObjCMethodDiagInfo(unsatisfied.second);
    auto conflictDiagInfo = getObjCMethodDiagInfo(bestConflict);
    auto protocolName
      = cast<ProtocolDecl>(req->getDeclContext())->getName();
    Ctx.Diags.diagnose(bestConflict,
                       diag::objc_optional_requirement_conflict,
                       conflictDiagInfo.first,
                       conflictDiagInfo.second,
                       reqDiagInfo.first,
                       reqDiagInfo.second,
                       selector,
                       protocolName);

    // Fix the name of the witness, if we can.
    if (req->getName() != bestConflict->getName() &&
        req->getKind() == bestConflict->getKind() &&
        isa<AccessorDecl>(req) == isa<AccessorDecl>(bestConflict)) {
      // They're of the same kind: fix the name.
      unsigned kind;
      if (isa<ConstructorDecl>(req))
        kind = 1;
      else if (auto accessor = dyn_cast<AccessorDecl>(req))
        kind = isa<SubscriptDecl>(accessor->getStorage()) ? 3 : 2;
      else if (isa<FuncDecl>(req))
        kind = 0;
      else {
        llvm_unreachable("unhandled @objc declaration kind");
      }

      auto diag = Ctx.Diags.diagnose(bestConflict,
                                     diag::objc_optional_requirement_swift_rename,
                                     kind, req->getName());

      // Fix the Swift name.
      fixDeclarationName(diag, bestConflict, req->getName());

      // Fix the '@objc' attribute, if needed.
      if (!bestConflict->canInferObjCFromRequirement(req))
        fixDeclarationObjCName(diag, bestConflict,
                               bestConflict->getObjCRuntimeName()
                                  .value_or(ObjCSelector()),
                               req->getObjCRuntimeName()
                                  .value_or(ObjCSelector()),
                               /*ignoreImpliedName=*/true);
    }

    // @nonobjc will silence this warning.
    bool hasExplicitObjCAttribute = false;
    if (auto objcAttr = bestConflict->getAttrs().getAttribute<ObjCAttr>())
      hasExplicitObjCAttribute = !objcAttr->isImplicit();
    if (!hasExplicitObjCAttribute)
      Ctx.Diags.diagnose(bestConflict, diag::req_near_match_nonobjc, true)
        .fixItInsert(
          bestConflict->getAttributeInsertionLoc(/*forModifier=*/false),
          "@nonobjc ");

    Ctx.Diags.diagnose(getDeclContextLoc(unsatisfied.first),
                       diag::protocol_conformance_here,
                       true,
                       classDecl->getName(),
                      protocolName);
    Ctx.Diags.diagnose(req, diag::kind_declname_declared_here,
                       DescriptiveDeclKind::Requirement, reqDiagInfo.second);

    anyDiagnosed = true;
  }

  return anyDiagnosed;
}

void TypeChecker::checkObjCImplementation(Decl *D) {
  if (!D->getImplementedObjCDecl())
    return;

  evaluateOrDefault(D->getASTContext().evaluator,
                    TypeCheckObjCImplementationRequest{D},
                    evaluator::SideEffect());
}

void TypeChecker::inferCxxImplementationAddressability(
    AbstractFunctionDecl *fn) {
  if (!fn->getAttrs().hasAttribute<CxxDeclAttr>())
    return;
  // A safe implementation has a Swift entry point, which its Swift callers
  // also use. Its generated peer has the C++ one.
  if (fn->isSafeFFImpl())
    return;
  const auto *interface =
      dyn_cast_or_null<AbstractFunctionDecl>(fn->getImplementedObjCDecl());
  if (!interface)
    return;
  auto &ctx = fn->getASTContext();
  // A virtual method of a foreign reference type imports as a thunk.
  if (const auto *thunk = dyn_cast<FuncDecl>(interface))
    if (const auto *original =
            ctx.getClangModuleLoader()->getOriginalForVirtualThunk(thunk))
      interface = original;

  // A `self` that is a `Ref` of a cell is the address already.
  bool isConstCell;
  if (interface->getAttrs().hasAttribute<AddressableSelfAttr>() &&
      !fn->getAttrs().hasAttribute<AddressableSelfAttr>() &&
      !importer::getCellSelfRecord(fn->getDeclContext(), isConstCell)) {
    fn->addAttribute(new (ctx) AddressableSelfAttr(/*implicit=*/true));
    if (auto *self = fn->getImplicitSelfDecl())
      self->setAddressable();
  }

  auto *params = fn->getParameters();
  const auto *interfaceParams = interface->getParameters();
  for (unsigned i : range(std::min(params->size(), interfaceParams->size())))
    if (interfaceParams->get(i)->isAddressable())
      params->get(i)->setAddressable();
}

static std::optional<Located<StaticSpellingKind>>
getLocatedStaticSpelling(ValueDecl *VD) {
  using Ret = std::optional<Located<StaticSpellingKind>>;

  if (auto FD = dyn_cast<FuncDecl>(VD)) {
    return Ret({ FD->getCorrectStaticSpelling(), FD->getStaticLoc() });
  }
  else if (auto ASD = dyn_cast<AbstractStorageDecl>(VD)) {
    if (auto SD = dyn_cast<SubscriptDecl>(ASD)) {
      return Ret({ SD->getCorrectStaticSpelling(), SD->getStaticLoc() });
    }
    else if (auto VD = dyn_cast<VarDecl>(ASD)) {
      if (auto PBD = VD->getParentPatternBinding())
        return Ret({ PBD->getCorrectStaticSpelling(), PBD->getStaticLoc() });
    }
    else {
      llvm_unreachable("unknown AbstractStorageDecl");
    }
  }
  return std::nullopt;
}

static std::optional<StaticSpellingKind> getStaticSpelling(ValueDecl *VD) {
  if (auto locSpelling = getLocatedStaticSpelling(VD))
    return locSpelling->Item;
  return std::nullopt;
}

static void
fixDeclarationStaticSpelling(InFlightDiagnostic &diag, ValueDecl *VD,
                             std::optional<StaticSpellingKind> newSpelling) {
  auto spelling = getLocatedStaticSpelling(VD);
  if (!newSpelling || !spelling)
    return;

  // If we're changing to `static`, remove explicit `final` keyword.
  if (newSpelling == StaticSpellingKind::KeywordStatic)
    if (auto finalAttr = VD->getAttrs().getAttribute<FinalAttr>())
      diag.fixItRemove(finalAttr->getRange());

  auto spellingLoc = spelling->Loc;

  switch (spelling->Item) {
  case StaticSpellingKind::None:
    switch (*newSpelling) {
    case StaticSpellingKind::None:
      // Do nothing
      return;

    case StaticSpellingKind::KeywordClass:
      diag.fixItInsert(VD->getAttributeInsertionLoc(/*forModifier=*/true),
                       "class ");
      return;

    case StaticSpellingKind::KeywordStatic:
      diag.fixItInsert(VD->getAttributeInsertionLoc(/*forModifier=*/true),
                       "static ");
      return;
    }

  case StaticSpellingKind::KeywordClass:
    switch (*newSpelling) {
    case StaticSpellingKind::None:
      diag.fixItRemove(spellingLoc);
      return;

    case StaticSpellingKind::KeywordClass:
      // Do nothing
      return;

    case StaticSpellingKind::KeywordStatic:
      diag.fixItReplace(spellingLoc, "static");
      return;
    }

  case StaticSpellingKind::KeywordStatic:
    switch (*newSpelling) {
    case StaticSpellingKind::None:
      diag.fixItReplace(spellingLoc, "final");
      return;

    case StaticSpellingKind::KeywordClass:
      diag.fixItReplace(spellingLoc, "class");
      return;

    case StaticSpellingKind::KeywordStatic:
      // Do nothing
      return;
    }
  }

  llvm_unreachable("unknown StaticSpellingKind");
}

namespace {
class ObjCImplementationChecker {
  Decl *decl;

  ObjCImplementationAttr *getAttr() const {
    return decl->getAttrs()
               .getAttribute<ObjCImplementationAttr>(/*AllowInvalid=*/true);
  }

  template<typename Loc, typename ...ArgTypes>
  InFlightDiagnostic diagnose(Loc loc, Diag<ArgTypes...> diagID,
                        typename detail::PassArgument<ArgTypes>::type... Args) {
    hasDiagnosed = true;

    auto &diags = decl->getASTContext().Diags;
    auto diag = diags.diagnose(loc, diagID, std::forward<ArgTypes>(Args)...);

    // Early adopters using the '@_objcImplementation' syntax may have had the
    // ObjCImplementationChecker evolve out from under them. Soften their errors
    // to warnings so we don't break their projects.
    if (getAttr()->isEarlyAdopter()
         && diags.declaredDiagnosticKindFor(diagID.ID) == DiagnosticKind::Error)
      diag.wrapIn(diag::wrap_objc_implementation_will_become_error);

    return diag;
  }

  llvm::SmallSetVector<ValueDecl *, 16> unmatchedRequirements;

  /// Candidates with their explicit ObjC names, if any.
  llvm::SmallDenseMap<ValueDecl *, ObjCSelector, 16> unmatchedCandidates;

  bool hasDiagnosed = false;

  bool hasInvalidLangAttr(ValueDecl *cand) {
    // If isObjC() found a problem, it will have set the invalid bit on either
    // the candidate's ObjCAttr, if it has one, or the controlling
    // ObjCImplementationAttr otherwise.
    if (auto objc = cand->getAttrs()
                            .getAttribute<ObjCAttr>(/*AllowInvalid=*/true))
      return objc->isInvalid();

    // A failed C++ representability check marks the candidate's CxxDeclAttr
    // invalid.
    if (auto cxx =
            cand->getAttrs().getAttribute<CxxDeclAttr>(/*AllowInvalid=*/true))
      if (cxx->isInvalid())
        return true;

    return getAttr()->hasInvalidImplicitLangAttrs() || getAttr()->isInvalid();
  }

public:
  ObjCImplementationChecker(Decl *D)
      : decl(D), hasDiagnosed(getAttr()->isInvalid())
  {
    assert(!D->hasClangNode() && "passed interface, not impl, to checker");

    if (isa<AbstractFunctionDecl>(D)) {
      // An `@implementation` function whose foreign name resolves to several
      // overloads with the same Swift signature has nothing definite to match
      // against; the attribute checker diagnoses the ambiguity.
      if (D->getAllImplementedObjCDecls().size() > 1)
        return;

      addCandidate(D);

      // Unlike the members of an imported interface, which are discovered by
      // scanning it, the requirement implemented by a function is named by its
      // attribute, so the filtering that `addRequirement()` performs to weed
      // out members that cannot be implemented does not apply to it. Add it
      // directly so that a mismatch is diagnosed instead of leaving the
      // function unmatched.
      if (auto *req = dyn_cast<ValueDecl>(D->getImplementedObjCDecl()))
        unmatchedRequirements.insert(req);

      return;
    }

    // Otherwise this must be an extension.
    auto ext = cast<ExtensionDecl>(D);

    // Conformances are declared exclusively in the interface, so diagnose any
    // in the implementation right away.
    for (auto &inherited : ext->getInherited().getEntries()) {
      bool isImportedProtocol = false;
      if (auto protoNominal = inherited.getType()->getAnyNominal())
        isImportedProtocol = protoNominal->hasClangNode();

      diagnose(inherited.getLoc(),
               diag::attr_objc_implementation_no_conformance,
               inherited.getType(), isImportedProtocol);
    }

    // Did we actually match this extension to an interface? (In invalid code,
    // we might not have.)
    auto interfaceDecls = ext->getAllImplementedObjCDecls();
    if (interfaceDecls.empty())
      return;

    diagnoseExtensionAvailability(ext, interfaceDecls);

    // Add the @_objcImplementation extension's members as candidates.
    addCandidates(ext);

    // Add its interface's members as requirements.
    for (auto interfaceDecl : interfaceDecls) {
      auto interface = cast<IterableDeclContext>(interfaceDecl);
      addRequirements(interface);
    }
  }

private:
  static ValueDecl *getAsyncAlternative(ValueDecl *req) {
    if (auto func = dyn_cast<AbstractFunctionDecl>(req)) {
      auto asyncFunc = func->getAsyncAlternative();

      if (auto asyncAccessor = dyn_cast_or_null<AccessorDecl>(asyncFunc))
        return asyncAccessor->getStorage();

      return asyncFunc;
    }

    return nullptr;
  }

  void diagnoseVTableUse(ValueDecl *member) {
    if (auto storage = dyn_cast<AbstractStorageDecl>(member)) {
      for (auto accessor : storage->getAllAccessors()) {
        diagnoseVTableUse(accessor);
      }
      return;
    }

    auto afd = dyn_cast_or_null<AbstractFunctionDecl>(member);
    if (!afd || !afd->needsNewVTableEntry())
      return;

    // Don't diagnose if we already diagnosed an unrelated ObjC interop issue,
    // like an un-representable type.
    if (hasInvalidLangAttr(member)) {
      hasDiagnosed = true;
      return;
    }

    if (auto init = dyn_cast<ConstructorDecl>(afd)) {
      if (!init->isObjC() && (init->isRequired() ||
                              !init->isConvenienceInit())) {
        // Swift-only initializers have to be convenience.
        diagnose(afd, diag::objc_implementation_init_must_be_convenience,
                 afd, init->isRequired());

        // Add appropriate fix-it to 'convenience'.
        if (auto requiredMod = init->getAttrs().getAttribute<RequiredAttr>())
          diagnose(afd,
                   diag::objc_implementation_init_turn_required_to_convenience)
            .fixItReplace(requiredMod->getRange(), "convenience");
        else
          diagnose(afd,
                   diag::objc_implementation_init_turn_designated_to_convenience)
            .fixItInsert(afd->getAttributeInsertionLoc(/*forModifier=*/true),
                         "convenience ");

        return;
      }
    }

    // Emit a vague fallback diagnostic.
    diagnose(afd, diag::objc_implementation_member_requires_vtable, afd);
  }

  /// Adds a fix-it to \p diag inserting the `@available` attribute that would
  /// impose \p restriction on \p decl.
  static void addAvailabilityFixIt(InFlightDiagnostic &diag,
                                   const ValueDecl *decl,
                                   const AvailabilityRestriction &restriction) {
    // FIXME: [availability] Consolidate with TypeCheckAvailability.cpp fix-its
    auto &ctx = decl->getASTContext();
    auto domainAndRange = restriction.getFixItDomainAndRange(ctx);
    auto domain = domainAndRange.getDomain();

    llvm::SmallString<64> attrText;
    llvm::raw_svector_ostream out(attrText);
    out << "@available(" << domain.getNameForAttributePrinting();

    switch (restriction.getReason()) {
    case AvailabilityRestriction::Reason::UnavailableUnconditionally:
      // Don't suggest adding an attribute that we would then diagnose.
      if (TypeChecker::diagnosticIfDeclCannotBeUnavailable(
              decl, restriction.getAttr()))
        return;

      // Likewise, some domains cannot be spelled 'unavailable' at all.
      switch (domain.getKind()) {
      case AvailabilityDomain::Kind::SwiftLanguageMode:
      case AvailabilityDomain::Kind::StandaloneSwiftRuntime:
      case AvailabilityDomain::Kind::PackageDescription:
        return;

      case AvailabilityDomain::Kind::Universal:
      case AvailabilityDomain::Kind::Platform:
      case AvailabilityDomain::Kind::Custom:
      case AvailabilityDomain::Kind::Embedded:
        break;
      }

      out << ", unavailable";
      break;

    case AvailabilityRestriction::Reason::Unintroduced:
    case AvailabilityRestriction::Reason::UnavailableUnintroduced:
      // Don't suggest adding an attribute that we would then diagnose.
      if (TypeChecker::diagnosticIfDeclCannotBePotentiallyUnavailable(decl))
        return;

      if (domain.isVersioned())
        out << " " << domainAndRange.getRange().getVersionString();
      if (domain.isPlatform())
        out << ", *";
      break;

    case AvailabilityRestriction::Reason::UnavailableObsolete:
    case AvailabilityRestriction::Reason::Deprecated:
      // There isn't an attribute that would make the declaration obsolete in
      // exactly the same way, and deprecation is never unsatisfied.
      return;
    }

    auto insertionLoc = decl->getAttributeInsertionLoc(/*forModifier=*/false);
    if (insertionLoc.isInvalid())
      return;

    out << ")\n" << Lexer::getIndentationForLine(ctx.SourceMgr, insertionLoc);

    diag.fixItInsert(insertionLoc, attrText);
  }

  /// Returns true if an availability mismatch in \p domain between an
  /// `@objc @implementation` declaration and the Objective-C declaration it
  /// implements should be a warning until a future language mode.
  ///
  /// \p implIsLessAvailable indicates which of the two declarations the
  /// restriction applies to.
  static bool
  shouldDowngradeAvailabilityMismatchDiag(AvailabilityDomain domain,
                                          bool implIsLessAvailable) {
    // Platform availability mismatches were not diagnosed before this check
    // was introduced, so existing code depends on them being allowed.
    if (domain.isPlatform())
      return true;

    // A restriction in the Swift language mode domain only prevents references
    // from Swift source, so an implementation that is restricted this way is
    // still reachable through the declaration in the header.
    return implIsLessAvailable && domain.isSwiftLanguageMode();
  }

  /// If \p ext is less available than the Objective-C declarations in
  /// \p interfaceDecls that it implements, diagnoses the availability
  /// restriction that makes it so.
  void diagnoseExtensionAvailability(ExtensionDecl *ext,
                                     ArrayRef<Decl *> interfaceDecls) {
    auto &ctx = ext->getASTContext();
    if (ctx.LangOpts.DisableAvailabilityChecking)
      return;

    // Compute the availability of the interface. Imported categories and class
    // extensions don't carry the availability of the class they extend, so
    // start from the class; their members are only reachable in contexts where
    // it is available.
    auto *nominal = ext->getSelfNominalTypeDecl();
    auto availability = AvailabilityContext::forDeclSignature(nominal);
    for (auto interfaceDecl : interfaceDecls)
      availability.constrainWithContext(
          AvailabilityContext::forDeclSignature(interfaceDecl), ctx);

    auto restriction = availability.unsatisfiedRestrictionForDecl(ext);
    if (!restriction)
      return;

    auto domain = restriction->getDomainAndRange(ctx).getDomain();

    // The extension implements the class rather than using it, so the
    // `message:` from the `@available` attribute does not apply here.
    llvm::SmallString<64> scratch;
    diagnose(ext, diag::objc_implementation_extension_restricted, nominal,
             restriction->getDiagnosticDescription(scratch, ctx,
                                                   /*includeMessage=*/false))
        .warnUntilLanguageModeIf(shouldDowngradeAvailabilityMismatchDiag(
                                     domain, /*implIsLessAvailable=*/true),
                                 LanguageMode::future);

    restriction->emitNoteForDecl(ext);
  }

  void addRequirement(Decl *D) {
    auto VD = dyn_cast<ValueDecl>(D);
    if (!VD)
      return;

    // Skip the hidden projections of members with C array pointers in their
    // signatures.
    if (isHiddenCArrayProjection(VD))
      return;

    // Also skip overrides, unless they override an unavailable decl, which
    // makes them not formally overrides anymore.
    if (VD->getOverriddenDecl() && !VD->getOverriddenDecl()->isUnavailable())
      return;

    // Skip members that Swift can never use, like alternate Swift names for
    // other language modes. Members that are unavailable in a platform or
    // custom domain, on the other hand, still exist in Objective-C and can be
    // implemented by an equally unavailable member of the extension.
    if (auto unavailableAttr = VD->getUnavailableAttr()) {
      switch (unavailableAttr->getDomain().getKind()) {
      case AvailabilityDomain::Kind::Universal:
      case AvailabilityDomain::Kind::SwiftLanguageMode:
      case AvailabilityDomain::Kind::StandaloneSwiftRuntime:
      case AvailabilityDomain::Kind::PackageDescription:
      case AvailabilityDomain::Kind::Embedded:
        return;

      case AvailabilityDomain::Kind::Platform:
      case AvailabilityDomain::Kind::Custom:
        break;
      }
    }

    // Skip async versions of members. We'll match against the completion
    // handler versions, hopping over to `getAsyncAlternative()` if needed.
    if (VD->isAsync())
      return;

    auto inserted = unmatchedRequirements.insert(VD);
    assert(inserted && "objc interface member added twice?");
  }

  void addCandidate(Decl *D) {
    auto VD = dyn_cast<ValueDecl>(D);
    if (!VD || isa<DestructorDecl>(VD))
      return;

    // `getExplicitObjCName()` is O(N) and would otherwise be used repeatedly
    // in `matchRequirementsAtThreshold()`, so just precompute it.
    auto inserted =
        unmatchedCandidates.insert({ VD, getExplicitObjCName(VD) });
    assert(inserted.second && "member implementation added twice?");
  }

  void addRequirements(IterableDeclContext *idc) {
    assert(idc->getDecl()->hasClangNode());
    for (Decl *member : idc->getMembers()) {
      // Skip accessors; we'll match their storage instead.
      if (isa<AccessorDecl>(member))
        continue;

      addRequirement(member);
    }
  }

  void addCandidates(ExtensionDecl *ext) {
    assert(ext->isObjCImplementation());
    for (Decl *member : ext->getMembers()) {
      // Skip accessors; we'll match their storage instead.
      if (isa<AccessorDecl>(member))
        continue;

      if (auto VD = dyn_cast<ValueDecl>(member)) {
        // Force isObjC() to make sure hasInvalidImplicitLangAttrs() is set.
        (void)VD->isObjC();

        // Skip non-member implementations.
        // FIXME: Should we consider them if only rejected for access level?
        if (!VD->isObjCMemberImplementation()) {
          // No member of an `@_objcImplementation` extension should need a
          // vtable entry.
          diagnoseVTableUse(VD);
          continue;
        }
      }

      addCandidate(member);
    }
  }

  static ObjCSelector getExplicitObjCName(ValueDecl *VD) {
    if (auto cdeclAttr = VD->getAttrs().getAttribute<CDeclAttr>()) {
      auto ident = VD->getASTContext().getIdentifier(cdeclAttr->Name);
      return ObjCSelector(VD->getASTContext(), 0, { ident });
    }
    if (auto cxxAttr = VD->getAttrs().getAttribute<CxxDeclAttr>()) {
      if (!cxxAttr->Name.empty()) {
        auto ident = VD->getASTContext().getIdentifier(cxxAttr->Name);
        return ObjCSelector(VD->getASTContext(), 0, {ident});
      }
    }
    if (auto objcAttr = VD->getAttrs().getAttribute<ObjCAttr>())
      if (!objcAttr->isNameImplicit())
        return objcAttr->getName().value_or(ObjCSelector());
    return ObjCSelector();
  }

  static ObjCSelector getObjCName(ValueDecl *VD) {
    // A virtual method of a foreign reference type is imported as a
    // synthesized `__synthesizedVirtualCall_` dynamic-dispatch thunk; it is
    // known by the name of the virtual method it forwards to.
    if (auto *thunk = dyn_cast<FuncDecl>(VD))
      if (auto *original = VD->getASTContext().getClangModuleLoader()
                               ->getOriginalForVirtualThunk(thunk))
        VD = original;
    if (!VD->getCDeclName().empty()) {
      auto ident = VD->getASTContext().getIdentifier(VD->getCDeclName());
      return ObjCSelector(VD->getASTContext(), 0, { ident });
    }
    return VD->getObjCRuntimeName().value_or(ObjCSelector());
  }

public:
  void matchRequirements() {
    // Try matching requirements with decreasing stringency.
    // By working in several rounds like this, we ensure that all requirements
    // matched by an explicit @objc(<selector>) are removed from consideration
    // before we try Swift name matches, and likewise for Swift name matches and
    // "wrong" matches.
    matchRequirementsAtThreshold(MatchOutcome::MatchWithExplicitObjCName);
    matchRequirementsAtThreshold(MatchOutcome::Match);
    matchRequirementsAtThreshold(MatchOutcome::AnyRelationship);
  }

private:
  /// Describes how closely a requirement and candidate match each other.
  ///
  /// The cases in this enum are arranged from worst match to best match, so
  /// the most severe mismatches are given lower values. This order should be
  /// the same as the order in which the problems are detected by
  /// \c matches() .
  enum class MatchOutcome : uint8_t {
    /// There is absolutely no reason to think these two members are connected
    /// to one another.
    NoRelationship,

    WrongExplicitObjCName,
    WrongSwiftName,
    WrongImplicitObjCName,
    WrongStaticness,
    WrongCategory,
    WrongDeclKind,
    WrongType,
    WrongWritability,
    WrongRequiredAttr,
    WrongForeignErrorConvention,
    WrongParameterOwnership,
    WrongSendability,
    WrongAvailability,

    Match,
    MatchWithExplicitObjCName,

    AnyRelationship = WrongExplicitObjCName,
  };

  /// A list of matches which all have the same outcome. The list only includes
  /// matches with the highest-ranked outcome ever inserted into it.
  struct BestMatchList {
    MatchOutcome currentOutcome;
    TinyPtrVector<ValueDecl *> matches;

    BestMatchList(MatchOutcome minimumOutcome = MatchOutcome::AnyRelationship)
        : currentOutcome(minimumOutcome), matches()
    {}

    void insert(ValueDecl *newMatch, MatchOutcome newOutcome) {
      // Does this match meet the bar to be included?
      if (currentOutcome > newOutcome)
        return;

      // Will this match raise the bar? If so, clear the old matches.
      if (currentOutcome < newOutcome) {
        currentOutcome = newOutcome;
        matches.clear();
      }

      if (!llvm::is_contained(matches, newMatch))
        matches.push_back(newMatch);
    }
  };

  void matchRequirementsAtThreshold(MatchOutcome threshold) {
    SmallString<32> scratch;

    // We want to diagnose both (a) many-requirements-for-one-candidate and
    // (b) many-candidates-for-one-requirement situations. We also want to
    // remove matched candidates and requirements from being considered in
    // future calls to this function, but we don't want them to change during
    // this call. So we perform three passes:
    //
    // 1. Loop through `this->candidates`. Find matching requirements from
    //    `this->requirements` and either add them to `matchesByRequirement`
    //    (a data structure where each requirement is paired with a list of
    //    candidates it matched), or diagnose (a).
    //
    // 2. Loop through `matchesByRequirement`, looking at the same declarations
    //    but with each requirement paired with a complete list of candidates
    //    it matched. Either diagnose (b), or diagnose any issues with the
    //    single match we found.
    //
    // 3. Remove all requirements and candidates matched by 1 and 2 (including
    //    ambiguous ones), so they are no longer matched when we try again at a
    //    lower threshold or diagnosed as unmatched.
    //
    // (We evaluate by candidate first and by requirement second because the
    // diagnostics for ambiguous candidates are better than the ones for
    // ambiguous requirements.)

    // Maps candidates to the list of requirements they matched, retaining only
    // the best matches.
    llvm::DenseMap<ValueDecl *, BestMatchList> matchesByRequirement;

    // Requirements and candidates that have been matched (even ambiguously) and
    // should be removed from our unmatched lists.
    llvm::SmallSetVector<ValueDecl *, 16> requirementsToRemove;
    llvm::SmallSetVector<ValueDecl *, 16> candidatesToRemove;

    // First, loop through unsatisfied candidates and try the requirements.
    for (const auto &pair : unmatchedCandidates) {
      auto &cand = pair.first;
      auto &candExplicitObjCName = pair.second;

      PrettyStackTraceDecl t1(
            "checking @objcImplementation matches to candidate", cand);
      BestMatchList matchedRequirements{threshold};

      for (ValueDecl *req : unmatchedRequirements) {
        PrettyStackTraceDecl t2("trying to match header requirement", req);

        auto outcome = matches(req, cand, candExplicitObjCName);
        matchedRequirements.insert(req, outcome);
      }

      if (matchedRequirements.matches.empty())
        continue;

      // We matched these requirements at least once, so we're definitely
      // removing them.
      requirementsToRemove.set_union(matchedRequirements.matches);

      if (matchedRequirements.matches.size() == 1) {
        // Note that this is BestMatchList::insert(), so it'll only keep the
        // matches with the best outcomes.
        matchesByRequirement[matchedRequirements.matches.front()]
          .insert(cand, matchedRequirements.currentOutcome);
        continue;
      }

      // Ambiguous match (many requirements match one candidate)
      diagnose(cand, diag::objc_implementation_multiple_matching_requirements,
                     cand);

      bool shouldOfferFix = !candExplicitObjCName;
      for (auto req : matchedRequirements.matches) {
        auto diag =
            diagnose(cand, diag::objc_implementation_one_matched_requirement,
                           req, getObjCName(req), shouldOfferFix,
                           getObjCName(req).getString(scratch));
        if (shouldOfferFix) {
          fixDeclarationObjCName(diag, cand, getObjCName(cand),
                                 getObjCName(req), /*ignoreImpliedName=*/true);
        }
      }

      // Schedule removal of this candidate now (since it won't be seen in the
      // next loop).
      candidatesToRemove.insert(cand);
    }

    // Now loop through requirements looking at the best candidate matches for
    // them.
    for (auto &pair : matchesByRequirement) {
      auto req = pair.first;

      // `cands` is a BestMatchList, so this is only the candidates with the
      // best outcome. If several candidates matched the requirement but some
      // had better outcomes than others, this will have already dropped the
      // worse-outcome ones.
      auto &cands = pair.second;

      // Schedule the removal of these candidates.
      candidatesToRemove.set_union(cands.matches);

      assert(!cands.matches.empty());
      if (cands.matches.size() == 1) {
        auto cand = cands.matches.front();
        diagnoseOutcome(cands.currentOutcome, req, cand,
                        unmatchedCandidates[cand]);
        continue;
      }

      // Ambiguous match (one requirement matches many candidates)
      auto reqIDC =
          cast<IterableDeclContext>(req->getDeclContext()->getAsDecl());
      auto ext =
          cast<ExtensionDecl>(reqIDC->getImplementationContext());
      diagnose(ext, diag::objc_implementation_multiple_matching_candidates,
                    req, getObjCName(req));

      for (auto cand : cands.matches) {
        bool shouldOfferFix = !unmatchedCandidates[cand];
        auto diag =
            diagnose(cand, diag::objc_implementation_candidate_impl_here,
                           cand, shouldOfferFix,
                           getObjCName(req).getString(scratch));

        if (shouldOfferFix) {
          fixDeclarationObjCName(diag, cand, getObjCName(cand),
                                 getObjCName(req), /*ignoreImpliedName=*/true);
        }
      }

      diagnose(req, diag::objc_implementation_requirement_here, req);
    }

    // Remove matched candidates and requirements from the unmatched lists.
    unmatchedRequirements.set_subtract(requirementsToRemove);
    for (auto cand : candidatesToRemove)
      unmatchedCandidates.erase(cand);
  }

  static bool areSwiftNamesEqual(DeclName lhs, DeclName rhs) {
    // Conflate `foo()` and `foo`. This allows us to diagnose
    // method-vs.-property mistakes more nicely.

    if (lhs.isCompoundName() && lhs.getArgumentNames().empty())
      lhs = lhs.getBaseName();

    if (rhs.isCompoundName() && rhs.getArgumentNames().empty())
      rhs = rhs.getBaseName();

    return lhs == rhs;
  }

  static MatchOutcome matchParamTypes(Type reqTy, Type implTy,
                                      ValueDecl *implDecl) {
    TypeMatchOptions matchOpts = {};
    // Try a plain type match.
    if (implTy->matchesParameter(reqTy, matchOpts))
      return MatchOutcome::Match;

    // Try to drop `@Sendable`.
    {
      auto ignoreSendable =
          matchOpts | TypeMatchFlags::IgnoreFunctionSendability;

      if (implTy->matchesParameter(reqTy, ignoreSendable))
        return MatchOutcome::WrongSendability;
    }

    if (implDecl) {
      // If the implementation type is IUO, try unwrapping it.
      if (auto unwrappedImplTy = implTy->getOptionalObjectType())
        return implDecl->isImplicitlyUnwrappedOptional() &&
                       unwrappedImplTy->matchesParameter(reqTy, matchOpts)
                   ? MatchOutcome::Match
                   : MatchOutcome::WrongType;
    }

    return MatchOutcome::WrongType;
  }

  /// The result of an '@c @implementation' function can be written as
  /// 'Unmanaged<T>' (or 'Unmanaged<T>?') when the header's result type imports
  /// as 'T' (or 'T?'). This lets the implementer take over the ownership
  /// transfer for the result, and is the only way to implement an unretained
  /// return for CF types.
  static bool matchesUnmanagedCResult(Type reqTy, Type implTy,
                                      ValueDecl *implDecl) {
    if (!implDecl || !implDecl->getAttrs().hasAttribute<CDeclAttr>())
      return false;

    if (auto reqObjectTy = reqTy->getOptionalObjectType()) {
      auto implObjectTy = implTy->getOptionalObjectType();
      if (!implObjectTy)
        return false;
      reqTy = reqObjectTy;
      implTy = implObjectTy;
    }

    if (!implTy->isUnmanaged() || !reqTy->isAnyClassReferenceType())
      return false;

    auto boundGenericType = implTy->getAs<NominalType>();
    if (!boundGenericType || boundGenericType->getGenericArgs().size() != 1)
      return false;

    return reqTy->matches(boundGenericType->getGenericArgs()[0], {});
  }

  static MatchOutcome matchTypes(Type reqTy, Type implTy, ValueDecl *implDecl) {
    TypeMatchOptions matchOpts = {};

    // Try a plain type match.
    if (reqTy->matches(implTy, matchOpts))
      return MatchOutcome::Match;

    // If the implementation type is optional, try unwrapping it.
    if (auto unwrappedImplTy = implTy->getOptionalObjectType())
      return implDecl->isImplicitlyUnwrappedOptional() &&
                     reqTy->matches(unwrappedImplTy, matchOpts)
                 ? MatchOutcome::Match
                 : MatchOutcome::WrongType;

    // Apply these rules to the result type and parameters if it's a function
    // type.
    if (auto funcReqTy = reqTy->getAs<AnyFunctionType>()) {
      if (auto funcImplTy = implTy->getAs<AnyFunctionType>()) {
        bool hasSendabilityMismatches = false;
        bool isMatch = funcReqTy->matchesFunctionType(
            funcImplTy, matchOpts, [=, &hasSendabilityMismatches]() -> bool {
              auto reqParams = funcReqTy->getParams();
              auto implParams = funcImplTy->getParams();
              if (reqParams.size() != implParams.size())
                return false;

              ParameterList *implParamList = nullptr;
              if (auto afd = dyn_cast<AbstractFunctionDecl>(implDecl))
                implParamList = afd->getParameters();

              for (auto i : indices(reqParams)) {
                const auto &reqParam = reqParams[i];
                const auto &implParam = implParams[i];

                auto outcome = matchParamTypes(
                    reqParam.getOldType(), implParam.getOldType(),
                    implParamList ? implParamList->get(i) : nullptr);

                if (outcome == MatchOutcome::WrongSendability)
                  hasSendabilityMismatches = true;

                if (outcome < MatchOutcome::WrongSendability)
                  return false;
              }

              if (matchesUnmanagedCResult(funcReqTy->getResult(),
                                          funcImplTy->getResult(), implDecl))
                return true;

              return matchTypes(funcReqTy->getResult(), funcImplTy->getResult(),
                                implDecl) == MatchOutcome::Match;
            });

        if (isMatch) {
          return hasSendabilityMismatches ? MatchOutcome::WrongSendability
                                          : MatchOutcome::Match;
        }

        return MatchOutcome::WrongType;
      }
    }

    return MatchOutcome::WrongType;
  }

  /// The importer drops the `T &` result of e.g. `operator+=`, but the
  /// implementation must still return it, as a pointer. Returns \p type, the
  /// imported type of \p decl, with that result restored.
  static Type restoreCxxOperatorResult(const ValueDecl *decl, Type type) {
    const auto *clangFD =
        dyn_cast_or_null<clang::FunctionDecl>(decl->getClangDecl());
    if (!clangFD || !clangFD->isOverloadedOperator() ||
        !clangFD->getReturnType()->isLValueReferenceType())
      return type;
    const auto *fnTy = type->getAs<AnyFunctionType>();
    if (!fnTy || !fnTy->getResult()->isVoid())
      return type;
    const auto *record = clangFD->getReturnType()->getPointeeCXXRecordDecl();
    if (!record)
      return type;
    const auto *referent = dyn_cast_or_null<NominalTypeDecl>(
        decl->getASTContext().getClangModuleLoader()->importDeclDirectly(
            record));
    if (!referent)
      return type;
    // A reference to a foreign reference type is the type itself.
    Type result = referent->getDeclaredInterfaceType();
    if (!result->isForeignReferenceType()) {
      auto kind = clangFD->getReturnType()->getPointeeType().isConstQualified()
                      ? PTK_UnsafePointer
                      : PTK_UnsafeMutablePointer;
      result = result->wrapInPointer(kind);
      if (!result)
        return type;
    }
    return FunctionType::get(fnTy->getParams(), {}, result, fnTy->getExtInfo());
  }

  static Type getMemberType(ValueDecl *decl) {
    Type type;
    if (auto fn = dyn_cast<AbstractFunctionDecl>(decl))
      if (fn->hasImplicitSelfDecl())
        // Strip off the uncurried `self` parameter.
        type = fn->getMethodInterfaceType();
    if (!type)
      type = decl->getInterfaceType();
    return restoreCxxOperatorResult(decl, type);
  }

  /// Whether \p param, at \p index of an implementation of \p req, is a cell.
  static bool isCellParameter(const ValueDecl *req, const ParamDecl *param,
                              unsigned index) {
    const auto *clangFD = dyn_cast_or_null<clang::FunctionDecl>(
        getCxxInterface(req)->getClangDecl());
    return clangFD && index < clangFD->getNumParams() &&
           importer::getCellParameterProjection(
               param->getInterfaceType(),
               clangFD->getParamDecl(index)->getType());
  }

  /// Returns \p type, the member type of an implementation of \p req, with
  /// each cell parameter replaced by the imported type of the parameter it
  /// spells.
  static Type projectCellParameters(const ValueDecl *req, Type type) {
    const auto *clangFD = dyn_cast_or_null<clang::FunctionDecl>(
        getCxxInterface(req)->getClangDecl());
    auto *fnTy = type->getAs<FunctionType>();
    if (!clangFD || !fnTy)
      return type;
    SmallVector<AnyFunctionType::Param, 4> params(fnTy->getParams());
    bool changed = false;
    for (auto [index, param] : llvm::enumerate(params)) {
      if (index >= clangFD->getNumParams())
        break;
      Type projected = importer::getCellParameterProjection(
          param.getOldType(), clangFD->getParamDecl(index)->getType());
      if (!projected)
        continue;
      param = param.withType(projected->getInOutObjectType())
                  .withFlags(param.getParameterFlags().withInOut(
                      projected->is<InOutType>()));
      changed = true;
    }
    if (!changed)
      return type;
    return FunctionType::get(params, fnTy->getYields(), fnTy->getResult(),
                             fnTy->getExtInfo());
  }

  /// Describes an availability mismatch between a requirement and a candidate
  /// that implements it.
  struct AvailabilityMismatch {
    /// The restriction that makes one of the two declarations unusable in
    /// contexts where the other one is usable.
    AvailabilityRestriction restriction;

    /// True if \c restriction applies to the candidate, false if it applies to
    /// the requirement.
    bool candidateIsLessAvailable;
  };

  /// Returns a description of the availability mismatch between \p req and
  /// \p cand, if there is one. The two must be equally available since the
  /// Swift declaration is reachable via calls to the Obj-C decl it implements.
  static std::optional<AvailabilityMismatch>
  getAvailabilityMismatch(ValueDecl *req, ValueDecl *cand) {
    auto &ctx = cand->getASTContext();
    if (ctx.LangOpts.DisableAvailabilityChecking)
      return std::nullopt;

    if (const auto *clangFD =
            dyn_cast_or_null<clang::FunctionDecl>(req->getClangDecl())) {
      // Member operators are imported unavailable in favor of synthesized Swift
      // operators; that doesn't apply to the C++ operator.
      if (clangFD->isOverloadedOperator() && req->isUnavailable())
        return std::nullopt;

      // A pure virtual method of a value type is imported unavailable, as it
      // has no implementation to call. Implementing it is diagnosed as such
      // once it matches.
      if (const auto *method = dyn_cast<clang::CXXMethodDecl>(clangFD))
        if (method->isPureVirtual() && req->isUnavailable())
          return std::nullopt;
    }

    std::optional<AvailabilityContext> baseRequirementAvailability;

    // Async functions cannot be any less available than Swift concurrency
    // support.
    if (cand->isAsync())
      baseRequirementAvailability = AvailabilityContext::forPlatformRange(
          ctx.getBackDeployedConcurrencyAvailability(/*ignoreMinOS=*/true),
          ctx);

    // A universally unavailable declaration may implement a universally
    // unavailable requirement.
    AvailabilityRestrictionFlags flags;
    flags |= AvailabilityRestrictionFlag::
        AllowUniversallyUnavailableInCompatibleContexts;

    if (auto restriction = getRequirementMatchAvailabilityRestriction(
            req, cand, flags, baseRequirementAvailability))
      return AvailabilityMismatch{*restriction,
                                  /*candidateIsLessAvailable=*/true};

    if (auto restriction =
            getRequirementMatchAvailabilityRestriction(cand, req, flags))
      return AvailabilityMismatch{*restriction,
                                  /*candidateIsLessAvailable=*/false};

    return std::nullopt;
  }

  MatchOutcome matchesImpl(ValueDecl *req, ValueDecl *cand,
                           ObjCSelector explicitObjCName) const {
    bool hasObjCNameMatch = getObjCName(req) == getObjCName(cand);
    bool hasSwiftNameMatch = areSwiftNamesEqual(req->getName(), cand->getName());

    // If neither the ObjC nor Swift names match, there's absolutely no reason
    // to think these two methods are related.
    if (!hasObjCNameMatch && !hasSwiftNameMatch)
      return MatchOutcome::NoRelationship;

    // There's at least some reason to treat these as matches.

    if (explicitObjCName && getObjCName(req) != explicitObjCName)
      return MatchOutcome::WrongExplicitObjCName;

    if (!hasSwiftNameMatch) {
      // A `@cxx` implementation is matched by its C++ name (given explicitly,
      // or its Swift base name), so its Swift name may differ from that of the
      // imported declaration, which the importer may have renamed.
      if (!cand->getAttrs().hasAttribute<CxxDeclAttr>())
        return MatchOutcome::WrongSwiftName;
    }

    if (!hasObjCNameMatch)
      return MatchOutcome::WrongImplicitObjCName;

    if (req->isInstanceMember() != cand->isInstanceMember())
      return MatchOutcome::WrongStaticness;

    // Check only applies to members of implementations, not implementations in
    // their own right.
    if (!cand->isObjCImplementation() &&
          getCategoryName(cand->getDeclContext()->getImplementedObjCContext())
               != getCategoryName(req->getDeclContext()))
      return MatchOutcome::WrongCategory;

    if (cand->getKind() != req->getKind())
      return MatchOutcome::WrongDeclKind;

    Type candTy = projectCellParameters(req, getMemberType(cand));
    auto matchTypesOutcome = matchTypes(getMemberType(req), candTy, cand);
    if (matchTypesOutcome == MatchOutcome::WrongType)
      return MatchOutcome::WrongType;

    if (auto reqVar = dyn_cast<AbstractStorageDecl>(req))
      if (reqVar->isSettable(nullptr) &&
            !cast<AbstractStorageDecl>(cand)->isSettable(nullptr))
        return MatchOutcome::WrongWritability;

    if (auto reqCtor = dyn_cast<ConstructorDecl>(req))
      if (reqCtor->isRequired() != cast<ConstructorDecl>(cand)->isRequired())
        return MatchOutcome::WrongRequiredAttr;

    if (auto reqAFD = dyn_cast<AbstractFunctionDecl>(req)) {
      auto candAFD = cast<AbstractFunctionDecl>(cand);
      if (reqAFD->getForeignErrorConvention() !=
          candAFD->getForeignErrorConvention())
        return MatchOutcome::WrongForeignErrorConvention;
      for (auto [index, params] : llvm::enumerate(llvm::zip(
               *reqAFD->getParameters(), *candAFD->getParameters()))) {
        auto [reqParam, candParam] = params;
        // A cell is passed as a `Ref`, by value.
        if (isCellParameter(req, candParam, index))
          continue;
        // In case the ObjC owership is unowned and the swift is owned, the ObjC
        // thunk will make the necessary adjustment.
        if (reqParam->getValueOwnership() != candParam->getValueOwnership() &&
            reqParam->getValueOwnership() != ValueOwnership::Default)
          return MatchOutcome::WrongParameterOwnership;
      }
    }

    if (getAvailabilityMismatch(req, cand))
      return MatchOutcome::WrongAvailability;

    // If we got here, everything matched. But at what quality?
    if (explicitObjCName)
      return MatchOutcome::MatchWithExplicitObjCName;

    // Sendable mismatches are downgraded to warnings because ObjC
    // declarations are `@preconcurrency`, we need to make sure
    // that there are no other problems before returning `WrongSendability`.
    if (matchTypesOutcome == MatchOutcome::WrongSendability)
      return MatchOutcome::WrongSendability;

    ASSERT(matchTypesOutcome == MatchOutcome::Match &&
           "unexpected matchTypes() return");

    return MatchOutcome::Match;
  }

  MatchOutcome matches(ValueDecl *req, ValueDecl *cand,
                       ObjCSelector explicitObjCName) const {
    // If the candidate we're considering is async, see if the requirement has
    // an async alternate and try to match against that instead.
    if (cand->isAsync())
      if (auto asyncAltReq = getAsyncAlternative(req))
        return matchesImpl(asyncAltReq, cand, explicitObjCName);

    return matchesImpl(req, cand, explicitObjCName);
  }

  /// A virtual method of a foreign reference type imports as a synthesized
  /// `__synthesizedVirtualCall_` thunk. Returns the underlying virtual method
  /// for such a thunk, and \p decl otherwise.
  static const ValueDecl *getCxxInterface(const ValueDecl *decl) {
    if (const auto *thunk = dyn_cast<FuncDecl>(decl))
      if (const auto *original = decl->getASTContext()
                                     .getClangModuleLoader()
                                     ->getOriginalForVirtualThunk(thunk))
        return original;
    return decl;
  }

  /// Extra validity checks for a successfully matched `@cxx @implementation`
  /// pair. Returns true if an error was diagnosed (the match is invalid).
  bool diagnoseInvalidCxxMatch(ValueDecl *req, ValueDecl *cand) {
    if (!cand->getAttrs().hasAttribute<CxxDeclAttr>())
      return false;

    // Every check below is about the underlying virtual method the
    // implementation will provide the body of.
    const Decl *interface = getCxxInterface(req);
    const auto *clangFD =
        dyn_cast_or_null<clang::FunctionDecl>(interface->getClangDecl());
    if (!clangFD)
      return false;

    StringRef cxxName = cast<ValueDecl>(interface)->getCDeclName();
    ArrayRef<ParamDecl *> params =
        cast<AbstractFunctionDecl>(cand)->getParameters()->getArray();
    // The entry point generated for a safe implementation is `@unsafe` when
    // the implementation is, and has its symbol. Both were checked on the
    // implementation.
    bool isPeer = cand->getCorrespondingSafeFFImpl() != nullptr;
    if (diagnoseCxxFuncDefined(clangFD, cand, cxxName) ||
        diagnoseCxxPureVirtual(clangFD, req, cand) ||
        diagnoseCxxMutatingMismatch(clangFD, req, cand) ||
        diagnoseCxxRValueReferences(clangFD, cand, cxxName) ||
        diagnoseCxxParamOwnership(clangFD, cand, cxxName, params) ||
        (!isPeer && diagnoseCxxRequiresUnsafe(clangFD, cand, cxxName, params)))
      return true;

    // A warning only.
    if (!isPeer)
      diagnoseReservedSymbolName(clangFD, cand);

    return false;
  }

  // The rules diagnoseInvalidCxxMatch checks follow, in order. A rule that
  // rejects the match returns true. `req` is the imported declaration of
  // `clangFD`; `params` are the implementation's parameters, one for each
  // parameter of `clangFD`. A safe implementation has none for a parameter
  // that is only a count, and the entry is null.

  /// A @cxx implementation must be the C++ function's one and only definition.
  /// Reject a match to a function that is already defined in the imported
  /// module (e.g. an inline definition in the header): the Swift body would be
  /// a second definition of the same symbol, violating the ODR.
  ///
  /// A function merely declared inline is rejected too: C++ requires an inline
  /// function to be defined in every TU that uses it, which a single external
  /// definition can never satisfy.
  ///
  /// constexpr implies inline and is called out by name.
  bool diagnoseCxxFuncDefined(const clang::FunctionDecl *clangFD,
                              ValueDecl *cand, StringRef cxxName) {
    if (!clangFD->isDefined() && !clangFD->isInlined())
      return false;

    unsigned reason = clangFD->isDefined() ? 0 : clangFD->isConstexpr() ? 2 : 1;
    diagnose(cand, diag::cxx_func_defined, cand, cxxName, reason);
    return true;
  }

  /// A pure virtual method's vtable slot never names its definition.
  bool diagnoseCxxPureVirtual(const clang::FunctionDecl *clangFD,
                              ValueDecl *req, ValueDecl *cand) {
    const auto *method = dyn_cast<clang::CXXMethodDecl>(clangFD);
    if (!method || !method->isPureVirtual())
      return false;

    diagnose(cand, diag::cxx_pure_virtual_unsupported, cand, method);
    auto *loader = req->getASTContext().getClangModuleLoader();
    diagnose(getCxxInterface(req), diag::cxx_pure_virtual_declared_here, method)
        .highlight({loader->importSourceLocation(method->getBeginLoc()),
                    loader->importSourceLocation(method->getEndLoc())});
    return true;
  }

  /// The importer maps a const method to a non-mutating Swift method and a
  /// non-const one to a `mutating` method (of a value type; the methods of a
  /// foreign reference type, a class, are never `mutating`). The implementation
  /// must agree with the imported declaration on this as on the rest of the
  /// signature.
  bool diagnoseCxxMutatingMismatch(const clang::FunctionDecl *clangFD,
                                   ValueDecl *req, ValueDecl *cand) {
    const auto *method = dyn_cast<clang::CXXMethodDecl>(clangFD);
    if (!method || !method->isInstance())
      return false;

    auto *reqFD = dyn_cast<FuncDecl>(req);
    auto *candFD = dyn_cast<FuncDecl>(cand);
    if (!reqFD || !candFD)
      return false;

    // A `self` that is a `Ref` of a cell agrees through the kind of cell.
    bool isConstCell;
    if (importer::getCellSelfRecord(cand->getDeclContext(), isConstCell)) {
      if (reqFD->isMutating() != isConstCell)
        return false;
      diagnose(cand, diag::cxx_cell_self_constness_mismatch, cand,
               !reqFD->isMutating(), req);
      return true;
    }

    if (reqFD->isMutating() == candFD->isMutating())
      return false;

    unsigned which = candFD->isMutating() ? 2 : method->isConst() ? 1 : 0;
    diagnose(cand, diag::cxx_mutating_mismatch, cand, which, req);
    return true;
  }

  /// RValue references are not supported: a `T &&` parameter imports as
  /// `consuming`, but the C++ caller destroys the referent after the call
  /// anyway, so a Swift body consuming the value would double-destroy it.
  bool diagnoseCxxRValueReferences(const clang::FunctionDecl *clangFD,
                                   ValueDecl *cand, StringRef cxxName) {
    bool usesRValueReferences =
        clangFD->getReturnType()->isRValueReferenceType() ||
        llvm::any_of(clangFD->parameters(), [](const auto *param) {
          return param->getType()->isRValueReferenceType();
        });
    if (!usesRValueReferences)
      return false;

    diagnose(cand, diag::cxx_rvalue_references_unsupported, cand, cxxName);
    return true;
  }

  /// A parameter's ownership must fit the C++ parameter: a `const T &` is
  /// `borrowing`, and a non-trivial class passed by value is neither
  /// `borrowing` nor `consuming`.
  bool diagnoseCxxParamOwnership(const clang::FunctionDecl *clangFD,
                                 ValueDecl *cand, StringRef cxxName,
                                 ArrayRef<ParamDecl *> params) {
    for (unsigned i = 0, n = params.size(); i != n; ++i) {
      auto *param = params[i];
      if (!param)
        continue;
      auto ownership = param->getValueOwnership();
      clang::QualType clangType = clangFD->getParamDecl(i)->getType();

      // A cell is passed as a `Ref`, by value.
      if (importer::getCellParameterProjection(param->getInterfaceType(),
                                               clangType))
        continue;

      // A `const T &` parameter is borrowed for the call, so the implementation
      // must spell it `borrowing`.
      if (clangType->isLValueReferenceType() &&
          clangType->getPointeeType().isConstQualified()) {
        if (ownership == ValueOwnership::Shared)
          continue;
        auto diag = diagnose(param->getStartLoc(),
                             diag::cxx_const_ref_param_requires_borrowing, cand,
                             cxxName, param);
        diag.highlight(param->getSourceRange());
        if (const auto *repr = param->getTypeRepr()) {
          if (const auto *ownershipRepr = dyn_cast<OwnershipTypeRepr>(repr))
            diag.fixItReplace(ownershipRepr->getSpecifierLoc(), "borrowing");
          else
            diag.fixItInsert(repr->getStartLoc(), "borrowing ");
        }
        return true;
      }

      // The C++ ABI decides whether the callee owns a non-trivial class passed
      // by value (it does not under Itanium, it does under Microsoft), so
      // `borrowing` and `consuming` each contradict one ABI.
      if ((ownership == ValueOwnership::Shared ||
           ownership == ValueOwnership::Owned) &&
          importer::isNonTrivialCxxRecord(param->getTypeInContext())) {
        diagnose(param->getStartLoc(), diag::cxx_param_ownership_unsupported,
                 cand, cxxName, param, ownership == ValueOwnership::Owned)
            .highlight(param->getSourceRange());
        return true;
      }
    }
    return false;
  }

  /// An lvalue reference parameter is implemented by an `inout` or a
  /// `borrowing` parameter, and the `this` of a method of a C++ value type by
  /// `self`. The optimizer assumes nothing else accesses them during the call,
  /// but C++ code may, e.g. through an aliasing reference or from a callback,
  /// so the implementation must be marked `@unsafe`. Two spellings are exempt:
  /// a foreign reference type, where the parameter or `self` is the object
  /// itself, and a `Ref` of a cell, which carries no such assumption.
  bool diagnoseCxxRequiresUnsafe(const clang::FunctionDecl *clangFD,
                                 ValueDecl *cand, StringRef cxxName,
                                 ArrayRef<ParamDecl *> params) {
    if (cand->getExplicitSafety() == ExplicitSafety::Unsafe)
      return false;

    const auto *method = dyn_cast<clang::CXXMethodDecl>(clangFD);
    bool isConstCell;
    bool selfNeedsUnsafe =
        method && method->isInstance() &&
        !isa<clang::CXXConstructorDecl>(method) && cand->isInstanceMember() &&
        !cand->getDeclContext()
             ->getSelfInterfaceType()
             ->isForeignReferenceType() &&
        !importer::getCellSelfRecord(cand->getDeclContext(), isConstCell);

    SmallVector<unsigned, 4> unsafeParams;
    for (unsigned i = 0, n = clangFD->getNumParams(); i != n; ++i) {
      const auto *clangParam = clangFD->getParamDecl(i);
      const auto *refType =
          clangParam->getType()->getAs<clang::LValueReferenceType>();
      if (!refType)
        continue;
      auto *param = params[i];
      if (refType->getPointeeType()->isRecordType() &&
          param->getInterfaceType()->isForeignReferenceType())
        continue;
      if (importer::getCellParameterProjection(param->getInterfaceType(),
                                               clangParam->getType()))
        continue;
      unsafeParams.push_back(i);
    }

    // `self` alone gets a warning in its own group, so that adopters can
    // control it. This is temporary, until existing implementations are
    // marked `@unsafe`.
    if (selfNeedsUnsafe || !unsafeParams.empty()) {
      SourceLoc insertLoc =
          cand->getAttributeInsertionLoc(/*forModifier=*/false);
      if (unsafeParams.empty())
        diagnose(cand, diag::cxx_self_requires_unsafe, cand, cxxName)
            .fixItInsert(insertLoc, "@unsafe ");
      else
        diagnose(cand, diag::cxx_references_require_unsafe, cand, cxxName)
            .fixItInsert(insertLoc, "@unsafe ");
      if (selfNeedsUnsafe) {
        const auto *fn = dyn_cast<FuncDecl>(cand);
        diagnose(cand, diag::cxx_self_aliasing, fn && fn->isMutating());
      }
    }

    auto *loader = cand->getASTContext().getClangModuleLoader();
    for (unsigned i : unsafeParams) {
      const auto *clangParam = clangFD->getParamDecl(i);
      auto *param = params[i];
      diagnose(param, diag::cxx_reference_param_aliasing, param,
               param->isInOut());
      diagnose(loader->importSourceLocation(clangParam->getLocation()),
               diag::cxx_reference_param_declared_here,
               clangParam->getIdentifier() != nullptr, clangParam)
          .highlight(SourceRange(
              loader->importSourceLocation(clangParam->getBeginLoc()),
              loader->importSourceLocation(clangParam->getEndLoc())));
    }

    // A warning for `self` alone does not reject the match.
    return !unsafeParams.empty();
  }

  /// The symbol this implementation will be emitted under must not be one the
  /// Swift runtime reserves (swift_retain etc.). Compute it the same way
  /// SILDeclRef's lowering will. ClangImporter::getMangledName yields asm
  /// labels (with a \01 literal symbol prefix), plain extern "C" names, and
  /// mangled symbols.
  void diagnoseReservedSymbolName(const clang::FunctionDecl *clangFD,
                                  ValueDecl *cand) {
    llvm::SmallString<64> symbolBuf;
    llvm::raw_svector_ostream os(symbolBuf);
    const auto *importer = static_cast<const ClangImporter *>(
        cand->getASTContext().getClangModuleLoader());
    importer->getMangledName(os, clangFD);
    StringRef symbol = os.str().ltrim('\01');
    if (!canDeclareSymbolName(symbol, cand->getModuleContext()))
      diagnose(cand, diag::reserved_runtime_symbol_name, symbol);
  }

  /// A matched `@cxx @implementation` is marked `override` exactly when the
  /// C++ method it implements overrides a method of a Swift superclass.
  void diagnoseCxxOverrideKeyword(ValueDecl *req, ValueDecl *cand) {
    if (!cand->getAttrs().hasAttribute<CxxDeclAttr>())
      return;

    auto *loader = cand->getASTContext().getClangModuleLoader();
    auto *overridden = loader->getOverriddenSuperclassMember(req);
    auto *overrideAttr = cand->getAttrs().getAttribute<OverrideAttr>();

    if (overridden && !overrideAttr) {
      diagnose(cand, diag::missing_override)
          .fixItInsert(cand->getStartLoc(), "override ");
      diagnose(getCxxInterface(overridden), diag::overridden_here);
      return;
    }

    if (!overridden && overrideAttr) {
      const auto *method = dyn_cast_or_null<clang::CXXMethodDecl>(
          getCxxInterface(req)->getClangDecl());
      if (method && method->size_overridden_methods() > 0)
        diagnose(cand, diag::cxx_override_attr_not_superclass, cand,
                 (*method->begin_overridden_methods())->getParent(),
                 cand->getDeclContext()->getSelfNominalTypeDecl())
            .fixItRemove(overrideAttr->getRange());
      else
        diagnose(cand, diag::cxx_override_attr_not_override, cand)
            .fixItRemove(overrideAttr->getRange());
      overrideAttr->setInvalid();
    }
  }

  /// Reject a matched `@c` or `@cxx @implementation` pair whose C or C++
  /// declaration returns a reference-counted foreign reference type at +0.
  /// Returns true if an error was diagnosed (the match is invalid).
  bool diagnoseUnretainedForeignResult(ValueDecl *req, ValueDecl *cand) {
    // The check is about the underlying virtual method.
    const Decl *interface = getCxxInterface(req);
    const auto *clangFD =
        dyn_cast_or_null<clang::FunctionDecl>(interface->getClangDecl());
    const auto *candFD = dyn_cast<FuncDecl>(cand);
    if (!clangFD || !candFD)
      return false;

    // The implementation is lowered with the result convention of the C or
    // C++ declaration (see getSILFunctionTypeForClangDecl), but its Swift
    // body always produces an owned (+1) value, which would leak against an
    // unretained (+0) result, or no annotation.
    // An immortal foreign reference type is never retained or released, so
    // its result convention does not matter.
    // TODO: Support returning a foreign reference type unretained.
    const auto *resultClass = candFD->getResultInterfaceType()
                                  ->lookThroughAllOptionalTypes()
                                  ->getClassDecl();
    if (!resultClass || !resultClass->hasRefCountingAnnotations())
      return false;
    if (importer::getOwnershipOfReturnedFRT(clangFD, cand->getASTContext()) ==
        ResultConvention::Owned)
      return false;

    bool isCxx = cand->getAttrs().hasAttribute<CxxDeclAttr>();
    unsigned reason =
        importer::ReturnOwnershipInfo(clangFD).hasReturnsUnretained ? 1 : 0;
    diagnose(cand, diag::cdecl_unretained_result_unsupported, cand, isCxx,
             cast<ValueDecl>(interface)->getCDeclName(), reason);
    return true;
  }

  /// Reject a `@c`, `@_cdecl` or `@objc` implementation of a function with
  /// C++ language linkage, which only `@cxx` can implement. Returns true if an
  /// error was diagnosed.
  bool diagnoseCxxFunctionWithoutCxxAttr(ValueDecl *req, ValueDecl *cand) {
    const auto *clangFD =
        dyn_cast_or_null<clang::FunctionDecl>(req->getClangDecl());
    if (!clangFD ||
        clangFD->getLanguageLinkage() != clang::CXXLanguageLinkage ||
        cand->getAttrs().hasAttribute<CxxDeclAttr>(/*AllowInvalid=*/true))
      return false;

    // In an extension of a C++ type or namespace the attribute itself is
    // already an error.
    if (!cand->getDeclContext()->isModuleScopeContext())
      return false;

    const DeclAttribute *langAttr =
        cand->getAttrs().getAttribute<CDeclAttr>(/*AllowInvalid=*/true);
    if (!langAttr)
      langAttr = cand->getAttrs().getAttribute<ObjCAttr>(/*AllowInvalid=*/true);
    if (!langAttr)
      return false;

    StringRef cxxName = req->getCDeclName();
    {
      auto diag = diagnose(cand, diag::cxx_func_requires_cxx_attr, cand,
                           langAttr, cxxName);
      // `@_cdecl` names the function with a string literal, which `@cxx`
      // does not take.
      bool isUnderscored =
          isa<CDeclAttr>(langAttr) && cast<CDeclAttr>(langAttr)->Underscored;
      if (cand->getASTContext().LangOpts.hasFeature(
              Feature::CxxImplementation) &&
          !isUnderscored && !langAttr->isImplicit() &&
          langAttr->getLocation().isValid())
        diag.fixItReplace(SourceRange(langAttr->getLocation()), "cxx");
    }
    diagnose(req, diag::cxx_func_cxx_linkage_here, cxxName, langAttr);
    return true;
  }

  void diagnoseOutcome(MatchOutcome outcome, ValueDecl *req, ValueDecl *cand,
                       ObjCSelector explicitObjCName) {
    // If the candidate was invalid, we've already diagnosed the likely cause of
    // the mismatch. Don't dogpile.
    if (hasInvalidLangAttr(cand)) {
      hasDiagnosed = true;
      return;
    }

    // Whether the signatures match does not matter for a function the
    // attribute cannot implement.
    if (diagnoseCxxFunctionWithoutCxxAttr(req, cand))
      return;

    // `@c @implementation` originals intentionally have a different
    // signature from the C header declaration (safe Swift types vs. unsafe C
    // ones). The macro-expanded peer is what actually satisfies the header.
    // Suppress mismatch diagnostics on the safe original so the user only
    // sees real problems.
    if (auto *candAFD = dyn_cast<AbstractFunctionDecl>(cand);
        candAFD && candAFD->isSafeFFImpl()) {
      switch (outcome) {
      case MatchOutcome::WrongType:
      case MatchOutcome::WrongSendability:
      case MatchOutcome::WrongParameterOwnership:
      case MatchOutcome::WrongWritability:
      case MatchOutcome::WrongForeignErrorConvention:
      case MatchOutcome::WrongSwiftName:
      case MatchOutcome::WrongImplicitObjCName:
      case MatchOutcome::WrongExplicitObjCName:
        hasDiagnosed = true;
        return;
      default:
        break;
      }
    }

    auto reqObjCName = getObjCName(req);

    switch (outcome) {
    case MatchOutcome::NoRelationship:
      llvm::report_fatal_error("trying to diagnoseOutcome a NoRelationship");
      return;

    case MatchOutcome::Match:
    case MatchOutcome::MatchWithExplicitObjCName:
      // Successful outcomes!
      if (diagnoseInvalidCxxMatch(req, cand) ||
          diagnoseUnretainedForeignResult(req, cand))
        return;
      diagnoseCxxOverrideKeyword(req, cand);
      // If this member will require a vtable entry, diagnose that now.
      diagnoseVTableUse(cand);
      // The storage matched, but its accessors may not have.
      diagnoseAccessorAvailability(req, cand);
      return;

    case MatchOutcome::WrongSendability: {
      auto concurrencyLevel = req->getASTContext().LangOpts.StrictConcurrencyLevel;

      DiagnosticBehavior behavior;
      switch (concurrencyLevel) {
      case StrictConcurrency::Complete:
        behavior = DiagnosticBehavior::Warning;
        break;

      case StrictConcurrency::Targeted:
      case StrictConcurrency::Minimal:
        behavior = DiagnosticBehavior::Ignore;
        break;
      }

      diagnose(cand, diag::objc_implementation_sendability_mismatch, cand,
               getMemberType(cand), getMemberType(req))
          .limitBehaviorWithPreconcurrency(behavior,
                                           /*preconcurrency*/ true);
      return;
    }

    case MatchOutcome::WrongImplicitObjCName:
    case MatchOutcome::WrongExplicitObjCName: {
      auto diag = diagnose(cand, diag::objc_implementation_wrong_objc_name,
                           getObjCName(cand), cand, reqObjCName);
      fixDeclarationObjCName(diag, cand, explicitObjCName, reqObjCName);
      return;
    }

    case MatchOutcome::WrongSwiftName: {
      auto diag = diagnose(cand, diag::objc_implementation_wrong_swift_name,
                           reqObjCName, req);
      fixDeclarationName(diag, cand, req->getName());
      if (!explicitObjCName) {
        // Changing the Swift name will probably change the implicitly-computed
        // ObjC name, so let's make that explicit.
        fixDeclarationObjCName(diag, cand, getObjCName(cand), reqObjCName,
                               /*ignoreImpliedName=*/true);
      }
      return;
    }

    case MatchOutcome::WrongStaticness: {
      auto diag =
          diagnose(cand, diag::objc_implementation_class_or_instance_mismatch,
                   cand, req);
      fixDeclarationStaticSpelling(diag, cand, getStaticSpelling(req));
      return;
    }

    case MatchOutcome::WrongCategory:
      diagnose(cand, diag::objc_implementation_wrong_category,
               cand, getCategoryName(req->getDeclContext()),
               getCategoryName(cand->getDeclContext()->
                                 getImplementedObjCContext()));
      return;

    case MatchOutcome::WrongDeclKind:
      diagnose(cand, diag::objc_implementation_wrong_decl_kind, cand, req);
      return;

    case MatchOutcome::WrongType:
      diagnose(cand, diag::objc_implementation_type_mismatch,
               cand, getMemberType(cand), getMemberType(req));
      return;

    case MatchOutcome::WrongParameterOwnership:
      diagnose(cand, diag::objc_implementation_ownership_mismatch, cand);
      return;

    case MatchOutcome::WrongWritability:
      diagnose(cand, diag::objc_implementation_must_be_settable, cand, req);
      return;

    case MatchOutcome::WrongRequiredAttr: {
      bool shouldBeRequired = cast<ConstructorDecl>(req)->isRequired();

      auto diag =
          diagnose(cand, diag::objc_implementation_required_attr_mismatch, cand,
                   req, shouldBeRequired);

      if (shouldBeRequired)
        diag.fixItInsert(cand->getAttributeInsertionLoc(/*forModifier=*/true),
                         "required ");
      else
        diag.fixItRemove(cand->getAttrs().getAttribute<RequiredAttr>()
                             ->getLocation());
      return;
    }

    case MatchOutcome::WrongForeignErrorConvention: {
      auto reqConv = cast<AbstractFunctionDecl>(req)->getForeignErrorConvention();
      auto candConv = cast<AbstractFunctionDecl>(cand)->getForeignErrorConvention();

      if (reqConv && !candConv)
        diagnose(cand,
                 diag::objc_implementation_candidate_has_error_convention,
                 cand);
      else if (!reqConv && candConv)
        diagnose(cand,
                 diag::objc_implementation_candidate_lacks_error_convention,
                 cand);
      else if (reqConv->getKind() != candConv->getKind())
        diagnose(cand,
                 diag::objc_implementation_mismatched_error_convention_kind,
                 cand, candConv->getKind(), reqConv->getKind());
      else if (reqConv->getErrorParameterIndex()
                  != candConv->getErrorParameterIndex())
        diagnose(cand,
                 diag::objc_implementation_mismatched_error_convention_index,
                 cand,
                 candConv->getErrorParameterIndex() + 1,
                 reqConv->getErrorParameterIndex() + 1);
      else if (reqConv->isErrorParameterReplacedWithVoid()
                  != candConv->isErrorParameterReplacedWithVoid())
        diagnose(cand,
                 diag::objc_implementation_mismatched_error_convention_void_param,
                 cand, candConv->isErrorParameterReplacedWithVoid());
      else if (reqConv->isErrorOwned() != candConv->isErrorOwned())
        diagnose(cand,
                 diag::objc_implementation_mismatched_error_convention_ownership,
                 cand, candConv->isErrorOwned());
      else
        // Catch-all; probably shouldn't happen.
        diagnose(cand,
                 diag::objc_implementation_mismatched_error_convention_other,
                 cand);

      return;
    }

    case MatchOutcome::WrongAvailability: {
      auto mismatch = getAvailabilityMismatch(req, cand);
      ASSERT(mismatch);

      diagnoseAvailabilityMismatch(req, cand, *mismatch);
      return;
    }
    }

    llvm_unreachable("Unknown MatchOutcome");
  }

  /// Diagnoses \p mismatch, an availability mismatch between the requirement
  /// \p req and the candidate \p cand that implements it.
  void diagnoseAvailabilityMismatch(ValueDecl *req, ValueDecl *cand,
                                    const AvailabilityMismatch &mismatch) {
    auto &ctx = cand->getASTContext();
    auto restriction = mismatch.restriction;
    auto domainAndRange = restriction.getDomainAndRange(ctx);
    auto domain = domainAndRange.getDomain();

    // If the candidate is the less available of the two, describe how it is
    // restricted; otherwise, describe how it must be restricted to match the
    // header.
    bool mustBe = !mismatch.candidateIsLessAvailable;

    bool hideDomainName = mustBe
                              ? domain.isUniversal()
                              : restriction.shouldHideDomainNameInDiagnostics();

    auto emit = [&]() -> InFlightDiagnostic {
      if (restriction.isUnavailable())
        return diagnose(
            cand, diag::objc_implementation_availability_mismatch_unavailable,
            cand, mustBe, hideDomainName, domain);

      return diagnose(
          cand,
          diag::objc_implementation_availability_mismatch_only_available_in,
          cand, mustBe, domain, domain.isVersioned(),
          domainAndRange.getRange());
    };

    {
      auto diag = emit();
      diag.warnUntilLanguageModeIf(
          shouldDowngradeAvailabilityMismatchDiag(
              domain, mismatch.candidateIsLessAvailable),
          LanguageMode::future);

      if (mustBe)
        addAvailabilityFixIt(diag, cand, restriction);
    }

    if (!mustBe)
      restriction.emitNoteForDecl(req);
  }

  /// Diagnoses the explicitly written accessors of \p cand whose availability
  /// does not match the corresponding accessor of the storage requirement
  /// \p req that it implements.
  ///
  /// Accessors are not matched against the header individually, but callers
  /// reach them through the declaration in the header, so the availability of
  /// the accessors must match.
  void diagnoseAccessorAvailability(ValueDecl *req, ValueDecl *cand) {
    auto *reqStorage = dyn_cast<AbstractStorageDecl>(req);
    auto *candStorage = dyn_cast<AbstractStorageDecl>(cand);
    if (!reqStorage || !candStorage)
      return;

    for (auto *candAccessor : candStorage->getAllAccessors()) {
      // Implicit accessors are synthesized with the availability of their
      // storage, so they can never mismatch on their own.
      if (candAccessor->isImplicit())
        continue;

      auto *reqAccessor =
          reqStorage->getAccessor(candAccessor->getAccessorKind());
      if (!reqAccessor)
        continue;

      if (auto mismatch = getAvailabilityMismatch(reqAccessor, candAccessor))
        diagnoseAvailabilityMismatch(reqAccessor, candAccessor, *mismatch);
    }
  }

  static Identifier getCategoryName(DeclContext *dc) {
    if (auto ED = dyn_cast<ExtensionDecl>(dc))
      return ED->getObjCCategoryName();
    return Identifier();
  }

  /// Is this member an `@optional` ObjC protocol requirement?
  static bool isOptionalObjCProtocolRequirement(ValueDecl *vd) {
    if (auto clangDecl = vd->getClangDecl()) {
      if (auto method = dyn_cast<clang::ObjCMethodDecl>(clangDecl))
        return method->isOptional();
      if (auto property = dyn_cast<clang::ObjCPropertyDecl>(clangDecl))
        return property->isOptional();
    }

    return false;
  }

public:
  void diagnoseUnmatchedRequirements() {
    auto ext = dyn_cast<ExtensionDecl>(decl);
    if (!ext)
      return;

    llvm::SmallString<128> stubs;
    llvm::raw_svector_ostream stubStream(stubs);

    unsigned numEmitted = 0;

    for (auto req : unmatchedRequirements) {
      // Ignore `@optional` protocol requirements.
      if (isOptionalObjCProtocolRequirement(req))
        continue;

      if (auto unavailableAttr = req->getUnavailableAttr()) {
        switch (unavailableAttr->getDomain().getKind()) {
        case AvailabilityDomain::Kind::Universal:
        case AvailabilityDomain::Kind::PackageDescription:
        case AvailabilityDomain::Kind::Embedded:
          // Requirements in these domains are either dropped entirely or
          // never expected to be seen.
          llvm_unreachable("bad domain kind");

        case AvailabilityDomain::Kind::SwiftLanguageMode:
        case AvailabilityDomain::Kind::StandaloneSwiftRuntime:
        case AvailabilityDomain::Kind::Platform:
          // Requirements that are unavailable on the current platform or in the
          // current language mode do not have to be implemented.
          // FIXME: [availability] Be stricter about these requirements.
          // Just because these requirements are unavailable to *this* Swift
          // module does not mean that the declaration is unreachable at
          // runtime.
          continue;

        case AvailabilityDomain::Kind::Custom:
          // A requirement that is unavailable in a custom domain can be
          // dynamically reachable at runtime.
          break;
        }
      }

      if (numEmitted == 0) {
        // Emit overall diagnostic for all the notes to attach to.
        diagnose(ext, diag::objc_implementation_missing_impls,
                 getCategoryName(req->getDeclContext()));
      }

      numEmitted += 1;

      // Emit different diagnostic if there's an async alternative.
      if (auto asyncAlternative = getAsyncAlternative(req)) {
        diagnose(ext, diag::objc_implementation_missing_impl_either,
                 asyncAlternative, req);
        req = asyncAlternative;
      } else {
        diagnose(ext, diag::objc_implementation_missing_impl, req);
      }

      // Append stub for this requirement into eventual fix-it.
      swift::printRequirementStub(req, ext, ext->getSelfInterfaceType(),
                                  ext->getStartLoc(), stubStream,
                                  /*objCAttr=*/true);
    }

    if (!stubs.empty()) {
      diagnose(ext, diag::objc_implementation_missing_impls_fixit, numEmitted)
        .fixItInsertAfter(ext->getBraces().Start, stubs);
    }
  }

  void diagnoseUnmatchedCandidates() {
    for (auto &pair : unmatchedCandidates) {
      auto cand = pair.first;

      // `isObjCMemberImplementation()` incorrectly returns true for required
      // inits that are overrides because checking in that accessor would create
      // a cycle between override computations and access control. Don't
      // diagnose such candidates.
      // FIXME: Refactor around this so these methods are never made candidates.
      if (auto ctor = dyn_cast<ConstructorDecl>(cand))
        if (ctor->isRequired() && !ctor->getOverriddenDecls().empty())
          continue;

      diagnose(cand, diag::member_of_objc_implementation_not_objc_or_final,
               cand, cand->getDeclContext()->getSelfClassDecl());

      if (canBeRepresentedInObjC(cand)) {
        auto diagnostic = diagnose(
            cand, diag::fixit_add_private_for_objc_implementation, cand);
        if (auto modifier = cand->getAttrs().getAttribute<AccessControlAttr>())
          diagnostic.fixItReplace(modifier->getRange(), "private");
        else
          diagnostic.fixItInsert(cand->getAttributeInsertionLoc(true),
                                 "private ");
      }

      // Initializers can't be 'final', but they can be '@nonobjc'
      bool suggestFinal = !isa<ConstructorDecl>(cand);
      diagnose(cand, diag::fixit_add_nonobjc_or_final_for_objc_implementation,
               cand, suggestFinal)
          .fixItInsert(cand->getAttributeInsertionLoc(suggestFinal),
                       suggestFinal ? "final " : "@nonobjc ");
    }
  }

  void diagnoseEarlyAdopterDeprecation() {
    // Only encourage use of @implementation for early adopters, and only when
    // there are no mismatches that they might be working around with it.
    if (hasDiagnosed || !getAttr()->isEarlyAdopter()
          || getAttr()->hasInvalidImplicitLangAttrs())
      return;

    auto diag = diagnose(getAttr()->getLocation(),
                         diag::objc_implementation_early_spelling_deprecated);
    diag.fixItReplace(getAttr()->getRangeWithAt(), "@implementation");

    ObjCSelector correctSelector(decl->getASTContext(), 0,
                                 {getAttr()->CategoryName});
    fixDeclarationObjCName(diag, decl, ObjCSelector(), correctSelector);
  }

  /// Notes at \p importedAFD the declaration \p expected that a safe
  /// implementation of it must match, `mutating` only if \p printMutating.
  void noteExpectedSafeFFImplDecl(const AbstractFunctionDecl *importedAFD,
                                  const FuncDecl *expected,
                                  bool printMutating = true) {
    ASTContext &ctx = importedAFD->getASTContext();
    std::string printed;
    llvm::raw_string_ostream os(printed);
    PrintOptions options = PrintOptions::printForDiagnostics(
        AccessLevel::Private, ctx.TypeCheckerOpts.PrintFullConvention);
    options.PrintAccess = false;
    // Keep the declaration on one line, so the note can quote it.
    options.PrintLongAttrsOnSeparateLines = false;
    options.PrintSelfAccessKindKeyword = printMutating;
    expected->print(os, options);
    ctx.Diags.diagnose(importedAFD, diag::implementation_safe_signature_here,
                       importedAFD, printed);
  }

  /// Checks that the safe `@c @implementation` this ObjCImplementationChecker
  /// was created for has the expected declaration of \p importedAFD, the
  /// imported C function it implements. Its parameters are not those of
  /// \p importedAFD, so matchRequirements() cannot compare the two. Returns
  /// true if an error was diagnosed.
  bool diagnoseSafeFFImplSignature(AbstractFunctionDecl *importedAFD) {
    auto *safeFD = cast<FuncDecl>(decl);
    ASTContext &ctx = safeFD->getASTContext();
    // Use ctx.Diags rather than this class's `diagnose`, which turns errors
    // into warnings for the early-adopter `@_objcImplementation` spelling. If
    // this check fails, no C entry point is generated, so a warning would leave
    // the C symbol missing until link time. This can use `diagnose` once that
    // spelling is rejected for SafeFFImpl (#95735).
    DiagnosticEngine &diags = ctx.Diags;
    FuncDecl *expected = evaluateOrDefault(
        ctx.evaluator,
        ExpectedSafeFFImplDeclRequest{importedAFD, /*isCxx=*/false}, nullptr);
    if (!expected) {
      diags.diagnoseWithNotes(
          diags.diagnose(getAttr()->getLocation(),
                         diag::implementation_safe_no_annotations, safeFD,
                         /*isCxx=*/false),
          [&] {
            diags.diagnose(importedAFD,
                           diag::implementation_safe_no_signature_here,
                           importedAFD);
          });
      return true;
    }

    // Each error has a note showing the expected declaration.
    auto noteExpected = [&] {
      noteExpectedSafeFFImplDecl(importedAFD, expected);
    };

    auto *safeParams = safeFD->getParameters();
    auto *expectedParams = expected->getParameters();
    if (safeParams->size() != expectedParams->size()) {
      diags.diagnoseWithNotes(
          diags.diagnose(safeFD, diag::implementation_safe_param_count_mismatch,
                         safeFD, safeParams->size(), expectedParams->size()),
          noteExpected);
      return true;
    }

    bool diagnosed = false;
    for (unsigned i = 0, n = safeParams->size(); i != n; ++i) {
      auto *safeParam = safeParams->get(i);
      auto *expectedParam = expectedParams->get(i);
      Type safeType = safeParam->getInterfaceType();
      Type expectedType = expectedParam->getInterfaceType();
      if (!safeType->isEqual(expectedType)) {
        diags.diagnoseWithNotes(
            diags.diagnose(safeParam,
                           diag::implementation_safe_param_type_mismatch,
                           safeFD, i + 1, safeType, expectedType),
            noteExpected);
        diagnosed = true;
        continue;
      }
      // The types can match while the parameter is passed differently, e.g. a
      // `MutableSpan` that must be `inout`.
      if (safeParam->getSpecifier() == expectedParam->getSpecifier())
        continue;
      diags.diagnoseWithNotes(
          diags.diagnose(
              safeParam, diag::implementation_safe_param_ownership_mismatch,
              safeFD, i + 1,
              getNameForParamSpecifier(safeParam->getSpecifier()),
              getNameForParamSpecifier(expectedParam->getSpecifier())),
          noteExpected);
      diagnosed = true;
    }

    // The generated entry point returns what the implementation returns.
    Type safeResult = safeFD->getResultInterfaceType();
    Type expectedResult = expected->getResultInterfaceType();
    if (!safeResult->isEqual(expectedResult)) {
      diags.diagnoseWithNotes(
          diags.diagnose(safeFD, diag::implementation_safe_result_type_mismatch,
                         safeFD, safeResult, expectedResult),
          noteExpected);
      diagnosed = true;
    }
    return diagnosed;
  }

  /// Diagnoses a safe implementation that has the name and type of a method
  /// of a superclass, because a call of it by name would be ambiguous. The
  /// safe implementation of a virtual method is skipped, since only its own
  /// entry point calls it.
  bool diagnoseSafeCxxSuperclassConflict(FuncDecl *cand, StringRef cxxName) {
    auto *classDecl = cand->getDeclContext()->getSelfClassDecl();
    if (!classDecl)
      return false;

    Type type = cand->getMethodInterfaceType();
    for (auto *superclass = classDecl->getSuperclassDecl(); superclass;
         superclass = superclass->getSuperclassDecl()) {
      for (auto *member : superclass->lookupDirect(cand->getName())) {
        auto *method = dyn_cast<FuncDecl>(member);
        if (!method || method->isStatic() != cand->isStatic() ||
            !method->getMethodInterfaceType()->isEqual(type) ||
            method->isSafeFFImplOfVirtualMethod())
          continue;
        diagnose(cand, diag::cxx_safe_impl_superclass_conflict, cand, cxxName,
                 superclass);
        diagnose(method, diag::decl_declared_here, method);
        return true;
      }
    }
    return false;
  }

  /// Checks the safe `@cxx` implementation this checker was created for
  /// against \p req, the C++ function it implements. Its parameters are not
  /// those of \p req, so matchRequirements() cannot compare the two. Returns
  /// true if an error was diagnosed.
  bool diagnoseSafeCxxImplementation(AbstractFunctionDecl *req) {
    auto *cand = cast<FuncDecl>(decl);
    ASTContext &ctx = cand->getASTContext();
    auto *loader = ctx.getClangModuleLoader();
    // A virtual method of a foreign reference type is imported as a thunk.
    // The method the thunk calls has the C++ declaration.
    const auto *interface = cast<AbstractFunctionDecl>(getCxxInterface(req));
    const auto *clangFD = cast<clang::FunctionDecl>(interface->getClangDecl());
    StringRef cxxName = interface->getCDeclName();

    // A `self` that is a `Ref` of a cell is the `this` pointer, so it is
    // never `mutating`.
    bool isConstCell;
    bool hasCellSelf =
        cand->isInstanceMember() &&
        importer::getCellSelfRecord(cand->getDeclContext(), isConstCell);

    // A function that has a definition or is pure virtual cannot be
    // implemented at all, whatever the implementation's signature.
    if (diagnoseCxxFuncDefined(clangFD, cand, cxxName) ||
        diagnoseCxxPureVirtual(clangFD, req, cand))
      return true;

    // The declaration a safe implementation of `req` must match.
    FuncDecl *expected = evaluateOrDefault(
        ctx.evaluator, ExpectedSafeFFImplDeclRequest{interface, /*isCxx=*/true},
        nullptr);
    if (!expected) {
      diagnose(getAttr()->getLocation(),
               diag::implementation_safe_no_annotations, cand, /*isCxx=*/true);
      diagnose(interface, diag::implementation_safe_no_signature_here,
               interface);
      return true;
    }

    // The generated entry point states no lifetime dependence, so it would not
    // match a C++ declaration that has one.
    // FIXME: Accept the dependence of an `inout` parameter on itself, which
    // the entry point has by default.
    if (interface->getInterfaceType()
            ->castTo<AnyFunctionType>()
            ->hasLifetimeDependencies()) {
      diagnose(cand, diag::implementation_safe_cannot_lower, cand,
               /*isCxx=*/true);
      return true;
    }

    auto highlightClangParam = [&](InFlightDiagnostic &&diag,
                                   const clang::ParmVarDecl *clangParam) {
      diag.highlight(
          SourceRange(loader->importSourceLocation(clangParam->getBeginLoc()),
                      loader->importSourceLocation(clangParam->getEndLoc())));
    };

    if (diagnoseCxxRValueReferences(clangFD, cand, cxxName))
      return true;

    Type expectedResult = expected->getResultInterfaceType();
    auto *candParams = cand->getParameters();
    auto *expectedParams = expected->getParameters();
    if (candParams->size() != expectedParams->size()) {
      diagnose(cand, diag::cxx_safe_impl_param_count_mismatch, cand, cxxName,
               expectedParams->size());
      noteExpectedSafeFFImplDecl(interface, expected, !hasCellSelf);
      return true;
    }

    bool mismatched = false;
    SmallVector<ParamDecl *, 8> params(clangFD->getNumParams(), nullptr);
    for (unsigned i = 0, n = expectedParams->size(); i != n; ++i) {
      auto *param = candParams->get(i);
      // The C++ parameter it stands for, itself or the pointer of a pointer
      // and its count.
      const auto *clangParam =
          cast<clang::ParmVarDecl>(expectedParams->get(i)->getClangDecl());
      unsigned importedIndex = clangParam->getFunctionScopeIndex();
      params[importedIndex] = param;

      const ParamDecl *importedParam =
          interface->getParameters()->get(importedIndex);
      Type expectedType = expectedParams->get(i)->getInterfaceType();
      bool isTransformed =
          !expectedType->isEqual(importedParam->getInterfaceType());
      clang::QualType clangType = clangParam->getType();
      bool isConstReference = clangType->isLValueReferenceType() &&
                              clangType->getPointeeType().isConstQualified();
      // A C++ reference that is not const imports as `inout`.
      bool isImportedInOut = importedParam->isInOut();

      bool hasType = param->getInterfaceType()->isEqual(expectedType);
      // A transformed parameter has the expected specifier, which is `inout`
      // for a mutable span. One that is not transformed is `inout` exactly
      // when the imported one is. The `@cxx` rules below check the rest of
      // its ownership, and `borrowing` for a const reference.
      auto expectedSpecifier = expectedParams->get(i)->getSpecifier();
      bool hasOwnership =
          isTransformed
              ? param->getSpecifier() == expectedSpecifier
              : isConstReference || param->isInOut() == isImportedInOut;
      if (hasType && hasOwnership)
        continue;
      mismatched = true;

      bool mustBeInout = isTransformed
                             ? expectedSpecifier == ParamSpecifier::InOut
                             : isImportedInOut;
      const auto *repr = param->getTypeRepr();
      const auto *ownershipRepr = dyn_cast_or_null<OwnershipTypeRepr>(repr);
      if (!hasType) {
        auto diag = diagnose(param, diag::cxx_safe_impl_param_type_mismatch,
                             cand, cxxName, param, expectedType);
        if (repr)
          diag.fixItReplace(repr->getSourceRange(), expectedType->getString());
      } else if (mustBeInout) {
        // A C++ reference has a diagnostic that says why.
        auto diag =
            isTransformed
                ? diagnose(param, diag::cxx_safe_impl_param_ownership_mismatch,
                           cand, cxxName, param, /*mustBe=*/true, "inout")
                : diagnose(param, diag::cxx_safe_impl_param_requires_inout,
                           cand, cxxName, param);
        if (ownershipRepr)
          diag.fixItReplace(ownershipRepr->getSpecifierLoc(), "inout");
        else if (repr)
          diag.fixItInsert(repr->getStartLoc(), "inout ");
      } else {
        auto diag =
            diagnose(param, diag::cxx_safe_impl_param_ownership_mismatch, cand,
                     cxxName, param, /*mustBe=*/false,
                     getNameForParamSpecifier(param->getSpecifier()));
        if (ownershipRepr)
          diag.fixItRemoveChars(ownershipRepr->getSpecifierLoc(),
                                ownershipRepr->getBase()->getStartLoc());
      }
      highlightClangParam(
          diagnose(loader->importSourceLocation(clangParam->getLocation()),
                   diag::cxx_safe_impl_param_declared_here,
                   clangParam->getIdentifier() != nullptr, clangParam),
          clangParam);
    }

    // The entry point returns what the implementation returns.
    if (!cand->getResultInterfaceType()->isEqual(expectedResult)) {
      diagnose(cand, diag::cxx_safe_impl_result_type_mismatch, cand, cxxName,
               expectedResult)
          .highlight(cand->getResultTypeSourceRange());
      noteExpectedSafeFFImplDecl(interface, expected, !hasCellSelf);
      mismatched = true;
    }
    if (mismatched)
      return true;

    if (auto mismatch = getAvailabilityMismatch(req, cand)) {
      diagnoseAvailabilityMismatch(req, cand, *mismatch);
      return true;
    }

    if (diagnoseCxxMutatingMismatch(clangFD, req, cand) ||
        diagnoseSafeCxxSuperclassConflict(cand, cxxName))
      return true;

    // `self` has default ownership, as in any `@cxx` implementation. That is
    // a rule of C++ representability, which is not checked for a safe
    // implementation.
    if (cand->isInstanceMember()) {
      auto selfAccess = cand->getSelfAccessKind();
      bool isConsuming = selfAccess == SelfAccessKind::Consuming ||
                         selfAccess == SelfAccessKind::LegacyConsuming;
      bool isMutatingRef =
          hasCellSelf && selfAccess == SelfAccessKind::Mutating;
      if (isConsuming || selfAccess == SelfAccessKind::Borrowing ||
          isMutatingRef) {
        diagnose(cand, diag::cxx_self_ownership_unsupported, cand,
                 isMutatingRef ? 2 : isConsuming);
        return true;
      }
    }

    if (diagnoseCxxParamOwnership(clangFD, cand, cxxName, params) ||
        diagnoseCxxRequiresUnsafe(clangFD, cand, cxxName, params))
      return true;
    diagnoseReservedSymbolName(clangFD, cand);
    if (diagnoseUnretainedForeignResult(req, cand))
      return true;
    diagnoseCxxOverrideKeyword(req, cand);
    return false;
  }
};
}

bool swift::diagnoseSafeFFImplSignature(AbstractFunctionDecl *safeAFD,
                                        AbstractFunctionDecl *importedAFD) {
  return ObjCImplementationChecker(safeAFD).diagnoseSafeFFImplSignature(
      importedAFD);
}

bool swift::diagnoseSafeCxxImplementation(AbstractFunctionDecl *safeAFD,
                                          AbstractFunctionDecl *importedAFD) {
  return ObjCImplementationChecker(safeAFD).diagnoseSafeCxxImplementation(
      importedAFD);
}

evaluator::SideEffect TypeCheckObjCImplementationRequest::
evaluate(Evaluator &evaluator, Decl *D) const {
  if (!ABIRoleInfo(D).providesAPI())
    return evaluator::SideEffect();

  PrettyStackTraceDecl trace("checking member implementations of", D);

  // FIXME: Because we check extension-by-extension, candidates and requirements
  // from different extensions are never compared, so we never get an
  // opportunity to emit `diag::objc_implementation_wrong_category`. We probably
  // need some kind of whole-module step where we compare all of the unmatched
  // candidates we considered to all unmatched requirements in the module, and
  // vice versa. The tricky bit is making sure we only diagnose for candidates
  // and requirements in our primary files!
  ObjCImplementationChecker checker(D);

  checker.matchRequirements();
  checker.diagnoseUnmatchedCandidates();
  checker.diagnoseUnmatchedRequirements();
  checker.diagnoseEarlyAdopterDeprecation();

  return evaluator::SideEffect();
}

/// Diagnose a '@c' or '@cxx' function that would define the retain or release
/// operation of a foreign reference type it also takes as a parameter or as
/// the receiver.
///
/// The C entry point retains and releases its foreign reference type
/// parameters and receiver, so such a function would call itself.
static void diagnoseForeignRefCountingOperation(FuncDecl *FD,
                                                DeclAttribute *attr) {
  auto cName = FD->getCDeclName();
  if (cName.empty())
    return;

  auto *loader = FD->getASTContext().getClangModuleLoader();
  if (!loader)
    return;

  SmallVector<std::pair<Type, bool>, 4> operands;
  if (FD->isInstanceMember())
    operands.emplace_back(FD->getDeclContext()->getSelfInterfaceType(),
                          /*isReceiver=*/true);
  for (auto *param : *FD->getParameters())
    operands.emplace_back(
        param->getInterfaceType()->lookThroughAllOptionalTypes(),
        /*isReceiver=*/false);

  for (auto [paramTy, isReceiver] : operands) {
    auto *classDecl = paramTy->getClassDecl();

    // Immortal foreign reference types have no retain/release to implement.
    if (!classDecl || !classDecl->hasRefCountingAnnotations())
      continue;

    auto *record =
        dyn_cast_or_null<clang::RecordDecl>(classDecl->getClangDecl());
    if (!record)
      continue;

    auto ops = loader->getForeignReferenceTypeOperations(record);
    for (auto [op, isRelease] : {std::make_pair(ops.first, false),
                                 std::make_pair(ops.second, true)}) {
      if (!op || !op->getIdentifier() || op->getName() != cName)
        continue;

      FD->diagnose(diag::cdecl_ref_counting_operation, attr, isRelease,
                   paramTy, isReceiver);
      return;
    }
  }
}

evaluator::SideEffect
TypeCheckForeignFunctionRequest::evaluate(Evaluator &evaluator,
                                        FuncDecl *FD,
                                        DeclAttribute *attr) const {
  auto &ctx = FD->getASTContext();

  // `@c @implementation` keeps the Swift function as a Swift symbol
  // and produces the C entry point through an `@_AddSafeFFImplPeer` peer macro
  // expansion. The peer (not this decl) is the one that must satisfy C
  // representability, so skip the full representability check on the safe
  // original to avoid spurious "cannot be marked '@c'" errors on intentionally
  // safe types like `Span`.
  //
  // The generated peer is nonetheless a plain `@c` function and cannot be
  // `async` or `throws`, so diagnose those here at the safe original's source
  // location -- otherwise the only error would surface inside the synthesized
  // peer buffer with no pointer back to the user's code.
  if (FD->isSafeFFImpl()) {
    if (FD->hasAsync())
      ctx.Diags.diagnose(attr->getLocation(), diag::attr_decl_async, attr, FD);
    else if (FD->hasThrows())
      ctx.Diags.diagnose(attr->getLocation(), diag::cdecl_throws, attr);
    return {};
  }

  auto lang = FD->getCDeclKind();
  assert(lang && "missing @c/@cxx/@objc?");
  // Diagnose with the spelling that requested the export. @objc on a
  // top-level function (SE-0495) checks Objective-C representability like
  // @_cdecl.
  ObjCReason reason = [&] {
    if (auto objcAttr = dyn_cast<ObjCAttr>(attr))
      return objCReasonForObjCAttr(objcAttr);
    if (*lang == ForeignLanguage::Cxx)
      return ObjCReason(ObjCReason::ExplicitlyCxxDecl, attr);
    auto kind = lang == ForeignLanguage::ObjectiveC
                        ? ObjCReason::ExplicitlyUnderscoreCDecl
                        : ObjCReason::ExplicitlyCDecl;
    return ObjCReason(kind, attr);
  }();

  std::optional<ForeignAsyncConvention> asyncConvention;
  std::optional<ForeignErrorConvention> errorConvention;
  if (isRepresentableInLanguage(FD, reason, asyncConvention, errorConvention)) {
    if (FD->hasAsync()) {
      FD->setForeignAsyncConvention(*asyncConvention);
      ctx.Diags.diagnose(attr->getLocation(), diag::attr_decl_async,
                         attr, FD);
    } else if (FD->hasThrows()) {
      FD->setForeignErrorConvention(*errorConvention);
      ctx.Diags.diagnose(attr->getLocation(), diag::cdecl_throws,
                         attr);
    }

    // For @cxx, async/throws are hard errors that also invalidate the
    // attribute so downstream matching diagnostics do not pile on.
    if (*lang == ForeignLanguage::Cxx && (FD->hasAsync() || FD->hasThrows())) {
      reason.setAttrInvalid();
    } else {
      // Check whether this is an infinitely-recursive foreign reference
      // counting operation.
      diagnoseForeignRefCountingOperation(FD, attr);
    }
  } else {
    reason.setAttrInvalid();
  }
  return {};
}

evaluator::SideEffect
TypeCheckCDeclEnumRequest::evaluate(Evaluator &evaluator,
                                    EnumDecl *ED,
                                    CDeclAttr *attr) const {
  // Apply @objc's logic.
  isEnumObjC(ED, attr);
  return {};
}
