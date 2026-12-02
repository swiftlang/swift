//===--- TypeCheckCaptures.cpp - Capture Analysis -------------------------===//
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
// This file implements computing capture info for closure expressions and named
// local functions.
//
//===----------------------------------------------------------------------===//

#include "TypeCheckConcurrency.h"
#include "TypeChecker.h"
#include "TypeCheckObjC.h"
#include "swift/AST/ASTWalker.h"
#include "swift/AST/Decl.h"
#include "swift/AST/Expr.h"
#include "swift/AST/ForeignErrorConvention.h"
#include "swift/AST/GenericSignature.h"
#include "swift/AST/Initializer.h"
#include "swift/AST/ParameterList.h"
#include "swift/AST/PrettyStackTrace.h"
#include "swift/AST/SourceFile.h"
#include "swift/AST/TypeCheckRequests.h"
#include "swift/AST/TypeWalker.h"
#include "swift/AST/Types.h"
#include "swift/Basic/Assertions.h"
#include "swift/Basic/Defer.h"
#include "llvm/ADT/SmallPtrSet.h"
#include "llvm/Support/Casting.h"
using namespace swift;

namespace {

class FindCapturedVars : public ASTWalker {
  ASTContext &Context;
  SmallVector<CapturedValue, 4> Captures;
  llvm::SmallDenseMap<ValueDecl*, unsigned, 4> captureEntryNumber;

  /// Opened element environments introduced by `for ... in repeat`
  /// statements.
  llvm::SetVector<GenericEnvironment *> VisitingForEachEnv;

  /// Opened element environments introduced by `repeat` expressions.
  llvm::SetVector<GenericEnvironment *> VisitingPackExpansionEnv;

  /// A set of local generic environments we've encountered that were not
  /// in the above stack; those are the captures.
  ///
  /// Once we can capture opened existentials, opened existential environments
  /// can go here too.
  llvm::SetVector<GenericEnvironment *> CapturedEnvironments;

  /// The captured types.
  SmallVector<CapturedType, 4> CapturedTypes;
  llvm::SmallDenseMap<CanType, unsigned, 4> CapturedTypeEntryNumber;

  /// The values that have consuming uses in the closure.
  llvm::SmallPtrSet<ValueDecl *, 1> ConsumedValues;

  /// The values whose consumed captures were diagnosed because this closure
  /// can't own them.
  llvm::SmallPtrSet<ValueDecl *, 1> DiagnosedOwnedCaptures;
  /// The non-Transferable values whose captures were diagnosed because this
  /// Transferable closure can't capture them.
  llvm::SmallPtrSet<ValueDecl *, 1> DiagnosedNonTransferableCaptures;

  SourceLoc GenericParamCaptureLoc;
  SourceLoc DynamicSelfCaptureLoc;
  DynamicSelfType *DynamicSelf = nullptr;
  OpaqueValueExpr *OpaqueValue = nullptr;
  SourceLoc CaptureLoc;
  DeclContext *CurDC;
  bool NoEscape, ObjC;
  /// Whether calling this function consumes it, which lets its body consume
  /// captures.
  bool IsCallConsuming;
  /// Whether calling this function cannot cross an isolation boundary.
  bool NonTransferable;
  /// Whether this function can be destroyed without running, which is true
  /// for every function except an exactly-once closure.
  bool IsDeinitable;
  bool HasGenericParamCaptures;
  bool HasUsesOfCurrentIsolation = false;
  // True if needs to capture the surrounding context's isolation
  bool NeedsImplicitIsolationCapture = false;

public:
  FindCapturedVars(SourceLoc CaptureLoc, DeclContext *CurDC, bool NoEscape,
                   bool NonTransferable, bool ObjC, bool IsGenericFunction,
                   bool IsCallConsuming, bool IsDeinitable = true)
      : Context(CurDC->getASTContext()), CaptureLoc(CaptureLoc), CurDC(CurDC),
        NoEscape(NoEscape), ObjC(ObjC), IsCallConsuming(IsCallConsuming),
        NonTransferable(NonTransferable), IsDeinitable(IsDeinitable),
        HasGenericParamCaptures(IsGenericFunction) {}

  CaptureInfo getCaptureInfo() const {
    DynamicSelfType *dynamicSelfToRecord = nullptr;

    // Only local functions capture dynamic 'Self'.
    if (CurDC->getParent()->isLocalContext()) {
      if (DynamicSelfCaptureLoc.isValid())
        dynamicSelfToRecord = DynamicSelf;
    }

    OptionSet<CaptureInfo::Flags> flags;
    if (HasGenericParamCaptures)
      flags |= CaptureInfo::Flags::HasGenericParamCaptures;
    if (NeedsImplicitIsolationCapture)
      flags |= CaptureInfo::Flags::NeedsImplicitIsolationCapture;

    return CaptureInfo(Context, Captures, dynamicSelfToRecord, OpaqueValue,
                       flags, CapturedEnvironments.getArrayRef(),
                       CapturedTypes);
  }

  bool hasUsesOfCurrentIsolation() const {
    return HasUsesOfCurrentIsolation;
  }

  void setNeedsImplicitIsolationCapture() {
    NeedsImplicitIsolationCapture = true;
  }

  bool hasGenericParamCaptures() const {
    return HasGenericParamCaptures;
  }

  SourceLoc getGenericParamCaptureLoc() const {
    return GenericParamCaptureLoc;
  }

  SourceLoc getDynamicSelfCaptureLoc() const {
    return DynamicSelfCaptureLoc;
  }

  /// Check if the type of an expression references any generic
  /// type parameters, or the dynamic Self type.
  ///
  /// Note that we do not need to distinguish inner from outer generic
  /// parameters here -- if a local function has its own inner parameter
  /// list, it also implicitly captures outer parameters, even if they're
  /// not used anywhere inside the body.
  void checkType(Type type, SourceLoc loc) {
    if (!type)
      return;

    // We want to look through type aliases here.
    type = type->getCanonicalType();
    
    class TypeCaptureWalker : public TypeWalker {
      bool ObjC;
      std::function<void(Type)> Callback;
    public:
      explicit TypeCaptureWalker(bool ObjC,
                                 std::function<void(Type)> callback)
        : ObjC(ObjC), Callback(std::move(callback)) {}
    
      Action walkToTypePre(Type ty) override {
        Callback(ty);
        // Pseudogeneric classes don't use their generic parameters so we
        // don't need to visit them.
        if (ObjC) {
          if (auto clazz = dyn_cast_or_null<ClassDecl>(ty->getAnyNominal())) {
            if (clazz->isTypeErasedGenericClass()) {
              return Action::SkipNode;
            }
          }
        }
        return Action::Continue;
      }
    };
    // If the type contains dynamic 'Self', conservatively assume we will
    // need 'Self' metadata at runtime. We could generalize the analysis
    // used below for usages of generic parameters in Objective-C
    // extensions, and re-use it here.
    //
    // For example, forming an existential from a value of type 'Self'
    // does not need the dynamic 'Self' type -- the static type will
    // suffice. Also, just passing around a value of type 'Self' does
    // not need metadata either, since it is represented as a single
    // retainable pointer. Similarly stored property access does not
    // need it, etc.
    if (type->hasDynamicSelfType()) {
      type.walk(TypeCaptureWalker(ObjC, [&](Type t) {
        if (auto *dynamicSelf = t->getAs<DynamicSelfType>()) {
          if (DynamicSelfCaptureLoc.isInvalid()) {
            DynamicSelfCaptureLoc = loc;
            DynamicSelf = dynamicSelf;
          }
        }
      }));
    }

    // Note that we're using a generic type.
    auto recordUseOfGenericType = [&](Type type) {
      if (!HasGenericParamCaptures) {
        GenericParamCaptureLoc = loc;
        HasGenericParamCaptures = true;
      }

      auto [insertionPos, inserted] = CapturedTypeEntryNumber.insert(
          {type->getCanonicalType(), CapturedTypes.size()});
      if (inserted) {
        CapturedTypes.push_back(CapturedType(type, loc));
      } else if (CapturedTypes[insertionPos->second].getLoc().isInvalid()) {
        CapturedTypes[insertionPos->second] = CapturedType(type, loc);
      }
    };

    // Similar to dynamic 'Self', IRGen doesn't really need type metadata
    // for class-bound archetypes in nearly as many cases as with opaque
    // archetypes.
    //
    // Perhaps this entire analysis should happen at the SILGen level,
    // instead, but even there we don't really have enough information to
    // perform it accurately.
    if (type->hasArchetype() || type->hasTypeParameter()) {
      type.walk(TypeCaptureWalker(ObjC, [&](Type t) {
        // Record references to element archetypes that were bound
        // outside the body of the current closure.
        if (auto *element = t->getAs<ElementArchetypeType>()) {
          auto *env = element->getGenericEnvironment();
          if (VisitingForEachEnv.count(env) == 0 &&
              VisitingPackExpansionEnv.count(env) == 0)
            CapturedEnvironments.insert(env);
        }

        if (t->is<PrimaryArchetypeType>() ||
            t->is<PackArchetypeType>() ||
            t->is<GenericTypeParamType>()) {
          recordUseOfGenericType(t);
        }
      }));
    }

    if (auto *gft = type->getAs<GenericFunctionType>()) {
      TypeCaptureWalker walker(ObjC, [&](Type t) {
        if (t->is<GenericTypeParamType>())
          recordUseOfGenericType(t);
      });

      for (const auto &param : gft->getParams())
        param.getPlainType().walk(walker);

      gft->getResult().walk(walker);
    }
  }

  /// Add the specified capture to the closure's capture list, diagnosing it
  /// if invalid.
  void addCapture(CapturedValue capture) {
    auto VD = capture.getDecl();
    if (!VD) {
      Captures.push_back(capture);
      return;
    }

    if (auto var = dyn_cast<VarDecl>(VD)) {
      // `async let` variables cannot currently be captured.
      if (var->isAsyncLet()) {
        Context.Diags.diagnose(capture.getLoc(), diag::capture_async_let_not_supported);
        return;
      }
    }

    // Check to see if we already have an entry for this decl.
    unsigned &entryNumber = captureEntryNumber[VD];
    if (entryNumber == 0) {
      Captures.push_back(capture);
      entryNumber = Captures.size();
    } else {
      // If this already had an entry in the capture list, make sure to merge
      // the information together.  If one is noescape but the other isn't,
      // then the result is escaping.
      auto existing = Captures[entryNumber-1];
      unsigned flags = existing.getFlags() & capture.getFlags();
      // One consuming use makes the capture consuming.
      if (existing.isConsumed() || capture.isConsumed())
        flags |= CapturedValue::IsConsumed;
      capture = CapturedValue(VD, flags, existing.getLoc());
      Captures[entryNumber-1] = capture;
    }

    checkOwnedCapture(capture);
    checkCaptureTransferability(capture);

    // Visit the type of the capture, if it isn't a class reference, since
    // we'd need the metadata to do so.
    if (!ObjC
            || !isa<VarDecl>(VD)
            || !cast<VarDecl>(VD)->getTypeInContext()->hasRetainablePointerRepresentation())
      checkType(VD->getInterfaceType(), VD->getLoc());
  }

  LazyInitializerWalking getLazyInitializerWalkingBehavior() override {
    // Captures for lazy initializers are computed as part of the parent
    // accessor.
    return LazyInitializerWalking::InAccessor;
  }

  MacroWalking getMacroWalkingBehavior() const override {
    return MacroWalking::Expansion;
  }

  PreWalkResult<Expr *> walkToPackElementExpr(PackElementExpr *PEE) {
    // A pack element reference expression like `each t` or `each f()`
    // expands within the innermost pack expansion expression. If there
    // isn't one, it's from an outer function, so we record the capture.
    if (!VisitingPackExpansionEnv.empty())
      return Action::Continue(PEE);

    unsigned Flags = 0;

    // If the closure is noescape, then we can capture the pack element
    // as noescape.
    if (NoEscape)
      Flags |= CapturedValue::IsNoEscape;

    addCapture(CapturedValue(PEE, Flags));
    return Action::SkipChildren(PEE);
  }

  PreWalkResult<Expr *> walkToDeclRefExpr(DeclRefExpr *DRE) {
    auto *D = DRE->getDecl();

    // HACK: $interpolation variables are seen as needing to be captured. 
    // The good news is, we literally never need to capture them, so we 
    // can safely ignore them.
    // FIXME(TapExpr): This is probably caused by the scoping 
    // algorithm's ignorance of TapExpr. We should fix that.
    if (D->getBaseName() == Context.Id_dollarInterpolation)
      return Action::SkipNode(DRE);

    // DC is the DeclContext where D was defined
    // CurDC is the DeclContext where D was referenced
    auto DC = D->getDeclContext();

    // Capture the generic parameters of the decl, unless it's a
    // local declaration in which case we will pick up generic
    // parameter references transitively.
    if (!DC->isLocalContext()) {
      if (!ObjC || !D->isObjC() || isa<ConstructorDecl>(D)) {
        if (auto subMap = DRE->getDeclRef().getSubstitutions()) {
          for (auto type : subMap.getReplacementTypes()) {
            checkType(type, DRE->getLoc());
          }
        }
      }
    }

    // Don't "capture" type definitions at all.
    if (isa<TypeDecl>(D))
      return Action::SkipNode(DRE);

    // A local reference is not a capture.
    if (CurDC == DC || isa<TopLevelCodeDecl>(CurDC))
      return Action::SkipNode(DRE);

    auto TmpDC = CurDC;
    while (TmpDC != nullptr) {
      // Variables defined inside TopLevelCodeDecls are semantically
      // local variables. If the reference is not from the top level,
      // we have a capture.
      if (isa<TopLevelCodeDecl>(DC) &&
          (isa<SourceFile>(TmpDC) || isa<TopLevelCodeDecl>(TmpDC)))
        break;

      if (TmpDC == DC)
        break;

      // The initializer of a lazy property will eventually get
      // recontextualized into it, so treat it as if it's already there.
      if (auto init = dyn_cast<PatternBindingInitializer>(TmpDC)) {
        if (auto lazyVar = init->getInitializedLazyVar()) {
          // If we have a getter with a body, we're already re-parented
          // everything so pretend we're inside the getter.
          if (auto getter = lazyVar->getAccessor(AccessorKind::Get)) {
            if (getter->getBody(/*canSynthesize=*/false)) {
              TmpDC = getter;
              continue;
            }
          }
        }
      }

      // We have an intervening nominal type context that is not the
      // declaration context, and the declaration context is not global.
      // This is not supported since nominal types cannot capture values.
      if (auto NTD = dyn_cast<NominalTypeDecl>(TmpDC)) {
        // Allow references to local functions from inside methods of a
        // local type, because if the local function has captures, we'll
        // diagnose them in SILGen. It's a bit unfortunate that we can't
        // ban this outright, but people rely on code like this working:
        //
        // do {
        //   func local() {}
        //   class C {
        //     func method() { local() }
        //   }
        // }
        if (!isa<FuncDecl>(D)) {
          if (DC->isLocalContext()) {
            Context.Diags.diagnose(DRE->getLoc(),
                                   diag::capture_across_type_decl, NTD, D);

            NTD->diagnose(diag::kind_declared_here,
                          DescriptiveDeclKind::Type);

            D->diagnose(diag::decl_declared_here, D);
            return Action::SkipNode(DRE);
          }
        }
      }

      TmpDC = TmpDC->getParent();
    }

    // We walked all the way up to the root without finding the declaration,
    // so this is not a capture.
    if (TmpDC == nullptr)
      return Action::SkipNode(DRE);

    // Only capture var decls at global scope.  Other things can be captured
    // if they are local.
    if (!isa<VarDecl>(D) && !D->isLocalCapture())
      return Action::SkipNode(DRE);

    // We're going to capture this, compute flags for the capture.
    unsigned Flags = 0;

    // If this is a direct reference to underlying storage, then this is a
    // capture of the storage address - not a capture of the getter/setter.
    if (auto var = dyn_cast<VarDecl>(D)) {
      if (var->isAccessedViaPhysicalStorage(
              DRE->getAccessSemantics(),
              var->supportsMutation() ? AccessKind::ReadWrite
                                      : AccessKind::Read,
              CurDC->getParentModule(), CurDC->getResilienceExpansion()))
        Flags |= CapturedValue::IsDirect;

      if (IsCallConsuming && var->isSendingCapture())
        Flags |= CapturedValue::IsSending;
    }

    // If the closure is noescape, then we can capture the decl as noescape.
    if (NoEscape)
      Flags |= CapturedValue::IsNoEscape;

    if (IsCallConsuming && ConsumedValues.count(D) && canOwnCapture(D))
      Flags |= CapturedValue::IsConsumed;

    addCapture(CapturedValue(D, Flags, DRE->getStartLoc()));

    // Check is the local function captures and isolated parameter, and if so
    // propagate it up.
    if (auto *F = dyn_cast<FuncDecl>(D)) {
      auto isolation = getActorIsolation(F);

      if (isolation.isActorInstanceIsolated() &&
          isolation.isActorInstanceForCapture()) {
        addCapture(CapturedValue(isolation.getActorInstance(), Flags,
                                 DRE->getStartLoc()));
      }
    }

    return Action::SkipNode(DRE);
  }

  /// A closure owns the captures that it consumes, and destroying a closure
  /// destroys what it owns. Therefore a closure that can be destroyed without
  /// running can't own a non-Deinitable value.
  void checkOwnedCapture(const CapturedValue &capture) {
    if (!IsDeinitable || !capture.isConsumed())
      return;

    // Capture list entries are diagnosed where they're declared.
    auto *var = dyn_cast_or_null<VarDecl>(capture.getDecl());
    if (!var || !var->hasInterfaceType() || var->isCaptureList())
      return;

    auto type = var->getTypeInContext();
    if (type->hasError() || type->isDeinitable())
      return;

    if (DiagnosedOwnedCaptures.insert(var).second) {
      Context.Diags.diagnose(capture.getLoc(),
                             diag::deinitable_closure_nondeinitable_capture,
                             /*captureList=*/0, var, type);
    }
  }

  /// A Transferable closure cannot capture non-Transferable values.
  void checkCaptureTransferability(const CapturedValue &capture) {
    // ~Transferable closure can capture both Transferable and ~Transferable
    // values.
    if (NonTransferable)
      return;

    // Capture list entries are diagnosed where they're declared.
    auto *var = dyn_cast_or_null<VarDecl>(capture.getDecl());
    if (!var || !var->isLocalCapture() || !var->hasInterfaceType())
      return;

    // The owning closure's capture list entries are diagnosed separately.
    if (auto *captureList = var->getParentCaptureList()) {
      if (captureList->getClosureBody() == CurDC)
        return;
    }

    auto type = var->getTypeInContext();
    if (type->hasError() || type->isTransferable())
      return;

    if (DiagnosedNonTransferableCaptures.insert(var).second) {
      Context.Diags
          .diagnose(capture.getLoc(),
                    diag::non_transferable_capture_in_transferable_closure, var)
          .limitBehaviorWithPreconcurrency(
              DiagnosticBehavior::Warning,
              isNonTransferableOnlyByPreconcurrency(type, CurDC));
    }
  }

  void propagateCaptures(CaptureInfo captureInfo, SourceLoc loc) {
    // E.g. an async defer that captures the actor it must execute on,
    // necessarily also will use it.
    if (captureInfo.needsImplicitIsolationCapture())
      HasUsesOfCurrentIsolation = true;

    for (auto capture : captureInfo.getCaptures()) {
      // If the decl was captured from us, it isn't captured *by* us.
      if (capture.getDecl() &&
          capture.getDecl()->getDeclContext() == CurDC)
        continue;

      // If the inner closure is nested in a PackExpansionExpr, it's
      // PackElementExpr captures are not our captures.
      if (capture.getPackElement() &&
          !VisitingPackExpansionEnv.empty())
        continue;

      // Compute adjusted flags.
      unsigned Flags = capture.getFlags();

      // The decl is captured normally, even if it was captured directly
      // in the subclosure.
      Flags &= ~CapturedValue::IsDirect;

      // If this is an escaping closure, then any captured decls are also
      // escaping, even if they are coming from an inner noescape closure.
      if (!NoEscape)
        Flags &= ~CapturedValue::IsNoEscape;

      if (!IsCallConsuming) {
        // Regular closures cannot consume their captures.
        Flags &= ~CapturedValue::IsConsumed;
        // ... or have `sending` captures.
        Flags &= ~CapturedValue::IsSending;
      }

      addCapture(capture.mergeFlags(Flags));
    }

    if (!HasGenericParamCaptures) {
      if (captureInfo.hasGenericParamCaptures()) {
        GenericParamCaptureLoc = loc;
        HasGenericParamCaptures = true;
      }
    }

    if (DynamicSelfCaptureLoc.isInvalid()) {
      if (captureInfo.hasDynamicSelfCapture()) {
        DynamicSelfCaptureLoc = loc;
        DynamicSelf = captureInfo.getDynamicSelfType();
      }
    }

    if (!OpaqueValue) {
      if (captureInfo.hasOpaqueValueCapture())
        OpaqueValue = captureInfo.getOpaqueValue();
    }
  }

  PreWalkAction walkToDeclPre(Decl *D) override {
    // Don't walk into extensions because they only appear nested inside other
    // things in invalid code, and we'll find all kinds of weird stuff inside.
    if (isa<ExtensionDecl>(D)) {
      return Action::SkipNode();
    }

    if (auto *AFD = dyn_cast<AbstractFunctionDecl>(D)) {
      propagateCaptures(AFD->getCaptureInfo(), AFD->getLoc());
      return Action::SkipNode();
    }

    // Don't walk into local types; we'll walk their initializers when we check
    // the local type itself.
    if (isa<NominalTypeDecl>(D))
      return Action::SkipNode();

    if (IsCallConsuming) {
      if (auto *PBD = dyn_cast<PatternBindingDecl>(D)) {
        auto *var = PBD->getSingleVar();
        if (var && var->hasStorage()) {
          if (auto *init = var->getParentExecutableInitializer()) {
            if (auto *V = getReferencedConsumableValue(init))
              recordConsumingUse(V);
          }
        }
      }
    }

    return Action::Continue();
  }

  bool usesTypeMetadataOfFormalType(Expr *E) {
    // For non-ObjC closures, assume the type metadata is always used.
    if (!ObjC)
      return true;

    if (!E->getType() || E->getType()->hasError())
      return false;

    // We can use Objective-C generics in limited ways without reifying
    // their type metadata, meaning we don't need to capture their generic
    // params.

    // Look through one layer of optionality when considering the class-

    // Referring to a class-constrained generic or metatype
    // doesn't require its type metadata.
    if (auto declRef = dyn_cast<DeclRefExpr>(E))
      return (!declRef->getDecl()->isObjC()
              && !E->getType()->getWithoutSpecifierType()
                              ->hasRetainablePointerRepresentation()
              && !E->getType()->getWithoutSpecifierType()
                              ->is<AnyMetatypeType>());

    // Loading classes or metatypes doesn't require their metadata.
    if (isa<LoadExpr>(E))
      return (!E->getType()->hasRetainablePointerRepresentation()
              && !E->getType()->is<AnyMetatypeType>());

    // Accessing @objc members doesn't require type metadata.
    // rdar://problem/27796375 -- allocating init entry points for ObjC
    // initializers are generated as true Swift generics, so reify type
    // parameters.
    if (auto memberRef = dyn_cast<MemberRefExpr>(E))
      return !memberRef->getMember().getDecl()->hasClangNode();

    if (auto applyExpr = dyn_cast<ApplyExpr>(E)) {
      if (auto methodApply = dyn_cast<ApplyExpr>(applyExpr->getFn())) {
        if (auto callee = dyn_cast<DeclRefExpr>(methodApply->getFn())) {
          return !callee->getDecl()->isObjC()
            || isa<ConstructorDecl>(callee->getDecl());
        }
      }
      if (auto callee = dyn_cast<DeclRefExpr>(applyExpr->getFn())) {
        return !callee->getDecl()->isObjC()
          || isa<ConstructorDecl>(callee->getDecl());
      }
    }

    if (auto subscriptExpr = dyn_cast<SubscriptExpr>(E)) {
      return (subscriptExpr->hasDecl() &&
              !subscriptExpr->getDecl().getDecl()->isObjC());
    }

    // Getting the dynamic type of a class doesn't require type metadata.
    if (isa<DynamicTypeExpr>(E))
      return (!E->getType()->castTo<AnyMetatypeType>()->getInstanceType()
                  ->hasRetainablePointerRepresentation());

    // Building a fixed-size tuple doesn't require type metadata.
    // Approximate this for the purposes of being able to invoke @objc methods
    // by considering tuples of ObjC-representable types to not use metadata.
    if (auto tuple = dyn_cast<TupleExpr>(E)) {
      for (auto elt : tuple->getType()->castTo<TupleType>()->getElements()) {
        if (!elt.getType()->isRepresentableIn(ForeignLanguage::ObjectiveC,
                                              CurDC))
          return true;
      }
      return false;
    }

    // Coercion by itself is a no-op.
    if (isa<CoerceExpr>(E))
      return false;

    // Upcasting doesn't require type metadata.
    if (isa<DerivedToBaseExpr>(E))
      return false;
    if (isa<ArchetypeToSuperExpr>(E))
      return false;
    if (isa<CovariantReturnConversionExpr>(E))
      return false;
    if (isa<MetatypeConversionExpr>(E))
      return false;

    // Identity expressions are no-ops.
    if (isa<IdentityExpr>(E))
      return false;

    // Discarding an assignment is a no-op.
    if (isa<DiscardAssignmentExpr>(E))
      return false;

    // Unreachables are a no-op.
    if (isa<UnreachableExpr>(E))
      return false;

    // Opening an @objc existential or metatype is a no-op.
    if (auto open = dyn_cast<OpenExistentialExpr>(E))
      return (!open->getSubExpr()->getType()->isObjCExistentialType()
              && !open->getSubExpr()->getType()->is<AnyMetatypeType>());

    // Erasure to an ObjC existential or between metatypes doesn't require
    // type metadata.
    if (auto erasure = dyn_cast<ErasureExpr>(E)) {
      if (E->getType()->isObjCExistentialType()
          || E->getType()->is<AnyMetatypeType>())
        return false;
      
      // We also special case Any erasure in pseudogeneric contexts
      // not to rely on concrete type metadata by erasing from AnyObject
      // as a waypoint.
      if (E->getType()->isAny()
          && erasure->getSubExpr()->getType()->is<ArchetypeType>())
        return false;

      // Erasure to a Swift protocol always captures the type metadata from
      // its subexpression.
      checkType(erasure->getSubExpr()->getType(),
                erasure->getSubExpr()->getLoc());
      return true;
    }

    
    // Converting an @objc metatype to AnyObject doesn't require type
    // metadata.
    if (isa<ClassMetatypeToObjectExpr>(E)
        || isa<ExistentialMetatypeToObjectExpr>(E))
      return false;
    
    // Casting to an ObjC class doesn't require the metadata of its type
    // parameters, if any.
    if (auto cast = dyn_cast<CheckedCastExpr>(E)) {
      // If we failed to resolve the written type, we've emitted an
      // earlier diagnostic and should bail.
      const auto toTy = cast->getCastType();
      if (!toTy || toTy->hasError())
        return false;

      if (auto clazz = dyn_cast_or_null<ClassDecl>(toTy->getAnyNominal())) {
        if (clazz->isTypeErasedGenericClass()) {
          return false;
        }
      }
    }
    
    // Assigning an object doesn't require type metadata.
    if (auto assignment = dyn_cast<AssignExpr>(E))
      return assignment->getSrc()->getType() &&
        !assignment->getSrc()->getType()
            ->hasRetainablePointerRepresentation();

    return true;
  }

  void recordConsumingUse(ValueDecl *V) {
    ASSERT(V);
    ConsumedValues.insert(V);
  }

  ValueDecl *getReferencedConsumableValue(Expr *E) {
    if (!E)
      return nullptr;

    E = E->getSemanticsProvidingExpr();
    if (auto *L = dyn_cast<LoadExpr>(E))
      return getReferencedConsumableValue(L->getSubExpr());

    if (auto *erasure = dyn_cast<ErasureExpr>(E))
      return getReferencedConsumableValue(erasure->getSubExpr());

    if (auto *FCE = dyn_cast<FunctionConversionExpr>(E))
      return getReferencedConsumableValue(FCE->getSubExpr());

    auto *DRE = dyn_cast<DeclRefExpr>(E);
    if (!DRE)
      return nullptr;

    auto ref = DRE->getDeclRef();
    if (!ref)
      return nullptr;

    auto type = DRE->getType()->getWithoutSpecifierType();
    if (!type->isNoncopyable())
      return nullptr;

    ValueDecl *V = ref.getDecl();
    if (auto *param = dyn_cast<ParamDecl>(V)) {
      if (param->getLoweredOwnership() == LoweredOwnership::Shared)
        return nullptr;
    }

    return V;
  }

  /// Returns true if this closure can own the noncopyable value \p D that it
  /// captures, and so consume it.
  bool canOwnCapture(ValueDecl *D) const {
    auto *var = dyn_cast<VarDecl>(D);
    if (!var)
      return true;

    // A binding of a noncopyable value that only needs a borrow of the match
    // is a borrow of the value.
    if (var->getBindingOwnership() == LoweredOwnership::Shared)
      return false;

    return var->supportsMutation() ||
           getOwningContext(var) == var->getDeclContext();
  }

  /// Returns the context that owns \p var for the purposes of capturing it in
  /// the current closure. If there is a closure or function between this
  /// closure and the declaration of \p var that can run more than once, it
  /// owns the capture. Otherwise, the original context that declares \p var
  /// owns it. For example:
  ///
  /// \code
  ///   func f() {
  ///     let x = NC()
  ///     let g = {
  ///       let _ = { @callable(once) in x } // owner of `x`: `g`
  ///     }
  ///     let h = { @callable(once) in
  ///       let _ = { @callable(once) in x } // owner of `x`: `f`
  ///     }
  ///   }
  /// \endcode
  DeclContext *getOwningContext(VarDecl *var) const {
    auto *varDC = var->getDeclContext();
    if (!varDC->isLocalContext())
      return varDC;

    for (auto *dc = CurDC->getParent(); dc && dc != varDC;
         dc = dc->getParent()) {
      // A closure whose call consumes it owns its captures and can give them
      // away. Any other closure or function can run more than once.
      if (auto *closure = dyn_cast<AbstractClosureExpr>(dc)) {
        if (!closure->isCallConsuming())
          return closure;
      } else if (isa<AbstractFunctionDecl>(dc)) {
        return dc;
      }
    }
    return varDC;
  }

  /// Returns true if the representation of a value of \p type depends on
  /// abstraction, as that of a function or a metatype does, possibly as an
  /// element of a tuple or the payload of an optional.
  static bool hasAbstractionDependentRepresentation(Type type) {
    type = type->getWithoutSpecifierType();
    if (auto objectType = type->getOptionalObjectType())
      return hasAbstractionDependentRepresentation(objectType);
    if (auto *tuple = type->getAs<TupleType>()) {
      return llvm::any_of(tuple->getElementTypes(), [](Type elementType) {
        return hasAbstractionDependentRepresentation(elementType);
      });
    }
    return type->is<AnyFunctionType>() || type->is<AnyMetatypeType>();
  }

  /// Returns true if \p type is a COM existential, possibly as the payload of
  /// an optional.
  static bool isCOMExistential(Type type) {
    return type->getWithoutSpecifierType()
        ->lookThroughAllOptionalTypes()
        ->isCOMExistentialType();
  }

  /// Returns true if \p cast is an `is` check that only borrows its operand.
  /// SILGen lowers an `is` check of a value to a type test that reads it in
  /// place, unless a COM existential is involved or the value's
  /// representation depends on abstraction (see emitIsa() and
  /// canUseTypeTestForIsa()).
  static bool isBorrowingIsCheck(ExplicitCastExpr *cast) {
    auto *isExpr = dyn_cast<IsExpr>(cast);
    if (!isExpr || isExpr->getCastKind() != CheckedCastKind::ValueCast)
      return false;

    auto type = cast->getSubExpr()->getType();
    auto castType = isExpr->getCastType();
    if (!type || !castType)
      return false;

    return !isCOMExistential(type) && !isCOMExistential(castType) &&
           !hasAbstractionDependentRepresentation(type);
  }

  /// Check whether the given expression represents a consuming use of some
  /// non-Copyable value and record the value as "consumed" by the closure.
  ///
  /// Consuming uses of non-Copyable values include - use of `consume` operator,
  /// appearing on right-hand side of an assignment, passing it to `consuming`
  /// parameter, calling a `consuming` method. For more details see SE-0390.
  void recordConsumedValues(Expr *E) {
    // `consume x`
    if (auto *consume = dyn_cast<ConsumeExpr>(E)) {
      if (auto *V = getReferencedConsumableValue(consume->getSubExpr()))
        recordConsumingUse(V);
    }

    // assignments - `... = x`
    if (auto *assignment = dyn_cast<AssignExpr>(E)) {
      if (auto *V = getReferencedConsumableValue(assignment->getSrc()))
        recordConsumingUse(V);
    }

    // consuming get/set
    if (auto *memberRef = dyn_cast<MemberRefExpr>(E)) {
      auto member = memberRef->getMember();
      auto *property = dyn_cast<VarDecl>(member.getDecl());
      if (property && !property->hasStorage()) {
        auto *assignment = dyn_cast_or_null<AssignExpr>(Parent.getAsExpr());
        auto accessorKind = assignment && assignment->getDest() == memberRef
                                ? AccessorKind::Set
                                : AccessorKind::Get;

        auto *accessor = property->getAccessor(accessorKind);
        if (accessor && accessor->getAttrs().hasAttribute<ConsumingAttr>()) {
          if (auto *base = getReferencedConsumableValue(memberRef->getBase()))
            recordConsumingUse(base);
        }
      }
    }

    // Casts are consuming operations, except for most `is` checks.
    if (auto *cast = dyn_cast<ExplicitCastExpr>(E);
        cast && !isBorrowingIsCheck(cast)) {
      if (auto *V = getReferencedConsumableValue(cast->getSubExpr()))
        recordConsumingUse(V);
    }

    // - calling at-most-once value
    // - passing a value to a `consuming` parameter
    // - calling a `consuming` method ("self" is consumed).
    if (auto *callSite = dyn_cast<ApplyExpr>(E)) {
      auto fnTy = callSite->getFn()->getType()->castTo<FunctionType>();

      bool isInitializer = false;
      if (auto *callee =
              callSite->getCalledValue(/*skipFunctionConversions=*/true)) {
        if (fnTy->isCallConsuming())
          recordConsumingUse(callee);

        isInitializer = isa<ConstructorDecl>(callee);
      }

      auto *arguments = callSite->getArgs();
      for (unsigned i : indices(fnTy->getParams())) {
        const auto &param = fnTy->getParams()[i];

        // Parameter either has to be explicitly `consuming` or,
        // if this is a call to initializer - not explicitly `borrowing`.
        if (!(param.isOwned() ||
              (isInitializer &&
               param.getParameterFlags().getOwnershipSpecifier() !=
                   ParamSpecifier::Borrowing)))
          continue;

        if (auto *V = getReferencedConsumableValue(arguments->getExpr(i)))
          recordConsumingUse(V);
      }
    }
  }

  PreWalkResult<Expr *> walkToExprPre(Expr *E) override {
    if (usesTypeMetadataOfFormalType(E)) {
      checkType(E->getType(), E->getLoc());
    }

    if (IsCallConsuming)
      recordConsumedValues(E);

    // Some kinds of expression don't really evaluate their subexpression,
    // so we don't need to traverse.
    if (isa<ObjCSelectorExpr>(E)) {
      return Action::SkipNode(E);
    }

    if (auto *ECE = dyn_cast<ExplicitCastExpr>(E)) {
      checkType(ECE->getCastType(), ECE->getLoc());
      return Action::Continue(E);
    }

    if (auto *DRE = dyn_cast<DeclRefExpr>(E))
      return walkToDeclRefExpr(DRE);

    if (auto *PEE = dyn_cast<PackElementExpr>(E))
      return walkToPackElementExpr(PEE);

    // When we see a reference to the 'super' expression, capture 'self' decl.
    if (auto *superE = dyn_cast<SuperRefExpr>(E)) {
      if (auto *selfDecl = superE->getSelf()) {
        if (CurDC->isChildContextOf(selfDecl->getDeclContext()))
          addCapture(CapturedValue(selfDecl, 0, superE->getLoc()));
      }
      return Action::SkipNode(superE);
    }

    // Don't recur into child closures. They should already have a capture
    // list computed; we just propagate it, filtering out stuff that they
    // capture from us.
    if (auto *SubCE = dyn_cast<AbstractClosureExpr>(E)) {
      TypeChecker::computeCaptures(SubCE);
      propagateCaptures(SubCE->getCaptureInfo(), SubCE->getLoc());
      return Action::SkipNode(E);
    }

    // Capture a placeholder opaque value.
    if (auto opaqueValue = dyn_cast<OpaqueValueExpr>(E)) {
      if (opaqueValue->isPlaceholder()) {
        assert(!OpaqueValue || OpaqueValue == opaqueValue);
        OpaqueValue = opaqueValue;
        return Action::Continue(E);
      }
    }

    if (auto expansion = dyn_cast<PackExpansionExpr>(E)) {
      if (auto *env = expansion->getGenericEnvironment()) {
        assert(VisitingPackExpansionEnv.count(env) == 0);
        VisitingPackExpansionEnv.insert(env);
      }
    }

    if (auto typeValue = dyn_cast<TypeValueExpr>(E)) {
      checkType(typeValue->getParamType(), E->getLoc());
    }

    // Record that we saw an #isolation expression that hasn't been filled in.
    if (auto currentIsolation = dyn_cast<CurrentContextIsolationExpr>(E)) {
      if (!currentIsolation->getActor())
        HasUsesOfCurrentIsolation = true;
    }

    // Record that we saw an apply of a function with caller isolation.
    if (auto apply = dyn_cast<ApplyExpr>(E)) {
      if (auto type = apply->getFn()->getType()) {
        if (auto fnType = type->getAs<AnyFunctionType>();
            fnType && fnType->getIsolation().isNonisolatedNonsending()) {
          HasUsesOfCurrentIsolation = true;
        }
      }
    }

    // Look into caller-side default arguments.
    if (auto defArg = dyn_cast<DefaultArgumentExpr>(E)) {
      if (defArg->isCallerSide()) {
        if (auto callerSideExpr = defArg->getCallerSideDefaultExpr()) {
          callerSideExpr->walk(*this);
        }
      }
    }

    return Action::Continue(E);
  }

  PostWalkResult<Expr *> walkToExprPost(Expr *E) override {
    if (auto expansion = dyn_cast<PackExpansionExpr>(E)) {
      if (auto *env = expansion->getGenericEnvironment()) {
        assert(env == VisitingPackExpansionEnv.back());
        (void) env;

        VisitingPackExpansionEnv.pop_back();
      }
    }

    return Action::Continue(E);
  }

  PreWalkResult<Stmt *> walkToStmtPre(Stmt *S) override {
    if (auto *forEachStmt = dyn_cast<ForEachStmt>(S)) {
      if (auto *expansion =
              dyn_cast<PackExpansionExpr>(forEachStmt->getSequence())) {
        if (auto *env = expansion->getGenericEnvironment()) {
          // Remember this generic environment, so that it remains on the
          // visited stack until the end of the for .. in loop.
          assert(VisitingForEachEnv.count(env) == 0);
          VisitingForEachEnv.insert(env);
        }
      }
    }

    // `return` of a non-Copyable value is a consuming use.
    if (IsCallConsuming && isa<ReturnStmt>(S)) {
      auto *returnStmt = cast<ReturnStmt>(S);
      if (returnStmt->hasResult()) {
        if (auto *V = getReferencedConsumableValue(returnStmt->getResult()))
          recordConsumingUse(V);
      }
    }

    return Action::Continue(S);
  }

  PostWalkResult<Stmt *> walkToStmtPost(Stmt *S) override {
    if (auto *forEachStmt = dyn_cast<ForEachStmt>(S)) {
      if (auto *expansion =
              dyn_cast<PackExpansionExpr>(forEachStmt->getSequence())) {
        if (auto *env = expansion->getGenericEnvironment()) {
          assert(VisitingForEachEnv.back() == env);
          (void) env;

          VisitingForEachEnv.pop_back();
        }
      }
    }

    return Action::Continue(S);
  }
};

} // end anonymous namespace

/// Given that a local function inherits the isolation of its context,
/// whether it needs to capture the actor it is isolated to
static bool shouldLocalFuncCaptureIsolation(AbstractFunctionDecl *AFD,
                                            bool hasUsesOfCurrentIsolation) {
  // Force capture if we have uses of the isolation in the function body.
  if (hasUsesOfCurrentIsolation)
    return true;

  // We only *need* to force a capture of the isolation in an async function
  // (in which case it's needed for executor switching) or if we're in the
  // mode that forces an executor check in all synchronous functions. But
  // it's a simpler rule if we just do it unconditionally.

  // However, don't do it for the implicit functions that represent defer
  // bodies, where it is both unnecessary and likely to lead to bad diagnostics.
  // We already suppress the executor check in defer bodies.
  if (auto FD = dyn_cast<FuncDecl>(AFD))
    if (FD->isDeferBody() && !FD->isAsync())
      return false;

  return true;
}

/// Given that a local function is isolated to the given var, should we
/// force a capture of the var?
static bool shouldCaptureIsolationInLocalFunc(AbstractFunctionDecl *AFD,
                                              ParamDecl *var,
                                              bool hasUsesOfCurrentIsolation) {
  // Don't try to capture an isolated parameter of the function itself.
  if (var->getDeclContext() == AFD)
    return false;

  return shouldLocalFuncCaptureIsolation(AFD, hasUsesOfCurrentIsolation);
}

CaptureInfo CaptureInfoRequest::evaluate(Evaluator &evaluator,
                                         AbstractFunctionDecl *AFD) const {
  auto type = AFD->getInterfaceType();
  if (type->is<ErrorType>())
    return CaptureInfo::empty();

  auto fnType = type->castTo<AnyFunctionType>();
  bool isNoEscape = fnType->isNoEscape();
  bool isNonTransferable = fnType->isNonTransferable();

  FindCapturedVars finder(AFD->getLoc(), AFD, isNoEscape, isNonTransferable,
                          AFD->isObjC(), AFD->hasGenericParamList(),
                          fnType->isCallConsuming());

  if (auto *body = AFD->getTypecheckedBody())
    body->walk(finder);

  if (!AFD->isObjC()) {
    finder.checkType(type, AFD->getLoc());
  }

  if (isDeferInClosureContext(AFD)) {
    // A defer in a closure inherits the isolation of the closure. That
    // isolation is not known yet: it is determined from the captures of the
    // closure, which include the captures of the defer, and asking for the
    // isolation of the defer here would also use, and cache, a stale one. So
    // the isolated parameter is not captured here. Instead, record that it is
    // needed, using the same rule as for other local functions, see
    // shouldLocalFuncCaptureIsolation, and add the capture when the captures
    // are lowered. This is the same as what is done for closures that always
    // inherit the actor context, see TypeConverter::getLoweredLocalCaptures
    if (shouldLocalFuncCaptureIsolation(AFD,
                                        finder.hasUsesOfCurrentIsolation()))
      finder.setNeedsImplicitIsolationCapture();
  } else if (AFD->isLocalCapture()) {
    // If a local function inherits isolation from the enclosing context,
    // make sure we capture the isolated parameter, if we haven't already.
    auto actorIsolation = getActorIsolation(AFD);
    if (actorIsolation.getKind() == ActorIsolation::ActorInstance) {
      if (auto *var = actorIsolation.getActorInstance()) {
        if (shouldCaptureIsolationInLocalFunc(AFD, cast<ParamDecl>(var),
                                              finder.hasUsesOfCurrentIsolation()))
          finder.addCapture(CapturedValue(var, 0, AFD->getLoc()));
      }
    }
  }

  // Extensions of generic ObjC functions can't use generic parameters from
  // their context.
  if (finder.hasGenericParamCaptures()) {
    if (auto clazz = AFD->getParent()->getSelfClassDecl()) {
      if (clazz->isTypeErasedGenericClass()) {
        AFD->diagnose(diag::objc_generic_extension_using_type_parameter);

        // If it's possible, suggest adding @objc.
        std::optional<ForeignAsyncConvention> asyncConvention;
        std::optional<ForeignErrorConvention> errorConvention;
        if (!AFD->isObjC() &&
            isRepresentableInLanguage(AFD,
                                      ObjCReason::MemberOfObjCMembersClass,
                                      asyncConvention, errorConvention)) {
          AFD->diagnose(
                   diag::objc_generic_extension_using_type_parameter_try_objc)
            .fixItInsert(AFD->getAttributeInsertionLoc(false), "@objc ");
        }

        AFD->getASTContext().Diags.diagnose(
            finder.getGenericParamCaptureLoc(),
            diag::objc_generic_extension_using_type_parameter_here);
      }
    }
  }

  return finder.getCaptureInfo();
}

void TypeChecker::computeCaptures(AbstractClosureExpr *ACE) {
  if (ACE->getCachedCaptureInfo())
    return;

  BraceStmt *body = ACE->getBody();

  auto type = ACE->getType();
  if (!type || type->is<ErrorType>() || body == nullptr) {
    ACE->setCaptureInfo(CaptureInfo::empty());
    return;
  }

  auto fnType = type->castTo<FunctionType>();
  bool isNoEscape = fnType->isNoEscape();
  bool isNonTransferable = fnType->isNonTransferable();

  FindCapturedVars finder(ACE->getLoc(), ACE, isNoEscape, isNonTransferable,
                          /*isObjC=*/false, /*isGeneric=*/false,
                          fnType->isCallConsuming(),
                          !fnType->isNondeinitable());
  body->walk(finder);

  finder.checkType(type, ACE->getLoc());

  auto info = finder.getCaptureInfo();
  ACE->setCaptureInfo(info);
}

CaptureInfo ParamCaptureInfoRequest::evaluate(Evaluator &evaluator,
                                              ParamDecl *P) const {
  auto E = P->getTypeCheckedDefaultExpr();
  if (E == nullptr)
    return CaptureInfo::empty();

  auto *DC = P->getDeclContext();

  // A generic function always captures outer generic parameters.
  bool isGeneric = DC->isInnermostContextGeneric();
  bool isCallConsuming = false;
  bool isNonTransferable = false;
  if (auto *closure = dyn_cast<AbstractClosureExpr>(E)) {
    isCallConsuming = closure->isCallConsuming();
    isNonTransferable = closure->isNonTransferable();
  }

  FindCapturedVars finder(E->getLoc(), DC,
                          /*isNoEscape=*/false, isNonTransferable,
                          /*isObjC=*/false,
                          /*IsGeneric*/ isGeneric, isCallConsuming);
  E->walk(finder);

  if (!DC->getParent()->isLocalContext() &&
      finder.getDynamicSelfCaptureLoc().isValid()) {
    P->getASTContext().Diags.diagnose(finder.getDynamicSelfCaptureLoc(),
                                      diag::dynamic_self_default_arg);
  }

  return finder.getCaptureInfo();
}

CaptureInfo PatternBindingCaptureInfoRequest::evaluate(Evaluator &evaluator,
                                                       PatternBindingDecl *PBD,
                                                       unsigned int idx) const {
  auto *init = PBD->getExecutableInit(idx);
  if (!init)
    return CaptureInfo::empty();

  // Only have captures when we have a PatternBindingInitializer context, i.e
  // local variables don't have captures.
  auto *DC = PBD->getInitContext(idx);
  if (!DC)
    return CaptureInfo::empty();

  FindCapturedVars finder(init->getLoc(), DC,
                          /*NoEscape=*/false,
                          /*NonTransferable=*/false,
                          /*ObjC=*/false,
                          /*IsGenericFunction*/ false,
                          /*IsCallConsuming=*/false);
  init->walk(finder);

  auto &ctx = DC->getASTContext();
  if (finder.getDynamicSelfCaptureLoc().isValid()) {
    ctx.Diags.diagnose(finder.getDynamicSelfCaptureLoc(),
                       diag::dynamic_self_stored_property_init);
  }

  return finder.getCaptureInfo();
}
