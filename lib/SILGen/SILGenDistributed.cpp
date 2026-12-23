//===--- SILGenDistributed.cpp - SILGen for distributed -------------------===//
//
// This source file is part of the Swift.org open source project
//
// Copyright (c) 2020 - 2021 Apple Inc. and the Swift project authors
// Licensed under Apache License v2.0 with Runtime Library Exception
//
// See https://swift.org/LICENSE.txt for license information
// See https://swift.org/CONTRIBUTORS.txt for the list of Swift project authors
//
//===----------------------------------------------------------------------===//

#include "ExecutorBreadcrumb.h"
#include "Initialization.h"
#include "LValue.h"
#include "RValue.h"
#include "SILGenFunction.h"
#include "Scope.h"
#include "swift/AST/ASTMangler.h"
#include "swift/AST/AvailabilityDomain.h"
#include "swift/AST/AvailabilityQuery.h"
#include "swift/AST/AvailabilityRange.h"
#include "swift/AST/ConformanceLookup.h"
#include "swift/AST/DistributedDecl.h"
#include "swift/AST/GenericEnvironment.h"
#include "swift/AST/ParameterList.h"
#include "swift/AST/PlatformKindUtils.h"
#include "swift/AST/PropertyWrappers.h"
#include "swift/AST/ProtocolConformance.h"
#include "swift/AST/ProtocolConformanceRef.h"
#include "swift/SIL/SILArgument.h"
#include "swift/SIL/SILDeclRef.h"
#include "swift/SIL/TypeLowering.h"
#include "swift/SILOptimizer/Utils/DistributedActor.h"

using namespace swift;
using namespace Lowering;

// MARK: utility functions

/// Emit a reference to a specific stored property of the actor.
static SILValue emitActorPropertyReference(
    SILGenFunction &SGF, SILLocation loc, SILValue actorSelf,
    VarDecl *property) {
  assert(property);
  Type formalType = SGF.F.mapTypeIntoEnvironment(property->getInterfaceType());
  SILType loweredType = SGF.getLoweredType(formalType).getAddressType();
  return SGF.B.createRefElementAddr(loc, actorSelf, property, loweredType);
}

/// Perform an initializing store to the given property using the value
/// \param actorSelf the value representing `self` for the actor instance.
/// \param prop the property to be initialized.
/// \param value the value to use when initializing the property.
static void initializeProperty(SILGenFunction &SGF, SILLocation loc,
                               SILValue actorSelf,
                               VarDecl* prop, SILValue value,
                               IsTake_t isTake) {
  Type formalType = SGF.F.mapTypeIntoEnvironment(prop->getInterfaceType());
  SILType loweredType = SGF.getLoweredType(formalType);

  auto fieldAddr = emitActorPropertyReference(SGF, loc, actorSelf, prop);

  if (loweredType.isAddressOnly(SGF.F) && SGF.useLoweredAddresses()) {
    SGF.B.createCopyAddr(loc, value, fieldAddr, isTake, IsInitialization);
  } else {
    if (value->getType().isAddress()) {
      SGF.emitSemanticLoadInto(loc, value, SGF.F.getTypeLowering(value->getType()),
          fieldAddr, SGF.getTypeLowering(loweredType), isTake, IsInitialization);
    } else {
      // If it's not semantically a take, copy it.
      if (isTake == IsNotTake)
        value = SGF.B.emitCopyValueOperation(loc, value);

      SGF.B.emitStoreValueOperation(
        loc, value, fieldAddr, StoreOwnershipQualifier::Init);
    }
  }
}

/******************************************************************************/
/******************* COMMON (DISTRIBUTED) SIL PATTERNS ************************/
/******************************************************************************/

/// Emit a call to `__isRemoteActor(self)` and return the unwrapped i1 result.
SILValue SILGenFunction::emitDistributedActorIsRemote(SILLocation Loc,
                                                      SILValue selfValue,
                                                      Type selfTy) {
  ASTContext &ctx = getASTContext();

  SILValue isRemoteResultUnwrapped;
  {
    FullExpr CleanupScope(Cleanups, CleanupLocation(Loc));
    ManagedValue borrowedSelf = emitManagedBeginBorrow(Loc, selfValue);

    FuncDecl *isRemoteFn = ctx.getIsRemoteDistributedActor();
    assert(isRemoteFn && "Could not find 'is remote' function, is the "
                         "'Distributed' module available?");

    auto conformances = collectExistentialConformances(
        selfTy->getCanonicalType(), ctx.getAnyObjectType());

    ManagedValue selfAnyObject = B.createInitExistentialRef(
        Loc,
        /*existentialType=*/getLoweredType(ctx.getAnyObjectType()),
        /*formalConcreteType=*/selfTy->getCanonicalType(), borrowedSelf,
        conformances);
    auto result = emitApplyOfLibraryIntrinsic(
        Loc, isRemoteFn, SubstitutionMap(), {selfAnyObject}, SGFContext());

    SILValue isRemoteResult =
        std::move(result).forwardAsSingleValue(*this, Loc);
    isRemoteResultUnwrapped = emitUnwrapIntegerResult(Loc, isRemoteResult);
  }
  return isRemoteResultUnwrapped;
}

/// Emit the following branch SIL instruction:
/// \verbatim
/// if __isRemoteActor(self) {
///   <isRemoteBB>
/// } else {
///   <isLocalBB>
/// }
/// \endverbatim
void SILGenFunction::emitDistributedIfRemoteBranch(SILLocation Loc,
                                                   SILValue selfValue,
                                                   Type selfTy,
                                                   SILBasicBlock *isRemoteBB,
                                                   SILBasicBlock *isLocalBB) {
  SILValue isRemote = emitDistributedActorIsRemote(Loc, selfValue, selfTy);
  B.createCondBranch(Loc, isRemote, isRemoteBB, isLocalBB);
}

// ==== ------------------------------------------------------------------------
// MARK: local instance initialization

static SILArgument *findFirstDistributedActorSystemArg(SILFunction &F) {
  auto &C = F.getASTContext();

  auto *DAS = C.getDistributedActorSystemDecl();
  Type systemTy = DAS->getDeclaredInterfaceType();

  for (auto arg : F.getArguments()) {
    // TODO(distributed): also be able to locate a generic system
    Type argTy = arg->getType().getASTType();
    auto argDecl = arg->getDecl();

    auto conformsToSystem = lookupConformance(argDecl->getInterfaceType(), DAS);

    // Is it a protocol that conforms to DistributedActorSystem?
    if (argTy->isEqual(systemTy) || conformsToSystem) {
      return arg;
    }

    // Is it some specific DistributedActorSystem?
    auto result = lookupConformance(argTy, DAS);
    if (!result.isInvalid()) {
      return arg;
    }
  }

#ifndef NDEBUG
  llvm_unreachable("Missing required DistributedActorSystem argument!");
#endif

  return nullptr;
}

/// For the initialization of a local distributed actor instance, emits code to
/// initialize the instance's stored property corresponding to the system.
static void emitActorSystemInit(SILGenFunction &SGF,
                                ConstructorDecl *ctor,
                                SILLocation loc,
                                ManagedValue actorSelf,
                                SILValue systemValue) {
  assert(ctor->isImplicit() && "unexpected explicit dist actor init");
  assert(ctor->isDesignatedInit());

  auto *dc = ctor->getDeclContext();
  auto classDecl = dc->getSelfClassDecl();

  // By construction, automatically generated distributed actor ctors have
  // exactly one ActorSystem-conforming argument to the constructor,
  // so we grab the first one from the params.
  VarDecl *var = classDecl->getDistributedActorSystemProperty();

  initializeProperty(SGF, loc, actorSelf.getValue(), var, systemValue, IsNotTake);
}

/// Emits the distributed actor's identity (`id`) initialization.
///
/// Specifically, it performs:
/// \verbatim
///     self.id = system.assignID(Self.self)
/// \endverbatim
void SILGenFunction::emitDistActorIdentityInit(ConstructorDecl *ctor,
                                               SILLocation loc,
                                               SILValue borrowedSelfArg,
                                               SILValue actorSystem) {
  assert(ctor->isDesignatedInit());

  auto &C = ctor->getASTContext();
  
  auto *dc = ctor->getDeclContext();
  auto classDecl = dc->getSelfClassDecl();

  assert(classDecl->isDistributedActor());

  // --- prepare `Self.self` metatype
  auto *selfTyDecl = ctor->getParent()->getSelfNominalTypeDecl();
  auto selfTy = F.mapTypeIntoEnvironment(selfTyDecl->getDeclaredInterfaceType());
  auto selfMetatype = getLoweredType(MetatypeType::get(selfTy));
  SILValue selfMetatypeValue = B.createMetatype(loc, selfMetatype);

  VarDecl *var = classDecl->getDistributedActorIDProperty();
  if (useLoweredAddresses()) {
    // --- create a temporary storage for the result of the call
    // it will be deallocated automatically as we exit this scope
    auto resultTy = getLoweredType(F.mapTypeIntoEnvironment(var->getInterfaceType()));
    auto temp = emitTemporaryAllocation(loc, resultTy);

    // --- emit the call itself.
    emitDistributedActorSystemWitnessCall(
        B, loc, C.Id_assignID,
        actorSystem, getLoweredType(selfTy),
        { selfMetatypeValue }, temp);

    // --- initialize the property.
    initializeProperty(*this, loc, borrowedSelfArg, var, temp, IsTake);
  } else {
    // --- emit the call itself.
    auto result = emitDistributedActorSystemWitnessCall(
        B, loc, C.Id_assignID,
        actorSystem, getLoweredType(selfTy),
        { selfMetatypeValue });

    // --- initialize the property.
    initializeProperty(*this, loc, borrowedSelfArg, var, result.value(), IsTake);
  }
}

// TODO(distributed): rename to DistributedActorID
InitializeDistActorIdentity::InitializeDistActorIdentity(ConstructorDecl *ctor,
                                       ManagedValue actorSelf)
                                       : ctor(ctor),
                                         actorSelf(actorSelf) {
  systemVar = ctor->getDeclContext()
                  ->getSelfClassDecl()
                  ->getDistributedActorSystemProperty();
  assert(systemVar);
}

void InitializeDistActorIdentity::emit(SILGenFunction &SGF, CleanupLocation loc,
                              ForUnwind_t forUnwind) {

  // If we're unwinding, that must mean we're in the case where the
  // evaluating the expression being assigned to the actorSystem has
  // thrown an error. In that case, we cannot initialize the identity,
  // since there is no actorSystem.
  if (forUnwind == IsForUnwind)
    return;
    

  // Save the current clean-up depth
  auto baseDepth = SGF.getCleanupsDepth();
  {
    loc.markAutoGenerated();
    auto borrowedSelf = actorSelf.borrow(SGF, loc);

    // load the actorSystem value
    Type formalType = SGF.F.mapTypeIntoEnvironment(systemVar->getInterfaceType());
    SILType loweredType = SGF.getLoweredType(formalType).getAddressType();
    auto ref =
      SGF.B.createRefElementAddr(loc, borrowedSelf, systemVar, loweredType);

    SGFContext ctx;
    auto systemVal =
      SGF.emitLoad(loc, ref.getValue(),
                   SGF.getTypeLowering(loweredType), ctx, IsNotTake);

    // Important that we mark the location as auto-generated, since the id
    // is a @_compilerInitialized field.
    SGF.emitDistActorIdentityInit(ctor, loc,
                                borrowedSelf.getValue(), systemVal.getValue());
  }

  // Emit any active clean-ups we just pushed.
  while (SGF.getTopCleanup() != baseDepth)
    SGF.Cleanups.popAndEmitCleanup(SGF.getTopCleanup(), loc, forUnwind);

}

void InitializeDistActorIdentity::dump(SILGenFunction &) const {
#ifndef NDEBUG
  llvm::errs() << "InitializeDistActorIdentity\n"
               << "State: " << getState()
               << "\n";
#endif
}

bool SILGenFunction::shouldReplaceConstantForApplyWithDistributedThunk(
    FuncDecl *func) const {
  auto isDistributedFuncOrAccessor = func->isDistributed();
  if (auto acc = dyn_cast<AccessorDecl>(func)) {
    isDistributedFuncOrAccessor =
        acc->getStorage()->isDistributed();
  }

  if (!isDistributedFuncOrAccessor)
    return false;

  // If we are inside a distributed thunk, we want to call the "real" method,
  // in order to avoid infinitely recursively calling the thunk from itself.
  if (F.isDistributed() && F.isThunk())
    return false;

  // If caller and called func are isolated to the same (distributed) actor,
  // (i.e. we are "inside the distributed actor"), there is no need to call
  // the thunk.
  if (isSameActorIsolated(func, FunctionDC))
    return false;

  // In all other situations, we may have to replace the called function,
  // depending on isolation (to be checked in SILGenApply).
  return true;
}

void SILGenFunction::emitDistributedActorImplicitPropertyInits(
    ConstructorDecl *ctor, ManagedValue selfArg) {
  // Only designated initializers should perform this initialization.
  assert(ctor->isDesignatedInit());

  auto loc = SILLocation(ctor);
  loc.markAutoGenerated();

  selfArg = selfArg.borrow(*this, loc);

  // implicit ctors initialize the system and identity from
  // its ActorSystem parameter.
  if (ctor->isImplicit()) {
    SILValue actorSystem = findFirstDistributedActorSystemArg(F);
    emitActorSystemInit(*this, ctor, loc, selfArg, actorSystem);
    emitDistActorIdentityInit(ctor, loc, selfArg.getValue(), actorSystem);
    return;
  }

  // for explicit ctors, store (but do not push) a clean-up that will
  // initialize the identity in whichever scope it's pushed to.
  DistActorCtorContext = InitializeDistActorIdentity(ctor, selfArg);
}

void SILGenFunction::emitDistributedActorReady(
    SILLocation loc, ConstructorDecl *ctor, ManagedValue actorSelf) {

  // Only designated initializers get the lifecycle handling injected
  assert(ctor->isDesignatedInit());

  auto *dc = ctor->getDeclContext();
  auto classDecl = dc->getSelfClassDecl();

  FullExpr scope(Cleanups, CleanupLocation(loc));
  auto borrowedSelf = actorSelf.borrow(*this, loc);

  // --- load the actor system from the actor instance
  ManagedValue actorSystem;
  SGFContext sgfCxt;
  {
    VarDecl *property = classDecl->getDistributedActorSystemProperty();
    Type formalType = F.mapTypeIntoEnvironment(property->getInterfaceType());
    SILType loweredType = getLoweredType(formalType).getAddressType();
    SILValue actorSystemRef = emitActorPropertyReference(
                                *this, loc, borrowedSelf.getValue(), property);
    actorSystem = emitLoad(loc, actorSystemRef,
                           getTypeLowering(loweredType), sgfCxt, IsNotTake);
  }

  emitActorReadyCall(B, loc, borrowedSelf.getValue(), actorSystem.getValue());
}

// ==== ------------------------------------------------------------------------
// MARK: remote instance initialization

/// Function body of:
/// \verbatim
/// DistributedActor.resolve(
///     id: Self.ID,
///     using system: Self.ActorSystem
/// ) throws -> Self
/// \endverbatim
void SILGenFunction::emitDistributedActorFactory(FuncDecl *fd) { // TODO(distributed): rename
  /// NOTE: this will only be reached if the resolve function is actually
  ///       demanded. For example, by declaring the actor as `public` or
  ///       having at least one call to the resolve function.

  auto &C = getASTContext();
  auto DC = fd->getDeclContext();
  SILLocation loc = fd;

  // ==== Prepare argument references
  // --- Parameter: id
  SILArgument *idArg = F.getArgument(0);

  // --- Parameter: system
  SILArgument *actorSystemArg = F.getArgument(1);

  SILValue selfArgValue = F.getSelfArgument();
  ManagedValue selfArg = ManagedValue::forBorrowedObjectRValue(selfArgValue);

  // type: SpecificDistributedActor.Type
  auto selfArgType = selfArg.getType().getASTType();
  auto selfMetatype = getLoweredType(selfArgType);
  SILValue selfMetatypeValue = B.createMetatype(loc, selfMetatype);

  // type: SpecificDistributedActor
  auto *selfTyDecl = DC->getSelfClassDecl();
  assert(selfTyDecl->isDistributedActor());
  auto selfTy = F.mapTypeIntoEnvironment(selfTyDecl->getDeclaredInterfaceType());
  auto returnTy = getLoweredType(selfTy);

  // ==== Prepare all the basic blocks
  auto returnBB = createBasicBlock("returnBB");
  auto resolvedBB = createBasicBlock("resolvedBB");
  auto makeProxyBB = createBasicBlock("makeProxyBB");
  auto switchBB = createBasicBlock("switchBB");
  auto errorBB = createBasicBlock("errorBB");

  SILFunctionConventions fnConv = F.getConventions();

  // --- get the uninitialized allocation from the runtime system.
  FullExpr scope(Cleanups, CleanupLocation(fd));

  auto optionalReturnTy = SILType::getOptionalType(returnTy);

  // ==== Call `try system.resolve(id: id, as: Self.self)`
  {
    auto loc = SILLocation(fd);
    loc.markAutoGenerated();

    // // ---- actually call system.resolve(id: id, as: Self.self)
    emitDistributedActorSystemWitnessCall(
        B, loc, C.Id_resolve, actorSystemArg, getLoweredType(selfTy),
        { idArg, selfMetatypeValue },
        /*indirectResult=*/std::nullopt,
        std::make_pair(switchBB, errorBB));
  }

  // ==== switch resolved { ... }
  {
    B.emitBlock(switchBB);
    auto resolve =
        switchBB->createPhiArgument(optionalReturnTy, OwnershipKind::Owned);

    auto *switchEnum = B.createSwitchEnum(
        loc, resolve, nullptr,
        {{C.getOptionalSomeDecl(), resolvedBB},
         {std::make_pair(C.getOptionalNoneDecl(), makeProxyBB)}});
    switchEnum->createOptionalSomeResult();
  }

  // ==== Case 'some') return the resolved instance
  {
    B.emitBlock(resolvedBB);

    B.createBranch(loc, returnBB, {resolvedBB->getArgument(0)});
  }

  // ==== Case 'none') Create the remote instance
  {
    B.emitBlock(makeProxyBB);
    // ==== Create 'remote' distributed actor instance

    // --- Call: _distributedActorRemoteInitialize(Self.self)
    auto builtinName = C.getIdentifier(
        getBuiltinName(BuiltinValueKind::InitializeDistributedRemoteActor));
    auto *remote = B.createBuiltin(
        loc, builtinName,
        /*returnTy*/returnTy,
        /*subs*/ {},
        {selfMetatypeValue});

    auto *borrowedRemote = B.createBeginBorrow(loc, remote);

    // ==== Initialize distributed actor properties
    loc.markAutoGenerated();
    auto *dc = fd->getDeclContext();
    auto classDecl = dc->getSelfClassDecl();

    initializeProperty(*this, loc, borrowedRemote,
                       classDecl->getDistributedActorIDProperty(),
                       idArg,
                       IsNotTake);

    initializeProperty(*this, loc, borrowedRemote,
                       classDecl->getDistributedActorSystemProperty(),
                       actorSystemArg,
                       IsNotTake);

    B.createEndBorrow(loc, borrowedRemote);

    // ==== Branch to return the fully initialized remote instance
    B.createBranch(loc, returnBB, {remote});
  }

  // --- Emit return logic
  // return <remote>
  {
    B.emitBlock(returnBB);

    auto local = returnBB->createPhiArgument(returnTy, OwnershipKind::Owned);

    Cleanups.emitCleanupsForReturn(CleanupLocation(loc), NotForUnwind);
    B.createReturn(loc, local);
  }

  // --- Emit rethrow logic
  // throw error
  {
    B.emitBlock(errorBB);

    auto error = errorBB->createPhiArgument(
        fnConv.getSILErrorType(F.getTypeExpansionContext()),
        OwnershipKind::Owned);

    Cleanups.emitCleanupsForReturn(CleanupLocation(loc), IsForUnwind);

    // FIXME: typed throws
    B.createThrow(loc, error);
  }
}

// ==== ------------------------------------------------------------------------
// MARK: system.resignID() / system.resignRemoteID()

void SILGenFunction::emitDistributedActorSystemResignIDCall(
    SILLocation loc, ClassDecl *actorDecl, ManagedValue actorSelf,
    DistributedResignIDKind kind) {
  ASTContext &ctx = getASTContext();

  Identifier methodName;
  switch (kind) {
  case DistributedResignIDKind::ResignID:
    methodName = ctx.Id_resignID;
    break;
  case DistributedResignIDKind::ResignRemoteID:
    methodName = ctx.Id_resignRemoteID;
    break;
  }

  ProtocolDecl *DAS = ctx.getDistributedActorSystemDecl();
  if (DAS && !DAS->getSingleRequirement(methodName)) {
    assert(kind == DistributedResignIDKind::ResignRemoteID &&
      "Only resignRemoteID may be skipped since we may be compiling against SDK which doesn't have this decl yet.");
    return;
  }

  // Actually emit `self.actorSystem.<methodName>(self.id)`.
  auto emitCall = [&] {
    FormalEvaluationScope scope(*this);

    auto idRef = emitActorPropertyReference(
        *this, loc, actorSelf.getValue(),
        actorDecl->getDistributedActorIDProperty());

    auto systemRef = emitActorPropertyReference(
        *this, loc, actorSelf.getValue(),
        actorDecl->getDistributedActorSystemProperty());

    // Make the call to resign(Remote)ID
    emitDistributedActorSystemWitnessCall(
        B, loc, methodName,
        systemRef,
        SILType(),
        { idRef });
  };

  // The `resignRemoteID` requirement was introduced in Swift 6.5.
  if (kind == DistributedResignIDKind::ResignRemoteID) {
    auto availabilityRange = ctx.getDistributedActorResignRemoteIDAvailability();
    // If the deployment target already guarantees the availability,
    // emit the call unconditionally.
    auto deploymentRange = AvailabilityRange::forDeploymentTarget(ctx);
    if (deploymentRange.isContainedIn(availabilityRange)) {
      emitCall();
      return;
    }

    // If the target triple does not correspond to a versioned platform there
    // is no OS availability to query, so emit the call unconditionally
    auto platform = targetPlatform(ctx.LangOpts);
    if (!platform) {
      emitCall();
      return;
    }

    // --- Otherwise, emit:
    //   if #available(...) {
    //     self.actorSystem.resignRemoteID(self.id)
    //   }
    auto query = AvailabilityQuery::dynamic(AvailabilityDomain::forPlatform(*platform),
                                            availabilityRange, std::nullopt);
    SILValue isAvailable = emitAvailabilityQuery(loc, query);

    auto *availBB = createBasicBlock("resignRemoteIDAvailableBB");
    auto *unavailBB = createBasicBlock("resignRemoteIDUnavailableBB");
    auto *contBB = createBasicBlock("resignRemoteIDContBB");
    B.createCondBranch(loc, isAvailable, availBB, unavailBB);

    B.emitBlock(availBB);
    emitCall();
    B.createBranch(loc, contBB);

    // Not available at runtime: no fallback, we simply skip the call.
    B.emitBlock(unavailBB);
    B.createBranch(loc, contBB);

    B.emitBlock(contBB);
  } else {
    assert(kind == DistributedResignIDKind::ResignID);
    emitCall();
  }
}

// ==== ------------------------------------------------------------------------
// MARK: Distributed accessor body

/// Whether the distributed thunk is `nonisolated(nonsending)`, i.e. takes the
/// isolation it is entered on as an implicit leading parameter.
static bool hasImplicitLeadingIsolatedParameter(CanSILFunctionType thunkTy) {
  auto isolated = thunkTy->maybeGetIsolatedParameter();
  return isolated && isolated->hasOption(SILParameterInfo::ImplicitLeading);
}

/// Find the parameters of the distributed thunk that the accessor body has
/// to decode, i.e. all but the implicit leading isolation, if any, and the
/// trailing actor `self`.
static ArrayRef<SILParameterInfo>
getDecodedParameters(CanSILFunctionType thunkTy) {
  auto params = thunkTy->getParameters().drop_back();
  if (hasImplicitLeadingIsolatedParameter(thunkTy))
    params = params.drop_front();
  return params;
}

/// The type a parameter of a distributed thunk is decoded at. This is the
/// formal parameter type of the thunk, `decodeNextArgument<Argument>` is
/// called with `Argument` bound to it.
static CanType getDecodedParameterType(FuncDecl *thunk, unsigned index) {
  return thunk->getParameters()->get(index)->getInterfaceType()
      ->getCanonicalType();
}

/// The decoded parameter type, see `getDecodedParameterType`, in the generic
/// environment of \p thunk.
static CanType getDecodedParameterContextType(FuncDecl *thunk,
                                              unsigned index) {
  return thunk->mapTypeIntoEnvironment(getDecodedParameterType(thunk, index))
      ->getCanonicalType();
}

/// Whether \p thunk is the distributed thunk of a protocol requirement, not
/// of a member of a protocol extension.
static bool isDistributedProtocolRequirementThunk(FuncDecl *thunk) {
  return isa<ProtocolDecl>(thunk->getDeclContext());
}

/// The function the accessor body of the distributed thunk \p thunk calls.
///
/// This is the distributed thunk itself, unless the target has a
/// `@Resolvable` protocol parameter or result. The target is then called
/// through its resolvable proxy adapter thunk, which takes and returns the
/// proxy stub type `$P` instead, like the runtime decodes and expects it.
///
/// The target of a protocol requirement is always the bodyless distributed
/// thunk requirement, which is called through the witness table of `Self`.
static std::pair<FuncDecl *, SILDeclRef>
getDistributedAccessorBodyTarget(FuncDecl *thunk) {
  if (!isDistributedProtocolRequirementThunk(thunk))
    if (auto *original = getDistributedThunkOriginalDecl(thunk))
      if (auto *adapter = original->getDistributedResolvableProxyAdapterThunk())
        return {adapter, SILDeclRef(adapter)};
  return {thunk, SILDeclRef(thunk).getDistributedThunkDeclRef()};
}

/// Whether the generic parameters of a distributed thunk can be bound by the
/// accessor entry point from the runtime's substitution and witness table
/// buffers.
static bool
isSupportedDistributedAccessorBodyGenericSignature(GenericSignature sig) {
  if (!sig)
    return true;

  for (auto *param : sig.getGenericParams()) {
    // Value generics and parameter packs are not supported.
    if (param->isValue() || param->isParameterPack())
      return false;
  }

  // Same-type, superclass and layout requirements don't add witness tables,
  // and generic parameters made concrete or equal to another one by a
  // same-type requirement are not key arguments, so neither the runtime nor
  // the accessor entry point pass them.
  for (auto req : sig.getRequirements()) {
    switch (req.getKind()) {
    case RequirementKind::Conformance:
    case RequirementKind::SameType:
    case RequirementKind::Superclass:
    case RequirementKind::Layout:
      break;
    case RequirementKind::SameShape:
      return false;
    }
  }
  return true;
}

/// Whether the untyped error result of \p fnTy is `any Error`.
static bool hasUntypedErrorResult(CanSILFunctionType fnTy) {
  auto &C = fnTy->getASTContext();
  return fnTy->hasErrorResult() &&
         !fnTy->getErrorResult().isFormalIndirect() &&
         fnTy->getErrorResult().getInterfaceType() ==
             C.getErrorExistentialType();
}

/// The concrete `decodeNextArgument` method the accessor body of the
/// distributed thunk \p thunk calls to decode the arguments of \p target.
///
/// Returns null if the actor system is not concrete, or if its decoder's
/// method cannot be called directly. The requirement of
/// `DistributedTargetInvocationDecoder` is then called through the witness
/// table of `D` instead, which the runtime always passes: the decoder of a
/// concrete actor system conforms to `DistributedTargetInvocationDecoder`, so
/// this calls the same method, only dynamically dispatched.
static FuncDecl *getConcreteDecodeMethod(Lowering::TypeConverter &TC,
                                         FuncDecl *thunk, FuncDecl *target) {
  auto *nominal = thunk->getDeclContext()->getSelfNominalTypeDecl();
  if (!isa<ClassDecl>(nominal))
    return nullptr;
  FuncDecl *decodeFn = getDistributedActorArgumentDecodingMethod(nominal);
  if (!decodeFn)
    return nullptr;

  auto *decoderDecl = decodeFn->getDeclContext()->getSelfNominalTypeDecl();
  if (!decoderDecl || decoderDecl->isGenericContext() ||
      decodeFn->getOverriddenDecl() || decodeFn->hasAsync())
    return nullptr;
  if (decodeFn->getGenericSignature().getGenericParams().size() != 1)
    return nullptr;

  auto expansion = TypeExpansionContext::minimal();
  auto decodeTy = TC.getConstantFunctionType(expansion, SILDeclRef(decodeFn));
  if (decodeTy->getNumParameters() != 1 ||
      decodeTy->getNumIndirectFormalResults() != 1 ||
      decodeTy->getNumDirectFormalResults() != 0 ||
      !hasUntypedErrorResult(decodeTy))
    return nullptr;
  switch (decodeTy->getSelfParameter().getConvention()) {
  case ParameterConvention::Indirect_Inout:
  case ParameterConvention::Indirect_In_Guaranteed:
  case ParameterConvention::Direct_Guaranteed:
    break;
  default:
    return nullptr;
  }

  // The concrete `decodeNextArgument` statically requires the argument to
  // conform to the serialization requirement.
  for (unsigned i : range(target->getParameters()->size())) {
    auto paramTy = getDecodedParameterContextType(target, i);
    auto subs = SubstitutionMap::get(decodeFn->getGenericSignature(),
                                     {paramTy}, LookUpConformanceInModule());
    for (auto conformance : subs.getConformances())
      if (conformance.isInvalid())
        return nullptr;
  }
  return decodeFn;
}

bool SILGenModule::canEmitDistributedAccessorBody(FuncDecl *thunk) {
  auto &C = getASTContext();
  // Embedded Swift does not use accessors to dispatch distributed calls.
  if (C.LangOpts.hasFeature(Feature::Embedded))
    return false;

  // Distributed actors, extensions of protocols and protocol requirements.
  //
  // In an extension of a protocol, `Self` is a generic parameter of the
  // thunk like any other, which the accessor entry point binds from the
  // runtime's substitution and witness table buffers.
  //
  // The body of the accessor of a protocol requirement is emitted along with
  // the protocol, IRGen emits its entry point along with the protocol
  // descriptor (see GenMeta). Its target is the bodyless distributed thunk
  // requirement, which is called through the witness table of `Self`. The
  // entry point binds `Self` to the dynamic type of the actor instance and
  // looks up its conformance at runtime, not from the runtime's buffers: the
  // caller records the type it called the target on, e.g. the `$P` stub,
  // not the type of the actor resolved on this side.
  auto *nominal = thunk->getDeclContext()->getSelfNominalTypeDecl();
  if (!nominal)
    return false;
  if (!isa<ProtocolDecl>(nominal) && !nominal->isDistributedActor())
    return false;

  // The accessor entry point binds the generic parameters of the body from
  // the runtime's substitution and witness table buffers. These only have one
  // entry per key generic parameter and conformance requirement.
  if (!isSupportedDistributedAccessorBodyGenericSignature(
          thunk->getGenericSignature()))
    return false;

  if (!getDistributedThunkOriginalDecl(thunk))
    return false;

  // The function to call, the thunk or its resolvable proxy adapter thunk.
  auto [target, targetRef] = getDistributedAccessorBodyTarget(thunk);
  if (target != thunk && !target->hasBody())
    return false;
  if (!thunk->hasBody() && !isDistributedProtocolRequirementThunk(thunk))
    return false;

  auto expansion = TypeExpansionContext::minimal();
  auto thunkTy = Types.getConstantFunctionType(expansion, targetRef);

  // `nonisolated(nonsending)` targets are entered on the isolation passed to
  // the body. Other isolated parameters are not supported.
  if (thunkTy->maybeGetIsolatedParameter() &&
      !hasImplicitLeadingIsolatedParameter(thunkTy))
    return false;
  if (thunkTy->isCoroutine() || !thunkTy->isAsync())
    return false;
  if (!hasUntypedErrorResult(thunkTy))
    return false;

  // A distributed target cannot return a tuple (Sema diagnoses it, see
  // `distributed_actor_func_tuple_result`), so there is at most one result.
  SILFunctionConventions thunkConv(thunkTy,
                                   SILAddressConventions::forRawSIL(M));
  if (thunkConv.getNumIndirectSILResults() + thunkConv.getNumDirectSILResults() >
      1)
    return false;

  // Sema diagnoses the parameters of a distributed target which are lowered to
  // other than one parameter (tuples) or whose abstraction pattern differs from
  // the one they are decoded at (functions and metatypes), see
  // `distributed_actor_func_unsupported_param_type`.
  auto params = getDecodedParameters(thunkTy);
  if (params.size() != target->getParameters()->size())
    return false;

  for (unsigned i : indices(params)) {
    auto *paramDecl = target->getParameters()->get(i);
    if (paramDecl->isVariadic())
      return false;

    switch (params[i].getConvention()) {
    case ParameterConvention::Indirect_In:
    case ParameterConvention::Indirect_In_Guaranteed:
    case ParameterConvention::Direct_Owned:
    case ParameterConvention::Direct_Guaranteed:
    case ParameterConvention::Direct_Unowned:
      break;
    default:
      return false;
    }

    auto paramTy = getDecodedParameterType(target, i);
    if (paramTy->hasArchetype() || paramTy->hasOpaqueArchetype() ||
        paramTy->hasParameterPack())
      return false;
    auto contextParamTy = getDecodedParameterContextType(target, i);
    if (contextParamTy->isNoncopyable() || !contextParamTy->isEscapable())
      return false;

    // `decodeNextArgument` returns the argument indirectly, at the most
    // general abstraction pattern. It must be the same type as the one the
    // thunk takes.
    auto &slotTL =
        Types.getTypeLowering(AbstractionPattern::getOpaque(), contextParamTy,
                              expansion);
    if (slotTL.getLoweredType().mapTypeOutOfEnvironment().getASTType() !=
        params[i].getInterfaceType())
      return false;
  }

  return true;
}

void SILGenFunction::emitDistributedAccessorBody(SILDeclRef body) {
  // Generate code equivalent to:
  //
  //   func accessorBody<Thunk generic params..., D: DistributedTargetInvocationDecoder>(
  //       decoder: inout D, result: Builtin.RawPointer, actor: Actor
  //   ) async throws {
  //     let arg0: Arg0 = try decoder.decodeNextArgument()
  //     ...
  //     let argN: ArgN = try decoder.decodeNextArgument()
  //     result.initialize(to: try await actor.target(arg0, ..., argN))
  //   }
  //
  // where `target` is the distributed thunk, called through the witness table
  // of `Self` if it is a protocol requirement. If the thunk is
  // `nonisolated(nonsending)`, the body takes an additional `isolation:
  // (any Actor)?` parameter, hops to it (or to the generic executor if it is
  // nil) after decoding the arguments and passes it to the thunk, which does
  // not hop by itself. Decoded arguments that are
  // passed at +1 are consumed by the thunk, all others are destroyed after
  // the call. If decoding an argument fails, all of the already decoded
  // arguments are destroyed.
  assert(body.isDistributedAccessorBody());
  auto &C = getASTContext();
  auto *thunk = cast<FuncDecl>(body.getDecl());
  auto expansion = getTypeExpansionContext();

  SILLocation loc = body.getAsRegularLocation();
  loc.markAutoGenerated();

  // ==== Arguments: (inout D, Builtin.RawPointer, Actor[, (any Actor)?])
  auto *entry = B.getInsertionBB();
  SmallVector<SILValue, 4> args;
  auto fnConv = F.getConventions();
  for (unsigned i = 0, e = fnConv.getNumSILArguments(); i != e; ++i)
    args.push_back(entry->createFunctionArgument(
        F.mapTypeIntoEnvironment(fnConv.getSILArgumentType(i, expansion))));
  assert(args.size() == 3 || args.size() == 4);
  SILValue decoderAddr = args[0];
  SILValue resultBuffer = args[1];
  SILValue actorSelf = args[2];
  SILValue isolation = args.size() == 4 ? args[3] : SILValue();
  CanType decoderTy = decoderAddr->getType().getASTType();

  // ==== The distributed thunk, or its resolvable proxy adapter, to call
  auto [target, targetRef] = getDistributedAccessorBodyTarget(thunk);
  bool isRequirement = isDistributedProtocolRequirementThunk(thunk);
  // A protocol requirement is called through the witness table of `Self`.
  SILFunction *thunkFn =
      isRequirement ? nullptr : SGM.getFunction(targetRef, NotForDefinition);
  // The generic signature of the body is the one of the thunk, plus `D`.
  // The lowered type of the thunk is not polymorphic if all of its generic
  // parameters are made concrete by same-type requirements.
  SubstitutionMap thunkSubs;
  auto origThunkTy =
      isRequirement
          ? SGM.Types.getConstantInfo(expansion, targetRef).SILFnType
          : thunkFn->getLoweredFunctionTypeInContext(expansion);
  auto thunkTy = origThunkTy;
  if (auto thunkSig = thunkTy->getInvocationGenericSignature()) {
    thunkSubs = SubstitutionMap::get(thunkSig, F.getForwardingSubstitutionMap());
    thunkTy = thunkTy->substGenericArgs(SGM.M, thunkSubs, expansion);
  }
  SILFunctionConventions thunkConv(thunkTy,
                                   SILAddressConventions::forFunction(F));
  auto params = getDecodedParameters(thunkTy);
  assert(bool(isolation) == hasImplicitLeadingIsolatedParameter(thunkTy) &&
         "isolation is passed iff the thunk is nonisolated(nonsending)");

  // ==== The `decodeNextArgument` method to call
  FuncDecl *decodeFn = getConcreteDecodeMethod(SGM.Types, thunk, target);

  SILDeclRef decodeRef;
  SILType decodeMethodTy;
  // The decoder `self` passed to `decodeNextArgument`, or its address when
  // the method takes `self` indirectly.
  SILValue concreteDecoderAddr;
  bool borrowConcreteDecoder = false;
  bool useClassMethod = false;
  ProtocolConformanceRef decoderConformance;
  FuncDecl *decodeRequirement = nullptr;
  if (decodeFn) {
    // The actor system is concrete, so `D` is its invocation decoder type.
    decodeRef = SILDeclRef(decodeFn);
    decodeMethodTy = SGM.Types.getConstantInfo(expansion, decodeRef)
                         .getSILType();
    auto *decoderDecl = decodeFn->getDeclContext()->getSelfNominalTypeDecl();
    auto concreteDecoderTy =
        getLoweredType(decoderDecl->getDeclaredInterfaceType());
    concreteDecoderAddr = B.createUncheckedAddrCast(
        loc, decoderAddr, concreteDecoderTy.getAddressType());

    auto decodeFnTy = decodeMethodTy.castTo<SILFunctionType>();
    SILFunctionConventions decodeConv(decodeFnTy,
                                      SILAddressConventions::forFunction(F));
    borrowConcreteDecoder =
        !decodeConv.isSILIndirect(decodeFnTy->getSelfParameter());
    useClassMethod = getMethodDispatch(decodeFn) == MethodDispatch::Class;
  } else {
    // Call the requirement through the witness table of `D`.
    auto *decoderProto = C.getDistributedTargetInvocationDecoderDecl();
    decodeRequirement = cast<FuncDecl>(
        decoderProto->getSingleRequirement(C.Id_decodeNextArgument));
    decodeRef = SILDeclRef(decodeRequirement, SILDeclRef::Kind::Func);
    decodeMethodTy = SGM.Types.getConstantInfo(expansion, decodeRef)
                         .getSILType();
    decoderConformance = lookupConformance(decoderTy, decoderProto);
    assert(!decoderConformance.isInvalid());
  }

  auto errorTy = SILType::getExceptionType(C);
  auto createErrorBlock = [&]() {
    auto *bb = createBasicBlock();
    bb->createPhiArgument(errorTy, OwnershipKind::Owned);
    return bb;
  };

  // All errors are thrown from a single block.
  SILBasicBlock *throwBB = createErrorBlock();

  // ==== Decode all arguments
  //
  // With lowered addresses, each argument is decoded into a stack slot. With
  // opaque values, `decodeNextArgument` returns the decoded argument as an
  // owned value instead.
  bool useLoweredAddresses = F.getConventions().useLoweredAddresses();
  struct DecodedArgument {
    /// The slot the argument is decoded into, with lowered addresses.
    AllocStackInst *Slot;
    /// The decoded argument, with opaque values.
    SILValue Value;
    SILParameterInfo Param;
    bool IsTrivial;
  };
  SmallVector<DecodedArgument, 4> decoded;

  /// Destroy the decoded arguments that are still owned by the accessor and
  /// deallocate all of the argument slots.
  auto emitDestroyAndDeallocDecodedArguments =
      [&](ArrayRef<DecodedArgument> toDestroy) {
        for (auto &arg : llvm::reverse(toDestroy)) {
          if (arg.IsTrivial)
            continue;
          if (arg.Slot)
            B.createDestroyAddr(loc, arg.Slot);
          else
            B.createDestroyValue(loc, arg.Value);
        }
        for (auto &arg : llvm::reverse(decoded))
          if (arg.Slot)
            B.createDeallocStack(loc, arg.Slot);
      };

  for (unsigned i : indices(params)) {
    auto paramTy = F.mapTypeIntoEnvironment(getDecodedParameterType(target, i))
                       ->getCanonicalType();
    auto &slotTL = getTypeLowering(AbstractionPattern::getOpaque(), paramTy);
    bool isTrivial = slotTL.getLoweredType().isTrivial(F);
    AllocStackInst *slot = nullptr;
    if (useLoweredAddresses)
      slot = B.createAllocStack(loc, slotTL.getLoweredType());

    SILValue callee;
    SubstitutionMap subs;
    SILValue decoderSelf;
    if (decodeFn) {
      decoderSelf = borrowConcreteDecoder
                        ? B.emitLoadBorrowOperation(loc, concreteDecoderAddr)
                        : concreteDecoderAddr;
      callee = useClassMethod
                   ? SILValue(B.createClassMethod(loc, decoderSelf, decodeRef,
                                                  decodeMethodTy))
                   : SILValue(B.createFunctionRefFor(
                         loc, SGM.getFunction(decodeRef, NotForDefinition)));
      subs = SubstitutionMap::get(decodeFn->getGenericSignature(), {paramTy},
                                  LookUpConformanceInModule());
    } else {
      decoderSelf = decoderAddr;
      callee = B.createWitnessMethod(loc, decoderTy, decoderConformance,
                                     decodeRef, decodeMethodTy);
      subs = SubstitutionMap::get(decodeRequirement->getGenericSignature(),
                                  {decoderTy, paramTy},
                                  LookUpConformanceInModule());
    }

    auto *normalBB = createBasicBlock();
    auto *errorBB = createErrorBlock();
    if (useLoweredAddresses) {
      normalBB->createPhiArgument(SILType::getEmptyTupleType(C),
                                  OwnershipKind::None);
      B.createTryApply(loc, callee, subs, {slot, decoderSelf}, normalBB,
                       errorBB);
    } else {
      normalBB->createPhiArgument(slotTL.getLoweredType(),
                                  isTrivial ? OwnershipKind::None
                                            : OwnershipKind::Owned);
      B.createTryApply(loc, callee, subs, {decoderSelf}, normalBB, errorBB);
    }

    // --- Decoding failed: destroy all previously decoded arguments
    B.emitBlock(errorBB);
    if (borrowConcreteDecoder)
      B.emitEndBorrowOperation(loc, decoderSelf);
    decoded.push_back({slot, SILValue(), params[i], isTrivial});
    emitDestroyAndDeallocDecodedArguments(ArrayRef(decoded).drop_back());
    B.createBranch(loc, throwBB, {errorBB->getArgument(0)});

    // --- Decoding succeeded
    B.emitBlock(normalBB);
    if (borrowConcreteDecoder)
      B.emitEndBorrowOperation(loc, decoderSelf);
    if (!useLoweredAddresses)
      decoded.back().Value = normalBB->getArgument(0);
  }

  // ==== Call the distributed thunk
  SmallVector<SILValue, 8> thunkArgs;

  // A `nonisolated(nonsending)` thunk is entered on the isolation of its
  // caller, it does not hop by itself
  if (isolation)
    B.createHopToExecutor(loc, isolation, /*mandatory=*/false);

  auto resultTy = thunkConv.getSILResultType(expansion);
  SILValue resultAddr;
  bool hasIndirectResult = thunkConv.getNumIndirectSILResults() == 1;
  if (hasIndirectResult) {
    auto indirectResultTy = *thunkConv.getIndirectSILResultTypes(expansion)
                                 .begin();
    resultAddr = B.createPointerToAddress(
        loc, resultBuffer, indirectResultTy.getAddressType(),
        /*isStrict=*/true);
    thunkArgs.push_back(resultAddr);
  } else if (!resultTy.getASTType()->isVoid()) {
    resultAddr = B.createPointerToAddress(
        loc, resultBuffer, resultTy.getAddressType(), /*isStrict=*/true);
  }

  // Values borrowed from the decoded argument slots for the duration of the
  // call.
  SmallVector<SILValue, 4> borrowedArgs;
  // Decoded arguments that the accessor still owns after the call.
  SmallVector<DecodedArgument, 4> guaranteedArgs;
  if (isolation)
    thunkArgs.push_back(B.convertToImplicitActor(loc, isolation));
  for (auto &arg : decoded) {
    if (!useLoweredAddresses) {
      // An owned value can be passed as a guaranteed argument too, the
      // accessor then still owns it after the call.
      thunkArgs.push_back(arg.Value);
      if (!arg.Param.isConsumedInCallee())
        guaranteedArgs.push_back(arg);
      continue;
    }
    switch (arg.Param.getConvention()) {
    case ParameterConvention::Indirect_In:
      // The thunk takes ownership of the decoded value.
      thunkArgs.push_back(arg.Slot);
      break;
    case ParameterConvention::Indirect_In_Guaranteed:
      thunkArgs.push_back(arg.Slot);
      guaranteedArgs.push_back(arg);
      break;
    case ParameterConvention::Direct_Owned:
      // The thunk takes ownership of the decoded value.
      thunkArgs.push_back(B.emitLoadValueOperation(
          loc, arg.Slot, LoadOwnershipQualifier::Take));
      break;
    case ParameterConvention::Direct_Guaranteed:
    case ParameterConvention::Direct_Unowned: {
      auto borrowed = B.emitLoadBorrowOperation(loc, arg.Slot);
      thunkArgs.push_back(borrowed);
      borrowedArgs.push_back(borrowed);
      guaranteedArgs.push_back(arg);
      break;
    }
    default:
      llvm_unreachable("unsupported distributed parameter convention");
    }
  }
  thunkArgs.push_back(actorSelf);

  SILValue thunkFnRef;
  if (isRequirement) {
    auto *proto = cast<ProtocolDecl>(thunk->getDeclContext());
    auto selfTy = F.mapTypeIntoEnvironment(proto->getSelfInterfaceType())
                      ->getCanonicalType();
    thunkFnRef = B.createWitnessMethod(
        loc, selfTy, lookupConformance(selfTy, proto), targetRef,
        SILType::getPrimitiveObjectType(origThunkTy));
  } else {
    thunkFnRef = B.createFunctionRefFor(loc, thunkFn);
  }

  auto *returnBB = createBasicBlock();
  returnBB->createPhiArgument(
      resultTy, resultTy.isTrivial(F) ? OwnershipKind::None
                                      : OwnershipKind::Owned);
  auto *thunkErrorBB = createErrorBlock();
  B.createTryApply(loc, thunkFnRef, thunkSubs, thunkArgs, returnBB,
                   thunkErrorBB);

  /// Destroy the arguments the thunk did not take ownership of and
  /// deallocate all of the argument slots.
  auto emitPostCallCleanups = [&]() {
    for (auto borrowed : llvm::reverse(borrowedArgs))
      B.emitEndBorrowOperation(loc, borrowed);
    emitDestroyAndDeallocDecodedArguments(guaranteedArgs);
  };

  // ==== The thunk threw
  B.emitBlock(thunkErrorBB);
  emitPostCallCleanups();
  B.createBranch(loc, throwBB, {thunkErrorBB->getArgument(0)});

  // ==== The thunk returned: initialize the result buffer
  B.emitBlock(returnBB);
  if (!hasIndirectResult && resultAddr)
    B.emitStoreValueOperation(loc, returnBB->getArgument(0), resultAddr,
                              StoreOwnershipQualifier::Init);
  emitPostCallCleanups();
  B.createReturn(loc, emitEmptyTuple(loc));

  // ==== Rethrow errors
  B.emitBlock(throwBB);
  B.createThrow(loc, throwBB->getArgument(0));
}
