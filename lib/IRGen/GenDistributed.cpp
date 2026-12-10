//===--- GenDistributed.cpp - IRGen for distributed features --------------===//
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
//
//  This file implements IR generation for distributed features.
//
//===----------------------------------------------------------------------===//

#include "GenDistributed.h"

#include "BitPatternBuilder.h"
#include "CallEmission.h"
#include "Callee.h"
#include "ClassTypeInfo.h"
#include "GenCall.h"
#include "GenClass.h"
#include "GenDecl.h"
#include "GenMeta.h"
#include "GenOpaque.h"
#include "GenPointerAuth.h"
#include "GenProto.h"
#include "GenType.h"
#include "IRGenDebugInfo.h"
#include "IRGenFunction.h"
#include "IRGenMangler.h"
#include "IRGenModule.h"
#include "LoadableTypeInfo.h"
#include "ScalarPairTypeInfo.h"
#include "swift/ABI/MetadataValues.h"
#include "swift/AST/DistributedDecl.h"
#include "swift/AST/ExtInfo.h"
#include "swift/AST/GenericEnvironment.h"
#include "swift/AST/GenericSignature.h"
#include "swift/AST/ParameterList.h"
#include "swift/IRGen/Linking.h"
#include "swift/SIL/SILFunction.h"
#include "llvm/IR/DataLayout.h"
#include "llvm/Support/Alignment.h"

using namespace swift;
using namespace irgen;

llvm::Value *irgen::emitDistributedActorInitializeRemote(
    IRGenFunction &IGF, SILType selfType, llvm::Value *actorMetatype, Explosion &out) {
  actorMetatype =
      IGF.Builder.CreateBitCast(actorMetatype, IGF.IGM.TypeMetadataPtrTy);

  llvm::CallInst *call;
  if (IGF.IGM.Context.LangOpts.hasFeature(Feature::Embedded)) {
    // In Embedded Swift the runtime cannot derive the remote-proxy trim size
    // or alignment mask from class metadata at runtime. Compute both at
    // IRGen and pass them to an embedded-only entry point.
    auto &classTI = IGF.IGM.getTypeInfo(selfType).as<ClassTypeInfo>();
    auto &classLayout = classTI.getClassLayout(IGF.IGM, selfType,
                                               /*forBackwardDeployment=*/false);

    // Distributed actor field layout is:
    //   [0] id,
    //   [1] actorSystem,
    //   [2] DefaultActorStorage,
    //   [3+] user props
    // A remote proxy instance never has user props.
    Size trimSize = classLayout.getSize();
    auto elements = classLayout.getElements();
    if (elements.size() > 3 && elements[3].hasByteOffset())
      trimSize = elements[3].getByteOffset();

    llvm::Value *allocSize = IGF.IGM.getSize(trimSize);
    llvm::Value *alignMask = IGF.IGM.getSize(classLayout.getAlignMask());

    auto fn =
        IGF.IGM.getDistributedActorInitializeRemoteEmbeddedFunctionPointer();
    call = IGF.Builder.CreateCall(fn, {actorMetatype, allocSize, alignMask});
  } else {
    auto fn = IGF.IGM.getDistributedActorInitializeRemoteFunctionPointer();
    call = IGF.Builder.CreateCall(fn, {actorMetatype});
  }
  call->setCallingConv(IGF.IGM.SwiftCC);
  call->setDoesNotThrow();

  auto result = IGF.Builder.CreateBitCast(call, IGF.IGM.PtrTy);

  out.add(result);

  return result;
}

namespace {

using ThunkOrRequirement = llvm::PointerUnion<SILFunction *, AbstractFunctionDecl *>;

static LinkEntity
getAccessorLinking(ThunkOrRequirement accessorFor) {
  if (auto *method = accessorFor.dyn_cast<SILFunction *>()) {
    assert(method->isDistributed());
    return LinkEntity::forDistributedTargetAccessor(method);
  }

  auto *requirement = cast<AbstractFunctionDecl *>(accessorFor);
  return LinkEntity::forDistributedTargetAccessor(requirement);
}

/// Get the user-declared `distributed func` (or computed-property accessor)
/// given an arbitrary `AbstractFunctionDecl`. The caller may already hold
/// the original decl, a synthesized 'distributed thunk', or an
/// `AccessorDecl` of a distributed property; this helper handles returns the
/// original distributed declaration any of these are attached to.
///
/// Cases:
///   1. Accessor of a `distributed var` computed property - return it,
///   2. Already the original `distributed func` (not a thunk) - return it,
///   3. The synthesized 'distributed thunk' - find the original `distributed func`.
static AbstractFunctionDecl *
findOriginalDistributedFuncDecl(AbstractFunctionDecl *thunkOrFunc) {
  // Case 1: distributed-property accessor.
  if (auto *accessor = dyn_cast<AccessorDecl>(thunkOrFunc))
    return accessor->getStorage()->isDistributed() ? accessor : nullptr;

  // Case 2: already the original distributed func.
  if (!thunkOrFunc->isDistributedThunk())
    return thunkOrFunc->isDistributed() ? thunkOrFunc : nullptr;

  // Case 3: synthesized regular distributed thunk; recover its original.
  return getDistributedThunkOriginalDecl(cast<FuncDecl>(thunkOrFunc));
}

/// Recover the user-declared distributed target's 'resolvable proxy
/// adapter' thunk (`$distributedProxyAdapter$*`) given the regular
/// distributed thunk decl the accessor was generated for. Returns null
/// when the target needs no such thunk (i.e. it has no `@Resolvable`
/// parameter or result).
static FuncDecl *
findResolvableProxyAdapterThunkDecl(AbstractFunctionDecl *thunkOrFunc) {
  // Computed distributed property: route through the storage (var).
  if (auto *accessor = dyn_cast<AccessorDecl>(thunkOrFunc)) {
    auto *storage = accessor->getStorage();
    if (!storage->isDistributed())
      return nullptr;
    return storage->getDistributedResolvableProxyAdapterThunk();
  }

  auto *original = findOriginalDistributedFuncDecl(thunkOrFunc);
  return original ? original->getDistributedResolvableProxyAdapterThunk()
                  : nullptr;
}

class DistributedAccessor {
  IRGenModule &IGM;
  IRGenFunction &IGF;

  /// The distributed thunk, or protocol requirement, of this accessor.
  ThunkOrRequirement Target;

  /// The type of the function the body calls, the distributed thunk or its
  /// resolvable proxy adapter thunk.
  CanSILFunctionType TargetType;

  /// The SILGen emitted body of this accessor, see
  /// `SILDeclRef::Kind::DistributedAccessorBody`. It decodes the arguments,
  /// calls the target and initializes the result buffer. The accessor itself
  /// is only an entry point binding the generic arguments of the body.
  SILFunction *Body;

  /// The interface type of this accessor function.
  CanSILFunctionType AccessorType;
  /// The asynchronous context associated with this accessor.
  AsyncContextLayout AsyncLayout;

public:
  DistributedAccessor(IRGenFunction &IGF, ThunkOrRequirement target,
                      CanSILFunctionType targetTy, SILFunction *body,
                      CanSILFunctionType accessorTy);

  void emit();

private:
  /// True when the accessor itself takes a leading `isolated (any Actor)?` parameter.
  bool hasIsolatedActorParameter() const {
    return AccessorType->maybeGetIsolatedParameter().has_value();
  }

  /// True when the target has a leading `Builtin.ImplicitActor` parameter,
  /// i.e. it is `nonisolated(nonsending)`.
  bool targetHasIsolatedActorParameter() const {
    auto isolated = TargetType->maybeGetIsolatedParameter();
    return isolated && isolated->hasOption(SILParameterInfo::ImplicitLeading);
  }

  /// Emit an async return from the accessor.
  void emitReturn(llvm::Value *errorValue);

  /// The result type of the accessor.
  SILType getResultType() const;

  /// The error type of this accessor.
  SILType getErrorType() const;
};

} // end namespace

/// Compute a type of a distributed method accessor function based
/// on the provided distributed target.
///
/// `hasIsolatedActorParameter` is true when the distributed thunk is
/// `nonisolated(nonsending)` and the deployment target's runtime has
/// `swift_distributed_execute_target_with_isolation`. In that case the
/// accessor has a leading isolated `(any Actor)?` parameter carrying the
/// target actor when it is local (or `nil` when it is remote, since we
/// cannot isolate to a remote ref).
static CanSILFunctionType getAccessorType(IRGenModule &IGM,
                                          bool hasIsolatedActorParameter) {
  auto &Context = IGM.Context;

  // func __accessor__<D: DistributedTargetInvocationDecoder>(
  //   inout D, <- invocation decoder
  //   UnsafeRawPointer,  <- argument types
  //   UnsafeRawPointer,  <- result buffer
  //   UnsafeRawPointer?, <- generic parameter substitutions
  //   UnsafeRawPointer?, <- witness tables
  //   UInt,              <- number of witness tables
  //   <actor>,           <- self of the actor to invoke the target on
  //   isolated (any Actor)? <- same actor, erased to `any Actor` when local,
  //                           nil when remote; only present when the target
  //                           distributed thunk is `nonisolated(nonsending)`
  // ) async throws

  SmallVector<GenericFunctionType::Param, 8> parameters;

  // decoder
  auto decoderType = Context.TheSelfType;
  parameters.push_back(GenericFunctionType::Param::bodyAccess(
      decoderType,
      /*label=*/Identifier(),
      /*flags=*/ParameterTypeFlags().withInOut(true)));

  // argument type buffer
  parameters.push_back(GenericFunctionType::Param::bodyAccess(
      Context.getUnsafeRawPointerType()));

  // result buffer
  parameters.push_back(GenericFunctionType::Param::bodyAccess(
      Context.getUnsafeRawPointerType()));

  // generic parameter substitutions
  parameters.push_back(GenericFunctionType::Param::bodyAccess(
      Context.getUnsafeRawPointerType()));

  // witness tables
  parameters.push_back(GenericFunctionType::Param::bodyAccess(
      Context.getUnsafeRawPointerType()));

  // number of witness tables
  parameters.push_back(
      GenericFunctionType::Param::bodyAccess(Context.getUIntType()));

  // actor (DistributedActor)
  auto actorTypeParam = Context.getAnyObjectType();
  parameters.push_back(GenericFunctionType::Param::bodyAccess(actorTypeParam));

  // isolated actor (same as `actor` but typed as `isolated (any Actor)?`)
  if (hasIsolatedActorParameter) {
    parameters.push_back(GenericFunctionType::Param::bodyAccess(
        SILType::getOpaqueIsolationType(Context).getASTType(),
        /*label=*/Identifier(),
        /*flags=*/ParameterTypeFlags().withIsolated(true)));
  }

  auto decoderProtocolTy =
      Context
          .getProtocol(KnownProtocolKind::DistributedTargetInvocationDecoder)
          ->getDeclaredInterfaceType();

  // Build generic signature that includes all contextual generic parameters.
  GenericSignature signature;
  {
    SmallVector<GenericTypeParamType *, 4> genericParams;
    SmallVector<Requirement, 4> genericRequirements;

    // Add a generic parameter `D` which stands for decoder type in the
    // accessor signature - `inout D`.
    genericParams.push_back(decoderType);
    // Add a requirement that decoder conforms to the expected protocol.
    genericRequirements.push_back(
        {RequirementKind::Conformance, decoderType, decoderProtocolTy});

    signature = buildGenericSignature(Context, GenericSignature(),
                                      std::move(genericParams),
                                      std::move(genericRequirements),
                                      ExpandDefaults);
  }

  auto extInfoBuilder = ASTExtInfoBuilder()
                            .withRepresentation(FunctionTypeRepresentation::Thin)
                            .withAsync()
                            .withThrows();
  if (hasIsolatedActorParameter)
    extInfoBuilder = extInfoBuilder.withIsolation(
        FunctionTypeIsolation::forParameter());

  auto accessorTy = GenericFunctionType::get(
      signature, parameters, /* yields */ {}, Context.TheEmptyTupleType,
      extInfoBuilder.build());

  return IGM.getLoweredType(accessorTy).castTo<SILFunctionType>();
}

llvm::Function *
IRGenModule::getAddrOfDistributedTargetAccessor(
    LinkEntity accessor, ForDefinition_t forDefinition,
    bool hasIsolatedActorParameter) {
  llvm::Function *&entry = GlobalFuncs[accessor];
  if (entry) {
    if (forDefinition)
      updateLinkageForDefinition(*this, entry, accessor);
    return entry;
  }

  Signature signature = getSignature(
      getAccessorType(*this, hasIsolatedActorParameter));
  LinkInfo link = LinkInfo::get(*this, accessor, forDefinition);

  return createFunction(*this, link, signature);
}

namespace {
/// Where the accessor entry point gets one of the generic arguments of the
/// SILGen emitted accessor body from.
struct DistributedAccessorBodyGenericArgument {
  enum class Source {
    /// The type metadata of the invocation decoder `D`.
    DecoderMetadata,
    /// The conformance of `D` to `DistributedTargetInvocationDecoder`.
    DecoderWitnessTable,
    /// The runtime's buffer of generic substitutions, at `Slot`.
    Substitution,
    /// The runtime's buffer of witness tables, at `Slot`.
    WitnessTable,
    /// The type metadata of the actor instance, for `Self` of a protocol
    /// requirement.
    ActorMetadata,
    /// The conformance of the actor instance's type to `Protocol`, looked up
    /// at runtime, for `Self` of a protocol requirement.
    ActorWitnessTable,
  };
  Source Kind;
  unsigned Slot = 0;
  ProtocolDecl *Protocol = nullptr;
};

/// The generic arguments of the SILGen emitted accessor body, in the order
/// the body takes them.
struct DistributedAccessorBodyGenericArguments {
  llvm::SmallVector<DistributedAccessorBodyGenericArgument, 4> Arguments;
  /// The number of witness tables the runtime passes for the generic
  /// signature of the distributed thunk.
  unsigned NumWitnessTables = 0;
};
} // end anonymous namespace

/// Determine how the accessor entry point binds the generic arguments of the
/// SILGen emitted accessor body \p bodyTy.
///
/// The body's generic signature is the one of the distributed thunk
/// \p thunkTy, plus the innermost generic parameter `D` for the invocation
/// decoder. The runtime provides one metadata slot per key generic parameter
/// and one witness table slot per witness-table-requiring conformance
/// requirement of the generic signature of the thunk, in the order of
/// `enumerateGenericSignatureRequirements`, in two separate buffers. The body
/// only takes the requirements that are not fulfilled in other ways, e.g. the
/// generic parameters of the actor type are fulfilled by the actor.
///
/// If \p bindSelfFromActor is set, the thunk is a protocol requirement,
/// whose `Self` is bound to the dynamic type of the actor instance instead,
/// and its conformances are looked up at runtime.
///
/// Returns `std::nullopt` if the body's generic arguments cannot be bound.
static std::optional<DistributedAccessorBodyGenericArguments>
getDistributedAccessorBodyGenericArguments(IRGenModule &IGM,
                                           CanSILFunctionType bodyTy,
                                           CanSILFunctionType thunkTy,
                                           bool bindSelfFromActor) {
  auto bodySig = bodyTy->getInvocationGenericSignature();
  if (!bodySig)
    return std::nullopt;
  auto decoderParam = bodySig.getGenericParams().back()->getCanonicalType();
  auto selfParam = bodySig.getGenericParams().front()->getCanonicalType();
  auto *decoderProto = IGM.Context.getProtocol(
      KnownProtocolKind::DistributedTargetInvocationDecoder);

  // All the requirements of the thunk's signature, and their runtime slots.
  DistributedAccessorBodyGenericArguments result;
  llvm::SmallVector<std::pair<GenericRequirement, unsigned>, 4> slots;
  bool unsupported = false;
  if (auto thunkSig = thunkTy->getInvocationGenericSignature()) {
    unsigned numMetadata = 0;
    enumerateGenericSignatureRequirements(
        thunkSig.getCanonicalSignature(), [&](GenericRequirement req) {
          if (req.isWitnessTable()) {
            slots.push_back({req, result.NumWitnessTables++});
          } else if (req.isMetadata()) {
            slots.push_back({req, numMetadata++});
          } else {
            unsupported = true;
          }
        });
  }
  if (unsupported)
    return std::nullopt;

  llvm::SmallVector<llvm::Type *, 4> genericArgTypes;
  llvm::SmallVector<PolymorphicSignatureExpandedTypeSource, 4> sources;
  auto expanded =
      expandPolymorphicSignature(IGM, bodyTy, genericArgTypes, &sources);
  if (expanded.numShapes != 0 || expanded.numValues != 0)
    return std::nullopt;

  bool hasDecoderMetadata = false, hasDecoderWitnessTable = false;
  for (auto &source : sources) {
    std::optional<GenericRequirement> req;
    source.visit([&](const GenericRequirement &r) { req = r; },
                 [&](const MetadataSource &) {});
    if (!req || !(req->isMetadata() || req->isWitnessTable()))
      return std::nullopt;

    auto typeParam = req->getTypeParameter();
    if (typeParam->getRootGenericParam()->isEqual(decoderParam)) {
      // `D` only has its conformance to `DistributedTargetInvocationDecoder`
      if (req->isMetadata() && typeParam == decoderParam) {
        hasDecoderMetadata = true;
        result.Arguments.push_back(
            {DistributedAccessorBodyGenericArgument::Source::DecoderMetadata,
             0});
        continue;
      }
      if (req->isWitnessTable() && typeParam == decoderParam &&
          req->getProtocol() == decoderProto) {
        hasDecoderWitnessTable = true;
        result.Arguments.push_back(
            {DistributedAccessorBodyGenericArgument::Source::
                 DecoderWitnessTable,
             0});
        continue;
      }
      return std::nullopt;
    }

    if (bindSelfFromActor && typeParam->getRootGenericParam()->isEqual(selfParam)) {
      // Only `Self` itself and its conformances, everything else is
      // reachable from these.
      if (typeParam != selfParam)
        return std::nullopt;
      if (req->isMetadata()) {
        result.Arguments.push_back(
            {DistributedAccessorBodyGenericArgument::Source::ActorMetadata});
      } else {
        result.Arguments.push_back(
            {DistributedAccessorBodyGenericArgument::Source::ActorWitnessTable,
             0, req->getProtocol()});
      }
      continue;
    }

    auto found = llvm::find_if(slots, [&](const auto &entry) {
      auto &candidate = entry.first;
      return candidate.getKind() == req->getKind() &&
             candidate.getTypeParameter() == typeParam &&
             candidate.getProtocol() == req->getProtocol();
    });
    if (found == slots.end())
      return std::nullopt;
    result.Arguments.push_back(
        {req->isWitnessTable()
             ? DistributedAccessorBodyGenericArgument::Source::WitnessTable
             : DistributedAccessorBodyGenericArgument::Source::Substitution,
         found->second});
  }
  if (!hasDecoderMetadata || !hasDecoderWitnessTable)
    return std::nullopt;

  return result;
}

/// Find the SILGen emitted body of the distributed accessor for the given
/// distributed thunk, see `SILDeclRef::Kind::DistributedAccessorBody`.
///
/// Returns null if SILGen did not emit one, e.g. because the thunk is not
/// defined in this module, or if the accessor entry point cannot bind its
/// generic arguments. No accessor is emitted then.
///
/// \p targetTy is the type of the function the body calls, the distributed
/// thunk or its resolvable proxy adapter thunk. \p isRequirement is set if
/// the thunk is a protocol requirement.
static SILFunction *findDistributedAccessorBody(IRGenModule &IGM,
                                                SILDeclRef thunkRef,
                                                CanSILFunctionType targetTy,
                                                bool isRequirement) {
  if (!thunkRef || !thunkRef.isDistributedThunk())
    return nullptr;

  auto *body = IGM.getSILModule().lookUpFunction(
      thunkRef.getDistributedAccessorBodyDeclRef());
  if (!body || body->isExternalDeclaration())
    return nullptr;

  // The entry point must be able to bind all generic arguments of the body.
  if (!getDistributedAccessorBodyGenericArguments(
          IGM, body->getLoweredFunctionType(), targetTy, isRequirement))
    return nullptr;

  return body;
}

void IRGenModule::emitDistributedTargetAccessor(ThunkOrRequirement target) {
  // Embedded Swift, dispatch is handled without accessible records, skip emitting them.
  if (Context.LangOpts.hasFeature(Feature::Embedded))
    return;

  LinkEntity accessorRef = getAccessorLinking(target);

  // Pick the SIL function to dispatch through. Default = the linked thunk;
  // if the target has a `@Resolvable` 'resolvable proxy adapter' thunk
  // (`$distributedProxyAdapter$<base>`), dispatch there instead so the
  // accessor speaks `$P` end-to-end and no IR-level existential boxing /
  // result-buffer juggling is needed. The linking identity (the symbol
  // emitted into the accessor record) stays the regular thunk's name.
  SILFunction *dispatchTo = nullptr;
  if (auto *thunk = target.dyn_cast<SILFunction *>()) {
    if (auto *afd = thunk->getDeclRef().getAbstractFunctionDecl()) {
      if (auto *adapter = findResolvableProxyAdapterThunkDecl(afd))
        dispatchTo = getSILModule().lookUpFunction(SILDeclRef(adapter));
    }
  }

  // Determine whether the target thunk has a leading isolated `Builtin.ImplicitActor`.
  // If so, the accessor must gain an additional leading `isolated (any Actor)?` parameter.
  CanSILFunctionType targetTy;
  if (auto *thunk = target.dyn_cast<SILFunction *>()) {
    targetTy = (dispatchTo ? dispatchTo : thunk)->getLoweredFunctionType();
  } else {
    auto *requirement = cast<AbstractFunctionDecl *>(target);
    targetTy = getSILTypes().getConstantFunctionType(
        getMaximalTypeExpansionContext(),
        SILDeclRef(requirement).getDistributedThunkDeclRef());
  }
  bool targetHasIsolatedActorParameter = false;
  if (auto isolated = targetTy->maybeGetIsolatedParameter()) {
    targetHasIsolatedActorParameter =
        isolated->hasOption(SILParameterInfo::ImplicitLeading);
  }

  // Only runtimes that have `swift_distributed_execute_target_with_isolation`
  // know to pass the isolated parameter;
  bool hasIsolatedActorParameter =
      targetHasIsolatedActorParameter &&
      isDistributedAccessorIsolationFeatureAvailable(Context);

  // SILGen emitted the body of the accessor, the accessor is only an entry
  // point calling it.
  SILFunction *body = nullptr;
  if (auto *thunk = target.dyn_cast<SILFunction *>()) {
    body = findDistributedAccessorBody(*this, thunk->getDeclRef(), targetTy,
                                       /*isRequirement=*/false);
  } else {
    auto *requirement = cast<AbstractFunctionDecl *>(target);
    body = findDistributedAccessorBody(
        *this, SILDeclRef(requirement).getDistributedThunkDeclRef(), targetTy,
        /*isRequirement=*/true);
  }
  if (!body)
    return;

  auto *f = getAddrOfDistributedTargetAccessor(
    accessorRef, ForDefinition, hasIsolatedActorParameter);

  if (!f->isDeclaration())
    return;

  IRGenFunction IGF(*this, f);
  auto accessor = DistributedAccessor(
      IGF, target, targetTy, body,
      getAccessorType(*this, hasIsolatedActorParameter));
  accessor.emit();

  // Mark the accessor function and its async function pointer as used
  // so they are not stripped by the linker.
  addUsedGlobal(f);
  auto *afp = cast<llvm::GlobalValue>(getAddrOfAsyncFunctionPointer(accessorRef));
  addUsedGlobal(afp);

  auto targetDecl = cast<AbstractFunctionDecl>(accessorRef.getDecl());

  IRGenMangler mangler(Context);

  addAccessibleFunction(AccessibleFunction::forDistributed(
      /*recordName=*/mangler.mangleDistributedThunkRecord(targetDecl),
      /*accessorName=*/mangler.mangleDistributedThunk(targetDecl),
      hasIsolatedActorParameter, targetTy,
      getAddrOfAsyncFunctionPointer(accessorRef)));
}

DistributedAccessor::DistributedAccessor(IRGenFunction &IGF,
                                         ThunkOrRequirement target,
                                         CanSILFunctionType targetTy,
                                         SILFunction *body,
                                         CanSILFunctionType accessorTy)
    : IGM(IGF.IGM), IGF(IGF), Target(target), TargetType(targetTy), Body(body),
      AccessorType(accessorTy),
      AsyncLayout(getAsyncContextLayout(IGM, AccessorType, AccessorType,
                                        SubstitutionMap())) {
  if (IGM.DebugInfo)
    IGM.DebugInfo->emitArtificialFunction(IGF, IGF.CurFn);
}

static llvm::Value *lookupWitnessTable(IRGenFunction &IGF, llvm::Value *witness,
                                       ProtocolDecl *protocol) {
  assert(Lowering::TypeConverter::protocolRequiresWitnessTable(protocol));

  auto &IGM = IGF.IGM;
  llvm::Value *protocolDescriptor = IGM.getAddrOfProtocolDescriptor(protocol);

  bool signedProtocolDescriptor = IGM.getAvailabilityRange().isContainedIn(
    IGM.Context.getSignedConformsToProtocolAvailability());

  auto conformsToProtocolFunctionPointer = signedProtocolDescriptor ?
    IGM.getConformsToProtocol2FunctionPointer() :
    IGM.getConformsToProtocolFunctionPointer();

  // Sign the protocol descriptor.
  auto schema = IGF.IGM.getOptions().PointerAuth.ProtocolDescriptorsAsArguments;
  if (schema && signedProtocolDescriptor) {
    auto authInfo = PointerAuthInfo::emit(
        IGF, schema, nullptr,
        PointerAuthEntity::Special::ProtocolDescriptorAsArgument);
    protocolDescriptor = emitPointerAuthSign(IGF, protocolDescriptor, authInfo);
  }

  auto *witnessTable = IGF.Builder.CreateCall(
      conformsToProtocolFunctionPointer, {witness, protocolDescriptor});

  auto failBB = IGF.createBasicBlock("missing-witness");
  auto contBB = IGF.createBasicBlock("");

  auto isNull = IGF.Builder.CreateICmpEQ(
    witnessTable, llvm::ConstantPointerNull::get(IGM.WitnessTablePtrTy));
  IGF.Builder.CreateCondBr(isNull, failBB, contBB);

  // This operation shouldn't fail because the compiler should have
  // checked that the given witness conforms to the protocol. If it
  // does fail then accessor should trap.
  {
    IGF.Builder.emitBlock(failBB);
    IGF.emitTrap("missing witness table", /*EmitUnreachable=*/true);
  }

  IGF.Builder.emitBlock(contBB);

  return witnessTable;
}

/// Load the type metadata of a native Swift actor instance, avoiding
/// `object_getClass` on platforms without ObjC interop
static llvm::Value *emitActorMetadataRef(IRGenFunction &IGF,
                                         llvm::Value *actor) {
  auto &IGM = IGF.IGM;

  if (!IGM.ObjCInterop) {
    llvm::Value *slot =
      IGF.Builder.CreateBitCast(actor, IGM.TypeMetadataPtrPtrTy);
    return IGF.Builder.CreateLoad(
      Address(slot, IGM.TypeMetadataPtrTy, IGM.getPointerAlignment()));
  }

  return emitHeapMetadataRefForUnknownHeapObject(IGF, actor);
}

void DistributedAccessor::emitReturn(llvm::Value *errorValue) {
  Explosion voidResult;

  Explosion error;
  error.add(errorValue);

  emitAsyncReturn(IGF, AsyncLayout, getResultType(), AccessorType, voidResult,
                  error, getErrorType());
}

void DistributedAccessor::emit() {
  auto params = IGF.collectParameters();

  unsigned numAsyncContextParams =
      (unsigned)AsyncFunctionArgumentIndex::Context + 1;
  (void)params.claim(numAsyncContextParams);

  // A container that produces argument values.
  auto *decoder = params.claimNext();
  // `swift.type**` that holds the argument types. The body decodes the
  // arguments at the types of the parameters of the target, so they are not
  // needed.
  (void)params.claimNext();
  // UnsafeRawPointer that is used to store the result.
  auto *resultBuffer = params.claimNext();
  // UnsafeRawPointer that represents a list of substitutions
  auto *substitutions = params.claimNext();
  // UnsafeRawPointer that represents a list of witness tables
  auto *witnessTables = params.claimNext();
  // Integer that represented the number of witness tables
  auto *numWitnessTables = params.claimNext();
  // Reference to a `self` of the actor to be called.
  auto *actorSelf = params.claimNext();
  // The same actor as above, erased to `(any Actor)?`; or nil when the actor
  // is remote.
  llvm::Value *isolatedActor = nullptr;
  llvm::Value *isolatedActorWTable = nullptr;
  if (hasIsolatedActorParameter()) {
    isolatedActor = params.claimNext();
    isolatedActorWTable = params.claimNext();
  }
  // Metadata that represents passed in the invocation decoder.
  auto *decoderType = params.claimNext();
  // Witness table for decoder conformance to DistributedTargetInvocationDecoder
  auto *decoderWitnessTable = params.claimNext();

  // Preliminary: Setup async context for this accessor.
  {
    auto fpKind = FunctionPointerKind::defaultAsync();
    auto asyncContextIdx =
        Signature::forAsyncEntry(IGM, AccessorType, fpKind)
            .getAsyncContextIndex();

    auto entity = getAccessorLinking(Target);
    emitAsyncFunctionEntry(IGF, AsyncLayout, entity, asyncContextIdx);
    emitAsyncFunctionPointer(IGM, IGF.CurFn, entity, AsyncLayout.getSize());
  }

  // The body is:
  //
  //   sil private @...TETwF : $@convention(thin) @async
  //       <Thunk generic params..., D where D : DistributedTargetInvocationDecoder>
  //       (@inout D, Builtin.RawPointer, @guaranteed Actor
  //        [, @guaranteed Optional<any Actor>])
  //       -> @error any Error
  //
  // where the trailing isolation is only present if the thunk is
  // `nonisolated(nonsending)`.
  auto bodyTy = Body->getLoweredFunctionType();
  GenericContextScope scope(IGM, bodyTy->getInvocationGenericSignature());
  auto genericArgs = getDistributedAccessorBodyGenericArguments(
      IGM, bodyTy, TargetType,
      /*bindSelfFromActor=*/isa<AbstractFunctionDecl *>(Target));
  assert(genericArgs && "unsupported distributed accessor body");
  auto fpKind = classifyFunctionPointerKind(Body);
  auto signature = IGM.getSignature(bodyTy, fpKind);
  auto *asyncFnPtr = llvm::ConstantExpr::getBitCast(
      IGM.getAddrOfAsyncFunctionPointer(Body), IGM.PtrTy);
  auto fnPtr = FunctionPointer::forDirect(
      FunctionPointer::Kind(bodyTy), asyncFnPtr,
      IGM.getAddrOfSILFunction(Body, NotForDefinition), signature);

  CalleeInfo info{bodyTy, bodyTy, SubstitutionMap()};
  Callee callee(std::move(info), fnPtr);
  auto emission =
      getCallEmission(IGF, callee.getSwiftContext(), std::move(callee));

  Explosion args;
  args.add(decoder);
  args.add(resultBuffer);
  args.add(actorSelf);

  // The isolation to enter a `nonisolated(nonsending)` thunk on. If the
  // runtime does not pass it, it is nil and the body hops to the generic
  // executor.
  if (targetHasIsolatedActorParameter()) {
    if (isolatedActor) {
      args.add(isolatedActor);
      args.add(isolatedActorWTable);
    } else {
      args.add(llvm::ConstantPointerNull::get(IGM.PtrTy));
      args.add(llvm::ConstantPointerNull::get(IGM.PtrTy));
    }
  }

  // Make sure that the runtime provides the expected number of witness
  // tables for the generic signature of the thunk.
  if (TargetType->getInvocationGenericSignature().isEffectivelyGeneric()) {
    auto contBB = IGF.createBasicBlock("");
    auto unreachableBB = IGF.createBasicBlock("incorrect-witness-tables");
    auto incorrectNum = IGF.Builder.CreateICmpNE(
        numWitnessTables,
        llvm::ConstantInt::get(IGM.SizeTy, genericArgs->NumWitnessTables));
    IGF.Builder.CreateCondBr(incorrectNum, unreachableBB, contBB);
    IGF.Builder.emitBlock(unreachableBB);
    IGF.Builder.CreateUnreachable();
    IGF.Builder.emitBlock(contBB);
  }

  // The generic arguments of the body, bound from the runtime's buffers and
  // the decoder's metadata and conformance.
  auto loadSlot = [&](llvm::Value *buffer, unsigned slot, llvm::Type *ty,
                      const llvm::Twine &name) -> llvm::Value * {
    auto addr = IGF.emitAddressAtOffset(
        buffer, Offset(Size(slot * IGM.getPointerSize())), ty,
        IGM.getPointerAlignment());
    return IGF.Builder.CreateLoad(addr, name);
  };
  llvm::Value *actorMetadata = nullptr;
  auto getActorMetadata = [&]() {
    if (!actorMetadata)
      actorMetadata = emitActorMetadataRef(IGF, actorSelf);
    return actorMetadata;
  };
  for (auto &arg : genericArgs->Arguments) {
    switch (arg.Kind) {
    case DistributedAccessorBodyGenericArgument::Source::DecoderMetadata:
      args.add(decoderType);
      break;
    case DistributedAccessorBodyGenericArgument::Source::DecoderWitnessTable:
      args.add(decoderWitnessTable);
      break;
    case DistributedAccessorBodyGenericArgument::Source::Substitution:
      args.add(loadSlot(substitutions, arg.Slot, IGM.TypeMetadataPtrTy,
                        "substitution"));
      break;
    case DistributedAccessorBodyGenericArgument::Source::WitnessTable:
      args.add(loadSlot(witnessTables, arg.Slot, IGM.WitnessTablePtrTy,
                        "witness-table"));
      break;
    case DistributedAccessorBodyGenericArgument::Source::ActorMetadata:
      args.add(getActorMetadata());
      break;
    case DistributedAccessorBodyGenericArgument::Source::ActorWitnessTable:
      args.add(lookupWitnessTable(IGF, getActorMetadata(), arg.Protocol));
      break;
    }
  }

  emission->begin();
  emission->setArgs(args, /*isOutlined=*/false, /*witnessMetadata=*/nullptr);

  Explosion result;
  emission->emitToExplosion(result, /*isOutlined=*/false);
  assert(result.empty());

  Address errorSlot =
      emission->getCalleeErrorSlot(getErrorType(), /*isCalleeAsync=*/true);
  llvm::Value *error = IGF.Builder.CreateLoad(errorSlot);
  emission->end();

  emitReturn(error);
}

SILType DistributedAccessor::getResultType() const {
  SILFunctionConventions conv(
      AccessorType,
      IGF.IGM.silConv);
  return conv.getSILResultType(IGM.getMaximalTypeExpansionContext());
}

SILType DistributedAccessor::getErrorType() const {
  SILFunctionConventions conv(
      AccessorType,
      IGF.IGM.silConv);
  return conv.getSILErrorType(IGM.getMaximalTypeExpansionContext());
}
