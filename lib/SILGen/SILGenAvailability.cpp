//===--- SILGenAvailability.cpp - SILGen for availability queries ---------===//
//
// This source file is part of the Swift.org open source project
//
// Copyright (c) 2022 - 2025 Apple Inc. and the Swift project authors
// Licensed under Apache License v2.0 with Runtime Library Exception
//
// See https://swift.org/LICENSE.txt for license information
// See https://swift.org/CONTRIBUTORS.txt for the list of Swift project authors
//
//===----------------------------------------------------------------------===//

#include "SILGenFunction.h"
#include "SILGenFunctionBuilder.h"
#include "Scope.h"
#include "swift/AST/AvailabilityContext.h"
#include "swift/Basic/Assertions.h"
#include "swift/SIL/SILDeclRef.h"

using namespace swift;
using namespace Lowering;

/// Emit literals for each of element in `values`, populating `results` with the
/// corresponding `SILValue`.
static void emitIntegerLiterals(SILLocation loc, SILGenBuilder &B,
                                ASTContext &ctx, ArrayRef<unsigned> values,
                                llvm::SmallVectorImpl<SILValue> &results) {

  SILType wordType = SILType::getBuiltinWordType(ctx);
  for (auto value : values) {
    results.emplace_back(B.createIntegerLiteral(loc, wordType, value));
  }
}

/// Returns the declaration of the C function named `name` that queries the
/// availability of a versioned custom domain. The function has the signature
/// `int name(unsigned major, unsigned minor, unsigned patch)`.
static SILFunction *getVersionedCustomDomainPredicate(SILGenModule &SGM,
                                                      SILLocation loc,
                                                      StringRef name) {
  if (auto *fn = SGM.M.lookUpFunction(name))
    return fn;

  auto &ctx = SGM.getASTContext();
  auto uint32Type = ctx.getUInt32Type();
  auto int32Type = ctx.getInt32Type();
  ASSERT(uint32Type && int32Type);

  SILParameterInfo versionParam(uint32Type->getCanonicalType(),
                                ParameterConvention::Direct_Unowned);
  SILParameterInfo params[] = {versionParam, versionParam, versionParam};
  SILResultInfo result(int32Type->getCanonicalType(),
                       ResultConvention::Unowned);

  auto repr = SILFunctionType::Representation::CFunctionPointer;
  auto *clangFnType = ctx.getCanonicalClangFunctionType(params, result, repr);
  auto extInfo = SILFunctionType::ExtInfoBuilder()
                     .withRepresentation(repr)
                     .withClangFunctionType(clangFnType)
                     .build();
  auto fnType = SILFunctionType::get(
      /*genericSig=*/nullptr, extInfo, SILCoroutineKind::None,
      ParameterConvention::Direct_Unowned, params, /*yields=*/{}, result,
      /*errorResult=*/std::nullopt, SubstitutionMap(), SubstitutionMap(), ctx);

  SILGenFunctionBuilder builder(SGM);
  return builder.getOrCreateFunction(
      loc, name, SILLinkage::PublicExternal, fnType,
      ActorIsolation::forUnspecified(), IsBare, IsNotTransparent,
      IsNotSerialized, IsNotDynamic, IsNotDistributed, IsNotRuntimeAccessible);
}

/// Emits a call to the predicate of a versioned custom domain that was defined
/// with `-define-dynamic-versioned-availability-domain`, passing `rawArgs` as
/// the components of the queried version. Returns the `Builtin.Int1` result.
static SILValue
emitVersionedCustomDomainPredicateCall(SILGenFunction &SGF, SILLocation loc,
                                       const CustomAvailabilityDomain *domain,
                                       ArrayRef<unsigned> rawArgs) {
  auto *predicate = getVersionedCustomDomainPredicate(
      SGF.SGM, loc, domain->getPredicateSymbol().str());

  auto fnConv = predicate->getConventions();
  ASSERT(rawArgs.size() == fnConv.getNumSILArguments());

  llvm::SmallVector<SILValue, 3> args;
  for (auto i : indices(rawArgs))
    args.push_back(SGF.emitWrapIntegerLiteral(
        loc, fnConv.getSILArgumentType(i, SGF.B.getTypeExpansionContext()),
        rawArgs[i]));

  auto *fnRef = SGF.B.createFunctionRef(loc, predicate);
  SILValue result = SGF.emitUnwrapIntegerResult(
      loc, SGF.B.createApply(loc, fnRef, SubstitutionMap(), args));

  // The predicate returns a C `int` that is nonzero if the domain is available.
  auto resultType = result->getType();
  auto *zero = SGF.B.createIntegerLiteral(loc, resultType, 0);
  return SGF.B.createBuiltinBinaryFunction(
      loc, "cmp_ne", resultType,
      SILType::getBuiltinIntegerType(1, SGF.getASTContext()), {result, zero});
}

/// Emits a call to `queryDecl`, a function that takes `Builtin.Word` arguments
/// and returns `Builtin.Int1`.
static SILValue emitQueryDeclCall(SILGenFunction &SGF, SILLocation loc,
                                  FuncDecl *queryDecl,
                                  ArrayRef<unsigned> rawArgs) {
  auto queryType = queryDecl->getInterfaceType()->getAs<FunctionType>();
  ASSERT(queryType);
  ASSERT(queryType->getResult()->getAs<BuiltinIntegerType>());

  auto queryParams = queryType->getParams();
  ASSERT(rawArgs.size() == queryParams.size());

  llvm::SmallVector<SILValue, 6> silArgs;
  emitIntegerLiterals(loc, SGF.B, SGF.getASTContext(), rawArgs, silArgs);

  auto declRef = SILDeclRef(queryDecl);
  SILValue availabilityGTEFn = SGF.emitGlobalFunctionRef(
      loc, declRef,
      SGF.getConstantInfo(SGF.getTypeExpansionContext(), declRef));

  return SGF.B.createApply(loc, availabilityGTEFn, SubstitutionMap(), silArgs);
}

static SILValue emitAvailabilityCheck(SILGenFunction &SGF, SILLocation loc,
                                      const AvailabilityQuery &query) {
  auto &ctx = SGF.getASTContext();
  SILType i1 = SILType::getBuiltinIntegerType(1, SGF.getASTContext());
  auto &B = SGF.B;

  // If the query's result is known at compile time, emit a constant.
  if (auto constantResult = query.getConstantResult())
    return B.createIntegerLiteral(loc, i1, *constantResult);

  llvm::SmallVector<unsigned, 6> rawArgs;
  SILValue result;
  if (auto queryDecl = query.getDynamicQueryDeclAndArguments(rawArgs, ctx)) {
    result = emitQueryDeclCall(SGF, loc, queryDecl, rawArgs);
  } else if (auto *customDomain = query.getDomain().getCustomDomain();
             customDomain && customDomain->isVersioned() &&
             !customDomain->getPredicateSymbol().empty()) {
    // Versioned custom domains that are defined on the command line are
    // queried by calling the C function that was named in the definition.
    result =
        emitVersionedCustomDomainPredicateCall(SGF, loc, customDomain, rawArgs);
  } else {
    // FIXME: [availability] Once dynamic custom domains have decls,
    // DEBUG_ASSERT.
    return B.createIntegerLiteral(loc, i1, !query.isUnavailability());
  }

  // If this is an unavailability check, invert the result using 1-bit xor
  // with 1.
  if (query.isUnavailability()) {
    SILValue one = B.createIntegerLiteral(loc, i1, 1);
    result = B.createBuiltinBinaryFunction(loc, "xor", i1, i1, {result, one});
  }

  return result;
}

/// Given a value, extracts all elements to `result` from this value if it's a
/// tuple. Otherwise, add this value directly to `result`.
static void extractAllElements(SILValue val, SILLocation loc,
                               SILBuilder &builder,
                               SmallVectorImpl<SILValue> &result) {
  auto &fn = builder.getFunction();
  auto tupleType = val->getType().getAs<TupleType>();
  if (!tupleType) {
    result.push_back(val);
    return;
  }
  if (!fn.hasOwnership()) {
    for (auto i : range(tupleType->getNumElements()))
      result.push_back(builder.createTupleExtract(loc, val, i));
    return;
  }
  if (tupleType->getNumElements() == 0)
    return;
  builder.emitDestructureValueOperation(loc, val, result);
}

static Type getResultInterfaceType(AbstractFunctionDecl *AFD) {
  if (auto *FD = dyn_cast<FuncDecl>(AFD))
    return FD->getResultInterfaceType();

  if (auto *CD = dyn_cast<ConstructorDecl>(AFD))
    return CD->getResultInterfaceType();

  llvm_unreachable("Unhandled AbstractFunctionDecl type");
}

/// Emit the following branch SIL instruction:
/// \verbatim
/// if #available(OSVersion) {
///   <availableBB>
/// } else {
///   <unavailableBB>
/// }
/// \endverbatim
static void emitBackDeployIfAvailableCondition(SILGenFunction &SGF,
                                               AbstractFunctionDecl *AFD,
                                               SILLocation loc,
                                               SILBasicBlock *availableBB,
                                               SILBasicBlock *unavailableBB) {
  auto &B = SGF.B;
  SILValue booleanTestValue;
  if (auto query = AFD->getBackDeploymentAvailabilityQuery()) {
    booleanTestValue = emitAvailabilityCheck(SGF, loc, *query);
  } else {
    // Some logic has gone wrong if we've gotten here but lets fail gracefully
    // and emit a branch that always succeeds.
    SILType i1 = SILType::getBuiltinIntegerType(1, SGF.getASTContext());
    booleanTestValue = B.createIntegerLiteral(loc, i1, true);
  }
  B.createCondBranch(loc, booleanTestValue, availableBB, unavailableBB);
}

/// Emits a function or method application, forwarding parameters.
static void emitBackDeployForwardApplyAndReturnOrThrow(
    SILGenFunction &SGF, AbstractFunctionDecl *AFD, SILLocation loc,
    SILDeclRef function, SmallVector<SILValue, 8> &params) {
  // Only statically dispatched class methods are supported.
  if (auto classDecl = dyn_cast<ClassDecl>(AFD->getDeclContext())) {
    assert(classDecl->isFinal() || AFD->isFinal() ||
           AFD->hasForcedStaticDispatch());
  }

  TypeExpansionContext TEC = SGF.getTypeExpansionContext();
  auto fnType = SGF.SGM.Types.getConstantOverrideType(TEC, function);
  auto silFnType =
      SILType::getPrimitiveObjectType(fnType).castTo<SILFunctionType>();
  SILFunctionConventions fnConv(
      silFnType, SILAddressConventions::forFunction(SGF.F));

  SILValue functionRef = SGF.emitGlobalFunctionRef(loc, function);

  // Only if the callee is generic, provide a forwarding substitution map.
  SubstitutionMap subs;
  if (fnType->getInvocationGenericSignature())
    subs = SGF.F.getForwardingSubstitutionMap();

  SmallVector<SILValue, 4> directResults;

  // If the function is a coroutine, we need to use 'begin_apply'.
  if (silFnType->isCoroutine()) {
    assert(!silFnType->hasErrorResult() && "throwing coroutine?");

    // Apply the coroutine, yield the result, and finally branch to either the
    // terminal return or unwind basic block via intermediate basic blocks. The
    // intermediates are needed to avoid forming critical edges.
    SILBasicBlock *resumeBB = SGF.createBasicBlock();
    SILBasicBlock *unwindBB = SGF.createBasicBlock();

    auto *apply = SGF.B.createBeginApply(loc, functionRef, subs, params);

    SmallVector<SILValue, 4> yields;
    auto yieldResults = apply->getYieldedValues();
    yields.append(yieldResults.begin(), yieldResults.end());

    SGF.B.createYield(loc, yields, resumeBB, unwindBB);

    // Emit resume block.
    SGF.B.emitBlock(resumeBB);
    SGF.B.createEndApply(loc, apply->getTokenResult(),
                         SILType::getEmptyTupleType(SGF.getASTContext()));
    if (apply->isCalleeAllocated()) {
      SGF.B.createDeallocStack(loc, apply->getCalleeAllocationResult());
    }

    SGF.B.createBranch(loc, SGF.ReturnDest.getBlock());

    // Emit unwind block.
    SGF.B.emitBlock(unwindBB);
    SGF.B.createEndApply(loc, apply->getTokenResult(),
                         SILType::getEmptyTupleType(SGF.getASTContext()));

    if (apply->isCalleeAllocated()) {
      SGF.B.createDeallocStack(loc, apply->getCalleeAllocationResult());
    }

    SGF.B.createBranch(loc, SGF.CoroutineUnwindDest.getBlock());
    return;
  }

  // Use try_apply for functions that throw.
  if (silFnType->hasErrorResult()) {
    // Apply the throwing function and forward the results and the error to the
    // return/throw blocks via intermediate basic blocks. The intermediates
    // are needed to avoid forming critical edges.
    SILBasicBlock *normalBB = SGF.createBasicBlock();
    SILBasicBlock *errorBB = SGF.createBasicBlock();

    SGF.B.createTryApply(loc, functionRef, subs, params, normalBB, errorBB);

    // Emit error block.
    SGF.B.emitBlock(errorBB);
    if (fnConv.hasIndirectSILErrorResults()) {
      // For an indirect error result (e.g. an address-only typed throw), the
      // callee has already written the error into the indirect error result
      // address that we forwarded to it, which is this thunk's own error
      // result. The error block therefore takes no argument; just rethrow.
      SGF.B.createBranch(loc, SGF.ThrowDest.getBlock());
    } else {
      ManagedValue error = SGF.B.createPhi(
          SGF.F.mapTypeIntoEnvironment(fnConv.getSILErrorType(TEC)),
          OwnershipKind::Owned);
      SGF.B.createBranch(loc, SGF.ThrowDest.getBlock(), {error});
    }

    // Emit normal block.
    SGF.B.emitBlock(normalBB);
    SILValue result = normalBB->createPhiArgument(
        SGF.F.mapTypeIntoEnvironment(fnConv.getSILResultType(TEC)),
        OwnershipKind::Owned);
    SmallVector<SILValue, 4> directResults;
    extractAllElements(result, loc, SGF.B, directResults);

    SGF.B.createBranch(loc, SGF.ReturnDest.getBlock(), directResults);
    return;
  }

  // The original function is neither throwing nor a coroutine. Apply it and
  // forward its results straight to the return block.
  auto *apply = SGF.B.createApply(loc, functionRef, subs, params);
  extractAllElements(apply, loc, SGF.B, directResults);

  SGF.B.createBranch(loc, SGF.ReturnDest.getBlock(), directResults);
}

SILValue
SILGenFunction::emitIfAvailableQuery(SILLocation loc,
                                     PoundAvailableInfo *availability) {
  auto &ctx = getASTContext();
  SILType i1 = SILType::getBuiltinIntegerType(1, ctx);

  if (!availability->getAvailabilityQuery() &&
      !ctx.LangOpts.DisableAvailabilityChecking) {
    // Sema computes the query as a side effect of building the availability
    // scopes that enclose it, and some of those scopes are only expanded on
    // demand.
    // FIXME: [availability] Request-ify availability query resolution.
    (void)AvailabilityContext::forLocation(availability->getStartLoc(),
                                           FunctionDC);
  }

  auto query = availability->getAvailabilityQuery();

  // The query may not have been computed by Sema under the following
  // conditions:
  // - Availability checking was disabled (-disable-availability-checking).
  // - The query was marked invalid in the AST for a non-fatal reason.
  //
  // Otherwise, there's a bug in Sema.
  DEBUG_ASSERT(query || availability->isInvalid() ||
               ctx.LangOpts.DisableAvailabilityChecking);

  // If Sema skipped the query then treat the condition as if it always
  // evaluates true.
  if (!query)
    return B.createIntegerLiteral(loc, i1, !availability->isUnavailability());

  return emitAvailabilityCheck(*this, loc, *query);
}

SILValue SILGenFunction::emitAvailabilityQuery(SILLocation loc,
                                               const AvailabilityQuery &query) {
  return emitAvailabilityCheck(*this, loc, query);
}

/// Whether \p decl is back-deployed because it is a member of a back-deployed
/// type, rather than because it is marked \c @backDeployed itself.
static bool inheritsBackDeployment(ValueDecl *decl) {
  const Decl *owner = decl;
  if (auto *accessor = dyn_cast<AccessorDecl>(decl))
    owner = accessor->getStorage();
  return !owner->getAttrs().hasAttribute<BackDeployedAttr>();
}

bool SILGenModule::requiresBackDeploymentThunk(ValueDecl *decl,
                                               ResilienceExpansion expansion) {
  auto &ctx = getASTContext();
  auto attrAndRange = decl->getBackDeployedAttrAndRange();

  // A member of a back-deployed type needs the thunk unless the deployment
  // targets guarantee that its original is available, on the primary target
  // and on any target variant, consistent with whether this module emits its
  // own copy of the type.
  std::optional<AvailabilityQuery> inheritedQuery;
  if (inheritsBackDeployment(decl)) {
    inheritedQuery = decl->getBackDeploymentAvailabilityQuery();
    if (!inheritedQuery)
      return false;
  } else if (!attrAndRange) {
    return false;
  }

  switch (expansion) {
  case ResilienceExpansion::Minimal:
    // In a minimal resilience expansion we must always call the back deployment
    // thunk since we can't predict the deployment targets of the modules that
    // might inline the call.
    return true;
  case ResilienceExpansion::Maximal:
    // FIXME: We can skip thunking if we're in the same module.
    break;
  }

  if (inheritedQuery)
    return !inheritedQuery->isAlwaysTrueForDeploymentTargets(ctx);

  // Use of a back deployment thunk is unnecessary if the deployment target is
  // high enough that the ABI implementation of the back deployed declaration is
  // guaranteed to be available.
  auto deploymentAvailability = AvailabilityRange::forDeploymentTarget(ctx);
  if (deploymentAvailability.isContainedIn(attrAndRange->second))
    return false;

  return true;
}

SILDeclRef
SILGenModule::getBackDeploymentEntryPoint(SILDeclRef constant,
                                          ResilienceExpansion expansion) {
  // Back deployment thunks are only emitted for the primary entry points of
  // functions, accessors, and initializers.
  switch (constant.kind) {
  case SILDeclRef::Kind::Func:
  case SILDeclRef::Kind::Allocator:
    break;
  default:
    return constant;
  }

  if (constant.isForeign || constant.getDerivativeFunctionIdentifier() ||
      constant.backDeploymentKind != SILDeclRef::BackDeploymentKind::None)
    return constant;

  if (!requiresBackDeploymentThunk(constant.getDecl(), expansion))
    return constant;

  return constant.asBackDeploymentKind(SILDeclRef::BackDeploymentKind::Thunk);
}

void SILGenFunction::emitBackDeploymentThunk(SILDeclRef thunk) {
  // Generate code equivalent to:
  //
  //  func X_thunk(...) async throws -> ... {
  //    if #available(...) {
  //      return try await X(...)
  //    } else {
  //      return try await X_fallback(...)
  //    }
  //  }

  assert(thunk.isBackDeploymentThunk());

  auto loc = thunk.getAsRegularLocation();
  loc.markAutoGenerated();
  Scope scope(Cleanups, CleanupLocation(loc));
  auto AFD = cast<AbstractFunctionDecl>(thunk.getDecl());

  F.setGenericEnvironment(SGM.Types.getConstantGenericEnvironment(thunk));

  // Generate the thunk prolog by collecting parameters.
  SmallVector<ManagedValue, 4> params;
  SmallVector<ManagedValue, 4> indirectParams;
  SmallVector<ManagedValue, 4> indirectErrorResults;
  ManagedValue implicitIsolationParam;
  collectThunkParams(loc, params, &indirectParams, &indirectErrorResults,
                     &implicitIsolationParam);

  // Build up the list of arguments that we're going to invoke the real
  // function with.
  SmallVector<SILValue, 8> paramsForForwarding;
  for (auto indirectParam : indirectParams) {
    paramsForForwarding.emplace_back(indirectParam.getLValueAddress());
  }
  for (auto indirectErrorResult : indirectErrorResults) {
    paramsForForwarding.emplace_back(indirectErrorResult.getLValueAddress());
  }
  if (implicitIsolationParam) {
    paramsForForwarding.emplace_back(implicitIsolationParam.forward(*this));
  }

  for (auto param : params) {
    // We're going to directly call either the original function or the fallback
    // function with these arguments and then return. Therefore we just forward
    // the arguments instead of handling their ownership conventions.
    paramsForForwarding.emplace_back(param.forward(*this));
  }

  prepareEpilog(AFD,
                getResultInterfaceType(AFD),
                AFD->getEffectiveThrownErrorType(),
                CleanupLocation(AFD));

  SILBasicBlock *availableBB = createBasicBlock("availableBB");
  SILBasicBlock *unavailableBB = createBasicBlock("unavailableBB");

  //  if #available(...) {
  //    <availableBB>
  //  } else {
  //    <unavailableBB>
  //  }
  emitBackDeployIfAvailableCondition(*this, AFD, loc, availableBB,
                                     unavailableBB);

  // <availableBB>:
  //   return (try)? (await)? (self.)?X(...)
  {
    B.emitBlock(availableBB);
    SILDeclRef original =
        thunk.asBackDeploymentKind(SILDeclRef::BackDeploymentKind::None);
    emitBackDeployForwardApplyAndReturnOrThrow(*this, AFD, loc, original,
                                               paramsForForwarding);
  }

  // <unavailableBB>:
  //   return (try)? (await)? (self.)?X_fallback(...)
  {
    B.emitBlock(unavailableBB);
    SILDeclRef fallback =
        thunk.asBackDeploymentKind(SILDeclRef::BackDeploymentKind::Fallback);
    emitBackDeployForwardApplyAndReturnOrThrow(*this, AFD, loc, fallback,
                                               paramsForForwarding);
  }

  emitEpilog(AFD);
}
