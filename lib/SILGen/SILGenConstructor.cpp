//===--- SILGenConstructor.cpp - SILGen for constructors ------------------===//
//
// This source file is part of the Swift.org open source project
//
// Copyright (c) 2014 - 2017 Apple Inc. and the Swift project authors
// Licensed under Apache License v2.0 with Runtime Library Exception
//
// See https://swift.org/LICENSE.txt for license information
// See https://swift.org/CONTRIBUTORS.txt for the list of Swift project authors
//
//===----------------------------------------------------------------------===//

#include "ArgumentSource.h"
#include "Conversion.h"
#include "ExecutorBreadcrumb.h"
#include "Initialization.h"
#include "LValue.h"
#include "ManagedValue.h"
#include "RValue.h"
#include "SILGenFunction.h"
#include "Scope.h"
#include "swift/AST/CArrayProjection.h"
#include "swift/AST/GenericEnvironment.h"
#include "swift/AST/ParameterList.h"
#include "swift/AST/PropertyWrappers.h"
#include "swift/Basic/Assertions.h"
#include "swift/Basic/Generators.h"
#include "swift/SIL/SILArgument.h"
#include "swift/SIL/SILInstruction.h"
#include "swift/SIL/SILLocation.h"
#include "swift/SIL/SILUndef.h"
#include "swift/SIL/SILValue.h"
#include "swift/SIL/TypeLowering.h"
#include <map>

using namespace swift;
using namespace Lowering;

namespace {

class LoweredParamsInContextGenerator {
  SILGenFunction &SGF;
  ArrayRefGenerator<ArrayRef<SILParameterInfo>> loweredParams;

public:
  LoweredParamsInContextGenerator(SILGenFunction &SGF)
    : SGF(SGF),
      loweredParams(SGF.F.getLoweredFunctionType()->getParameters()) {
  }

  using reference = SILType;

  /// Get the original (unsubstituted into context) lowered parameter
  /// type information.
  SILParameterInfo getOrigInfo() const {
    return loweredParams.get();
  }

  SILType get() const {
    return SGF.getSILTypeInContext(loweredParams.get(),
                                   SGF.F.getLoweredFunctionType());
  }

  SILType claimNext() {
    auto param = get();
    advance();
    return param;
  }

  bool isFinished() const {
    return loweredParams.isFinished();
  }

  void advance() {
    loweredParams.advance();
  }

  void finish() {
    loweredParams.finish();
  }
};

} // end anonymous namespace

static ManagedValue emitManagedParameter(SILGenFunction &SGF, SILValue value,
                                         bool isOwned, SILLocation loc) {
  if (isOwned) {
    return SGF.emitManagedRValueWithCleanup(value);
  }
  if (value->getOwnershipKind() == OwnershipKind::Unowned)
    return ManagedValue::forUnownedObjectValue(value).ensurePlusOne(SGF, loc);
  return ManagedValue::forBorrowedRValue(value);
}

static SILValue emitConstructorMetatypeArg(SILGenFunction &SGF,
                                           ValueDecl *decl) {
  // In addition to the declared arguments, the constructor implicitly takes
  // the metatype as its first argument, like a static function.
  auto metatypeTy = MetatypeType::get(
      decl->getDeclContext()->getSelfInterfaceType());
  auto *DC = decl->getInnermostDeclContext();
  auto &ctx = SGF.getASTContext();
  auto VD =
      new (ctx) ParamDecl(SourceLoc(), SourceLoc(),
                          ctx.getIdentifier("$metatype"), SourceLoc(),
                          ctx.getIdentifier("$metatype"), DC);
  VD->setSpecifier(ParamSpecifier::Default);
  VD->setInterfaceType(metatypeTy);

  return SGF.F.begin()->createFunctionArgument(
      SGF.getLoweredTypeForFunctionArgument(DC->mapTypeIntoEnvironment(metatypeTy)),
      VD);
}

// FIXME: Consolidate this with SILGenProlog
static RValue emitImplicitValueConstructorArg(SILGenFunction &SGF,
                                              SILLocation loc,
                                              CanType interfaceType,
                                              DeclContext *DC,
                      LoweredParamsInContextGenerator &loweredParamTypes,
                                        Initialization *argInit = nullptr) {
  auto type = DC->mapTypeIntoEnvironment(interfaceType)->getCanonicalType();

  // Restructure tuple arguments.
  if (auto tupleIfaceTy = dyn_cast<TupleType>(interfaceType)) {
    // If we don't have a context to emit into, but we have a tuple
    // that contains pack expansions, create a temporary.
    TemporaryInitializationPtr tempInit;
    if (!argInit && tupleIfaceTy.containsPackExpansionType()) {
      tempInit = SGF.emitTemporary(loc, SGF.getTypeLowering(type));
      argInit = tempInit.get();
    }

    // Split the initialization into element initializations if we have
    // one.  We should never have to deal with an initialization that
    // can't be split here.
    assert(!argInit || argInit->canSplitIntoTupleElements());
    SmallVector<InitializationPtr> initsBuf;
    MutableArrayRef<InitializationPtr> eltInits;
    if (argInit) {
      eltInits = argInit->splitIntoTupleElements(SGF, loc, type, initsBuf);
      assert(eltInits.size() == tupleIfaceTy->getNumElements());
    }

    RValue tuple(type);

    for (auto eltIndex : range(tupleIfaceTy->getNumElements())) {
      auto eltIfaceType = tupleIfaceTy.getElementType(eltIndex);
      auto eltInit = (argInit ? eltInits[eltIndex].get() : nullptr);
      RValue element = emitImplicitValueConstructorArg(SGF, loc, eltIfaceType,
                                                       DC, loweredParamTypes,
                                                       eltInit);
      if (argInit) {
        assert(element.isInContext());
      } else {
        tuple.addElement(std::move(element));
      }
    }

    // If we created a temporary initializer above, finish it and claim
    // the managed buffer.
    if (tempInit) {
      tempInit->finishInitialization(SGF);

      auto tupleValue = tempInit->getManagedAddress();
      if (tupleValue.getType().isLoadable(SGF.F)) {
        tupleValue = SGF.B.createLoadTake(loc, tupleValue);
      }

      return RValue(SGF, loc, type, tupleValue);

    // Otherwise, if we have an emitInto, return forInContext().
    } else if (argInit) {
      argInit->finishInitialization(SGF);
      return RValue::forInContext();
    }

    return tuple;
  }

  auto &AC = SGF.getASTContext();
  auto VD = new (AC) ParamDecl(SourceLoc(), SourceLoc(),
                               AC.getIdentifier("$implicit_value"),
                               SourceLoc(),
                               AC.getIdentifier("$implicit_value"),
                               DC);
  VD->setSpecifier(ParamSpecifier::Default);
  VD->setInterfaceType(interfaceType);

  auto origParamInfo = loweredParamTypes.getOrigInfo();
  auto argType = loweredParamTypes.claimNext();

  auto *arg = SGF.F.begin()->createFunctionArgument(argType, VD);
  bool argIsConsumed = origParamInfo.isConsumedInCallee();

  // If the lowered parameter is a pack expansion, copy/move the pack
  // into the initialization, which we assume is there.
  if (auto packTy = argType.getAs<SILPackType>()) {
    assert(isa<PackExpansionType>(interfaceType));
    assert(packTy->getNumElements() == 1);
    assert(argInit);
    assert(argInit->canPerformPackExpansionInitialization());

    auto expansionTy = packTy->getSILElementType(0);
    auto openedEnvAndEltTy =
      SGF.createOpenedElementValueEnvironment(expansionTy);
    auto openedEnv = openedEnvAndEltTy.first;
    auto eltTy = openedEnvAndEltTy.second;
    auto formalPackType = CanPackType::get(SGF.getASTContext(), {type});

    SGF.emitDynamicPackLoop(loc, formalPackType, /*component*/0, openedEnv,
                            []() -> SILBasicBlock * { return nullptr; },
                            [&](SILValue indexWithinComponent,
                                SILValue packExpansionIndex,
                                SILValue packIndex) {
      argInit->performPackExpansionInitialization(SGF, loc,
                                                  indexWithinComponent,
                                              [&](Initialization *eltInit) {
        auto eltAddr =
          SGF.B.createPackElementGet(loc, packIndex, arg, eltTy);
        ManagedValue eltMV =
            emitManagedParameter(SGF, eltAddr, argIsConsumed, loc);
        eltMV = SGF.B.createLoadIfLoadable(loc, eltMV);
        eltInit->copyOrInitValueInto(SGF, loc, eltMV, argIsConsumed);
        eltInit->finishInitialization(SGF);
      });
    });
    argInit->finishInitialization(SGF);
    return RValue::forInContext();
  }

  ManagedValue mvArg = emitManagedParameter(SGF, arg, argIsConsumed, loc);

  // This can happen if the value is resilient in the calling convention
  // but not resilient locally.
  if (argType.isAddress()) {
    mvArg = SGF.B.createLoadIfLoadable(loc, mvArg);
  }

  if (argInit) {
    argInit->copyOrInitValueInto(SGF, loc, mvArg, argIsConsumed);
    argInit->finishInitialization(SGF);
    return RValue::forInContext();
  }

  return RValue(SGF, loc, type, mvArg);
}

/// If the field has a property wrapper for which we will need to call the
/// wrapper type's init(wrappedValue:, ...), call the function that performs
/// that initialization and return the result. Otherwise, return \c arg.
static RValue maybeEmitPropertyWrapperInitFromValue(
    SILGenFunction &SGF,
    SILLocation loc,
    VarDecl *field,
    SubstitutionMap subs,
    RValue &&arg) {
  auto originalProperty = field->getOriginalWrappedProperty();
  if (!originalProperty ||
      !originalProperty->isPropertyMemberwiseInitializedWithWrappedType())
    return std::move(arg);

  auto initInfo = originalProperty->getPropertyWrapperInitializerInfo();
  if (!initInfo.hasInitFromWrappedValue())
    return std::move(arg);

  return SGF.emitApplyOfPropertyWrapperBackingInitializer(loc, originalProperty,
                                                          subs, std::move(arg));
}

static void
emitApplyOfInitAccessor(SILGenFunction &SGF, SILLocation loc,
                        AccessorDecl *accessor, SILValue selfValue,
                        Type selfIfaceTy, SILType selfTy,
                        RValue &&initialValue) {
  SmallVector<SILValue> arguments;

  // FIXME: We ought to be using the high-level call emission machinery instead
  // of hand writing this out.
  SILValue accessorRef =
      SGF.emitGlobalFunctionRef(loc, SGF.getAccessorDeclRef(accessor));
  auto fnType = accessorRef->getType().castTo<SILFunctionType>();
  SILFunctionConventions fnConv(fnType,
                                SILAddressConventions::forFunction(SGF.F));

  auto emitFieldReference = [&](VarDecl *field, bool forInit = false) {
    auto fieldTy =
        selfTy.getFieldType(field, SGF.SGM.M, SGF.getTypeExpansionContext());
    return SGF.B.createStructElementAddr(loc, selfValue, field,
                                         fieldTy.getAddressType());
  };

  // Project the fields in the `initializes` list, in result order.
  SmallVector<SILValue> initializedFieldAddrs;
  for (auto *property : accessor->getInitializedProperties())
    initializedFieldAddrs.push_back(
        emitFieldReference(property, /*forInit=*/true));

  // With lowered addresses, emit indirect @out results first.
  if (fnConv.useLoweredAddresses())
    arguments.append(initializedFieldAddrs.begin(),
                     initializedFieldAddrs.end());

  // `initialValue`
  {
    auto startArgIdx = fnConv.getSILArgIndexOfFirstParam();

    SmallVector<ManagedValue> initialValues;
    std::move(initialValue).getAll(initialValues);

    for (auto i : indices(initialValues)) {
      // If we need the argument in memory, materialize an address.
      auto paramInfo = fnConv.getParamInfoForSILArg(startArgIdx + i);
      ManagedValue arg = initialValues[i];
      if (fnConv.isSILIndirect(paramInfo) && !arg.getType().isAddress())
        arg = arg.materialize(SGF, loc);

      arguments.push_back(arg.forward(SGF));
    }
  }

  // And finally, all of the properties in `accesses` list which are
  // `inout` arguments.
  for (auto *property : accessor->getAccessedProperties()) {
    arguments.push_back(emitFieldReference(property));
  }

  // The `self` metatype.
  auto metatypeTy = MetatypeType::get(accessor->mapTypeIntoEnvironment(selfIfaceTy));
  arguments.push_back(SGF.B.createMetatype(loc, SGF.getLoweredType(metatypeTy)));

  SubstitutionMap subs;
  if (fnType->getInvocationGenericSignature()) {
    if (auto *env =
            accessor->getDeclContext()->getGenericEnvironmentOfContext()) {
      subs = env->getForwardingSubstitutionMap();
    }
  }

  auto *apply =
      SGF.B.createApply(loc, accessorRef, subs, arguments, ApplyOptions());

  // Under opaque values, store the directly-returned results
  // into `initializes` fields of `self`.
  if (!fnConv.useLoweredAddresses()) {
    SILValue result = apply;
    SmallVector<SILValue> results;
    switch (initializedFieldAddrs.size()) {
    case 0:
      break;
    case 1:
      results.push_back(result);
      break;
    default: {
      ASSERT(result->getType().is<TupleType>());
      auto *dti = SGF.B.createDestructureTuple(loc, result);
      llvm::append_range(results, dti->getAllResults());
      break;
    }
    }
    ASSERT(results.size() == initializedFieldAddrs.size());
    for (auto [value, fieldAddr] :
         llvm::zip_equal(results, initializedFieldAddrs))
      SGF.B.emitStoreValueOperation(loc, value, fieldAddr,
                                    StoreOwnershipQualifier::Init);
  }
}

static SubstitutionMap getSubstitutionsForPropertyInitializer(
    DeclContext *dc,
    NominalTypeDecl *nominal) {
  // We want a substitution list written in terms of the generic
  // signature of the type, with replacement archetypes from the
  // constructor's context (which might be in an extension of
  // the type, which adds additional generic requirements).
  if (auto *genericEnv = dc->getGenericEnvironmentOfContext()) {
    // Generate a set of substitutions for the initialization function,
    // whose generic signature is that of the type context, and whose
    // replacement types are the archetypes of the initializer itself.
    return SubstitutionMap::get(
      nominal->getGenericSignatureOfContext(),
      QuerySubstitutionMap{genericEnv->getForwardingSubstitutionMap()},
      LookUpConformanceInModule());
  }

  return SubstitutionMap();
}

static void emitImplicitValueConstructor(SILGenFunction &SGF,
                                         ConstructorDecl *ctor,
                                         MemberwiseInitKind initKind) {
  RegularLocation Loc(ctor);
  Loc.markAutoGenerated();

  if (ctor->requiresUnavailableDeclABICompatibilityStubs())
    SGF.emitApplyOfUnavailableCodeReached();

  AssertingManualScope functionLevelScope(SGF.Cleanups,
                                          CleanupLocation(Loc));

  auto loweredFunctionTy = SGF.F.getLoweredFunctionType();

  // FIXME: Handle 'self' along with the other arguments.
  assert(loweredFunctionTy->getNumResults() == 1);
  auto selfResultInfo = loweredFunctionTy->getResults()[0];
  auto *paramList = ctor->getParameters();
  auto *selfDecl = ctor->getImplicitSelfDecl();
  auto selfIfaceTy = selfDecl->getInterfaceType();
  SILType selfTy = SGF.getSILTypeInContext(selfResultInfo, loweredFunctionTy);

  auto *decl = selfTy.getStructDecl();
  assert(decl && "not a struct?!");

  std::multimap<VarDecl *, VarDecl *> initializedViaAccessor;
  decl->collectPropertiesInitializableByInitAccessors(initializedViaAccessor);

  // Emit the indirect return argument, if any.
  bool hasInitAccessors = !decl->getInitAccessorProperties().empty();
  SILValue resultSlot;
  if (selfTy.isAddress()) {
    auto &AC = SGF.getASTContext();
    auto VD = new (AC) ParamDecl(SourceLoc(), SourceLoc(),
                                 AC.getIdentifier("$return_value"),
                                 SourceLoc(),
                                 AC.getIdentifier("$return_value"),
                                 ctor);
    VD->setSpecifier(ParamSpecifier::InOut);
    VD->setInterfaceType(selfIfaceTy);
    resultSlot = SGF.F.begin()->createFunctionArgument(selfTy, VD);
  } else if (hasInitAccessors) {
    // Allocate "self" on stack which we are going to use to
    // reference/init fields and then load to return.
    resultSlot = SGF.emitTemporaryAllocation(Loc, selfTy);
  }

  LoweredParamsInContextGenerator loweredParams(SGF);

  // Emit the elementwise arguments.
  SmallVector<RValue, 4> elements;
  for (size_t i = 0, size = paramList->size(); i < size; ++i) {
    auto &param = paramList->get(i);

    elements.push_back(
      emitImplicitValueConstructorArg(
          SGF, Loc, param->getInterfaceType()->getCanonicalType(), ctor,
          loweredParams));
  }

  SGF.AllocatorMetatype = emitConstructorMetatypeArg(SGF, ctor);
  (void) loweredParams.claimNext();
  loweredParams.finish();

  auto subs = getSubstitutionsForPropertyInitializer(decl, decl);

  auto ctorProjection = getFormalCArrayProjection(ctor);
  auto convertArgumentForField = [&](VarDecl *field, SILType fieldTy,
                                     RValue &&arg) -> RValue {
    // If the stored property has an attached result builder and its
    // type is not a function type, the argument is a noescape closure
    // that needs to be called.
    if (field->getResultBuilderType()) {
      if (!field->getValueInterfaceType()
              ->lookThroughAllOptionalTypes()->is<AnyFunctionType>()) {
        auto resultTy = cast<FunctionType>(arg.getType()).getResult();
        arg = SGF.emitMonomorphicApply(
            Loc, std::move(arg).getAsSingleValue(SGF, Loc), {}, resultTy,
            resultTy, ApplyOptions(), std::nullopt, std::nullopt);
      }
    }

    // If the C array projection of this field does not match the projection of
    // the constructor, bitcast away the resulting type mismatch.
    if (ctorProjection &&
          getFormalCArrayProjection(field).value_or(*ctorProjection)
              != ctorProjection) {
      auto argValue = std::move(arg).getAsSingleValue(SGF, Loc);

      // InlineArrays too large to be loadable are passed by address.
      ManagedValue castValue;
      if (argValue.getType().isAddress())
        castValue = SGF.B.createUncheckedAddrCast(Loc, argValue,
                                                  fieldTy.getAddressType());
      else
        castValue = SGF.B.createUncheckedBitCast(Loc, argValue,
                                                 fieldTy.getObjectType());
      arg = RValue(SGF, Loc, fieldTy.getASTType(), castValue);
    }

    return std::move(arg);
  };

  // If we have an indirect return slot, initialize it in-place.
  if (resultSlot) {
    auto elti = elements.begin(), eltEnd = elements.end();

    llvm::SmallPtrSet<VarDecl *, 4> storedProperties;
    {
      auto properties = decl->getStoredProperties();
      storedProperties.insert(properties.begin(), properties.end());
    }

    for (auto *member : decl->getAllMembers()) {
      auto *field = dyn_cast<VarDecl>(member);
      if (!field)
        continue;

      if (initializedViaAccessor.count(field))
        continue;

      // Handle situations where this stored propery is initialized
      // via a call to an init accessor on some other property.
      if (auto *initAccessor = field->getAccessor(AccessorKind::Init)) {
        if (field->isMemberwiseInitialized(initKind, /*preferDeclared=*/true)) {
          assert(elti != eltEnd &&
                 "number of args does not match number of fields");

          emitApplyOfInitAccessor(SGF, Loc, initAccessor, resultSlot,
                                  selfIfaceTy, selfTy, std::move(*elti));
          ++elti;
          continue;
        } else {
          // If the property isn't memberwise initialized, emit the initial
          // value directly.
          // TODO: This matches the logic below, but should we be calling
          // the initializer generator instead to match what we do for
          // `emitMemberInitializationViaInitAccessor`?
          auto *init = field->getParentExecutableInitializer();
          ASSERT(init);
          FullExpr scope(SGF.Cleanups, field->getParentPatternBinding());
          auto rvalue = SGF.emitRValue(init);
          emitApplyOfInitAccessor(SGF, Loc, initAccessor, resultSlot,
                                  selfIfaceTy, selfTy, std::move(rvalue));
        }
      }

      // If this is not one of the stored properties, let's move on.
      if (!storedProperties.count(field))
        continue;

      auto fieldTy =
          selfTy.getFieldType(field, SGF.SGM.M, SGF.getTypeExpansionContext());
      SILValue slot =
        SGF.B.createStructElementAddr(Loc, resultSlot, field,
                                      fieldTy.getAddressType());

      if (SGF.getOptions().EnableImportPtrauthFieldFunctionPointers &&
          field->getPointerAuthQualifier().isPresent()) {
        slot = SGF.B.createBeginAccess(
            Loc, slot, SILAccessKind::Init, SILAccessEnforcement::Signed,
            /* noNestedConflict */ false, /* fromBuiltin */ false);
      }
      InitializationPtr init(new KnownAddressInitialization(slot));

      // If it's memberwise initialized, do so now.
      if (field->isMemberwiseInitialized(initKind, /*preferDeclared=*/false)) {
        assert(elti != eltEnd &&
               "number of args does not match number of fields");
        (void)eltEnd;
        FullExpr scope(SGF.Cleanups, field->getParentPatternBinding());

        RValue arg = std::move(*elti);
        arg = convertArgumentForField(field, fieldTy, std::move(arg));

        maybeEmitPropertyWrapperInitFromValue(SGF, Loc, field, subs,
                                              std::move(arg))
          .forwardInto(SGF, Loc, init.get());
        ++elti;
      } else {
        // TODO: This doesn't correctly take into account destructuring
        // pattern bindings on `let`s, for example `let (a, b) = foo()`. In
        // cases like that, we ought to evaluate the initializer expression once
        // and then do a pattern assignment to the variables in the pattern.
        // That case is currently forbidden with an "unsupported" error message
        // in Sema.
        
        assert(field->getTypeInContext()->getReferenceStorageReferent()->isEqual(
                   field->getParentExecutableInitializer()->getType()) &&
               "Initialization of field with mismatched type!");

        // Cleanup after this initialization.
        FullExpr scope(SGF.Cleanups, field->getParentPatternBinding());

        // If this is a property wrapper backing storage var that isn't
        // memberwise initialized and has an original wrapped value, apply
        // the property wrapper backing initializer.
        if (auto *wrappedVar = field->getOriginalWrappedProperty()) {
          auto initInfo = wrappedVar->getPropertyWrapperInitializerInfo();
          auto *placeholder = initInfo.getWrappedValuePlaceholder();
          if (placeholder && placeholder->getOriginalWrappedValue()) {
            auto arg = SGF.emitRValue(placeholder->getOriginalWrappedValue());
            maybeEmitPropertyWrapperInitFromValue(SGF, Loc, field, subs,
                                                  std::move(arg))
              .forwardInto(SGF, Loc, init.get());
            continue;
          }
        }

        SGF.emitExprInto(field->getParentExecutableInitializer(), init.get());
      }
      if (SGF.getOptions().EnableImportPtrauthFieldFunctionPointers &&
          field->getPointerAuthQualifier().isPresent()) {
        SGF.B.createEndAccess(Loc, slot, /* aborted */ false);
      }
    }

    // Load as "take" from our stack allocation and return.
    if (!selfTy.isAddress() && hasInitAccessors) {
      auto resultValue = SGF.B.emitLoadValueOperation(
          Loc, resultSlot, LoadOwnershipQualifier::Take);

      SGF.B.createReturn(ImplicitReturnLocation(Loc), resultValue,
                         std::move(functionLevelScope));
      return;
    }

    SGF.B.createReturn(ImplicitReturnLocation(Loc),
                       SGF.emitEmptyTuple(Loc), std::move(functionLevelScope));
    return;
  }

  // Otherwise, build a struct value directly from the elements.
  SmallVector<SILValue, 4> eltValues;

  auto elti = elements.begin(), eltEnd = elements.end();
  for (VarDecl *field : decl->getStoredProperties()) {
    auto fieldTy =
        selfTy.getFieldType(field, SGF.SGM.M, SGF.getTypeExpansionContext());
    RValue value;

    FullExpr scope(SGF.Cleanups, field->getParentPatternBinding());

    // If it's memberwise initialized, do so now.
    if (field->isMemberwiseInitialized(initKind, /*preferDeclared=*/false)) {
      assert(elti != eltEnd && "number of args does not match number of fields");
      (void)eltEnd;
      value = std::move(*elti);
      value = convertArgumentForField(field, fieldTy, std::move(value));
      ++elti;
    } else {
      // Otherwise, use its initializer.
      // TODO: This doesn't correctly take into account destructuring
      // pattern bindings on `let`s, for example `let (a, b) = foo()`. In
      // cases like that, we ought to evaluate the initializer expression once
      // and then do a pattern assignment to the variables in the pattern.
      // That case is currently forbidden with an "unsupported" error message
      // in Sema.

      assert(field->isParentExecutabledInitialized());
      Expr *init = field->getParentExecutableInitializer();

      // If this is a property wrapper backing storage var that isn't
      // memberwise initialized, use the original wrapped value if it exists.
      if (auto *wrappedVar = field->getOriginalWrappedProperty()) {
        auto initInfo = wrappedVar->getPropertyWrapperInitializerInfo();
        auto *placeholder = initInfo.getWrappedValuePlaceholder();
        if (placeholder && placeholder->getOriginalWrappedValue()) {
          init = placeholder->getOriginalWrappedValue();
        }
      }

      value = SGF.emitRValue(init);
    }

    // Cleanup after this initialization.
    RValue fieldRValue = maybeEmitPropertyWrapperInitFromValue(
        SGF, Loc, field, subs, std::move(value));

    // Conversions must always be done at +1.
    ManagedValue mv = std::move(fieldRValue).ensurePlusOne(SGF, Loc)
                          .getAsSingleValue(SGF, Loc);

    // If the lowered types differ due to reabstraction (e.g., a C function
    // pointer field whose return type bridges differently), convert using
    // emitSubstToOrigValue before handling any ReferenceStorageType
    // conversion.
    // Skip this when the mismatch is solely due to reference storage type
    // wrapping (weak/unowned/unmanaged) — emitConversionFromSemanticValue
    // handles that case.
    if (mv.getType() != fieldTy &&
        !fieldTy.getASTType()->is<ReferenceStorageType>()) {
      AbstractionPattern origFieldTy =
          SGF.SGM.Types.getAbstractionPattern(field);
      CanType substFieldTy;
      if (field->hasClangNode()) {
        substFieldTy = origFieldTy.getType();
      } else {
        substFieldTy = selfTy.getASTType()
                           ->getTypeOfMember(field)
                           ->getCanonicalType();
      }
      mv = SGF.emitSubstToOrigValue(Loc, mv, origFieldTy, substFieldTy,
                                    fieldTy);
    }

    SILValue v = SGF.emitConversionFromSemanticValue(Loc, mv.forward(SGF),
                                                     fieldTy);

    eltValues.push_back(v);
  }

  SILValue selfValue = SGF.B.createStruct(Loc, selfTy, eltValues);
  SGF.B.createReturn(ImplicitReturnLocation(Loc),
                     selfValue, std::move(functionLevelScope));
  return;
}

/// Returns true if the given async constructor will have its
/// required actor hops injected later by definite initialization.
static bool ctorHopsInjectedByDefiniteInit(ConstructorDecl *ctor,
                                           ActorIsolation isolation) {
  // must be async, but we can assume that.
  assert(ctor->hasAsync());

  auto *dc = ctor->getDeclContext();
  auto selfClassDecl = dc->getSelfClassDecl();

  // must be an actor
  if (!selfClassDecl || !selfClassDecl->isAnyActor())
    return false;

  // must be self-isolated
  switch (isolation) {
  case ActorIsolation::ActorInstance:
    return isolation.isActorInstanceForSelfParameter();

  case ActorIsolation::Erased:
    llvm_unreachable("constructor cannot have erased isolation");

  case ActorIsolation::Unspecified:
  case ActorIsolation::Nonisolated:
  case ActorIsolation::NonisolatedConcurrent:
  case ActorIsolation::NonisolatedUnsafe:
  case ActorIsolation::GlobalActor:
  case ActorIsolation::NonisolatedNonsending:
    return false;
  }
  llvm_unreachable("covered switch");
}

bool SILGenFunction::isCtorWithHopsInjectedByDefiniteInit() {
  auto declRef = F.getDeclRef();
  if (!declRef || !declRef.isConstructor())
    return false;

  auto ctor = dyn_cast_or_null<ConstructorDecl>(declRef.getDecl());
  if (!ctor)
    return false;

  auto isolation = getActorIsolation(ctor);
  return ctorHopsInjectedByDefiniteInit(ctor, isolation);
}

void SILGenFunction::emitValueConstructor(ConstructorDecl *ctor) {
  MagicFunctionName = SILGenModule::getMagicFunctionName(ctor);

  if (auto initKind = ctor->isMemberwiseInitializer())
    return emitImplicitValueConstructor(*this, ctor, *initKind);

  // True if this constructor delegates to a peer constructor with self.init().
  bool isDelegating = ctor->getDelegatingOrChainedInitKind().initKind ==
      BodyInitKind::Delegating;

  if (ctor->requiresUnavailableDeclABICompatibilityStubs())
    emitApplyOfUnavailableCodeReached();

  // Get the 'self' decl and type.
  VarDecl *selfDecl = ctor->getImplicitSelfDecl();
  auto &lowering = getTypeLowering(selfDecl->getTypeInContext());

  // Decide if we need to do extra work to warn on unsafe behavior in pre-Swift-5
  // modes.
  MarkUninitializedInst::Kind MUIKind;
  if (isDelegating) {
    MUIKind = MarkUninitializedInst::DelegatingSelf;
  } else if (getASTContext().isLanguageModeAtLeast(LanguageMode::v5)) {
    MUIKind = MarkUninitializedInst::RootSelf;
  } else {
    auto *dc = ctor->getParent();
    if (isa<ExtensionDecl>(dc) &&
        dc->getSelfStructDecl()->getParentModule() != dc->getParentModule()) {
      MUIKind = MarkUninitializedInst::CrossModuleRootSelf;
    } else {
      MUIKind = MarkUninitializedInst::RootSelf;
    }
  }

  // Allocate the local variable for 'self'.
  emitLocalVariableWithCleanup(selfDecl, MUIKind)->finishInitialization(*this);

  ManagedValue selfLV =
      maybeEmitValueOfLocalVarDecl(selfDecl, AccessKind::ReadWrite);
  assert(selfLV);

  // Emit the prolog.
  emitBasicProlog(ctor,
                  ctor->getParameters(),
                  /*selfParam=*/nullptr,
                  ctor->getResultInterfaceType(),
                  ctor->getEffectiveThrownErrorType(),
                  ctor->getThrowsLoc(),
                  /*ignored parameters*/ 1);
  AllocatorMetatype = emitConstructorMetatypeArg(*this, ctor);

  // Make sure we've hopped to the right global actor, if any.
  emitConstructorExpectedExecutorProlog();

  // Create a basic block to jump to for the implicit 'self' return.
  // We won't emit this until after we've emitted the body.
  // The epilog takes a void return because the return of 'self' is implicit.
  prepareEpilog(ctor, std::nullopt, ctor->getEffectiveThrownErrorType(),
                CleanupLocation(ctor));

  // If the constructor can fail, set up an alternative epilog for constructor
  // failure.
  SILBasicBlock *failureExitBB = nullptr;
  SILArgument *failureExitArg = nullptr;
  auto resultType = ctor->mapTypeIntoEnvironment(ctor->getResultInterfaceType());
  auto &resultLowering = getTypeLowering(resultType);

  if (ctor->isFailable()) {
    SILBasicBlock *failureBB = createBasicBlock(FunctionSection::Postmatter);

    // On failure, we'll clean up everything (except self, which should have
    // been cleaned up before jumping here) and return nil instead.
    SILGenSavedInsertionPoint savedIP(*this, failureBB,
                                      FunctionSection::Postmatter);
    failureExitBB = createBasicBlock();
    Cleanups.emitCleanupsForReturn(ctor, IsForUnwind);
    // Return nil.
    if (F.getConventions().hasIndirectSILResults()) {
      // Inject 'nil' into the indirect return.
      assert(F.getIndirectResults().size() == 1);
      B.createInjectEnumAddr(ctor, F.getIndirectResults()[0],
                             getASTContext().getOptionalNoneDecl());
      B.createBranch(ctor, failureExitBB);

      B.setInsertionPoint(failureExitBB);
      B.createReturn(ctor, emitEmptyTuple(ctor));
    } else {
      // Pass 'nil' as the return value to the exit BB.
      failureExitArg = failureExitBB->createPhiArgument(
          resultLowering.getLoweredType(), OwnershipKind::Owned);
      SILValue nilResult =
          B.createEnum(ctor, SILValue(), getASTContext().getOptionalNoneDecl(),
                       resultLowering.getLoweredType());
      B.createBranch(ctor, failureExitBB, nilResult);

      B.setInsertionPoint(failureExitBB);
      B.createReturn(ctor, failureExitArg);
    }

    FailDest = JumpDest(failureBB, Cleanups.getCleanupsDepth(), ctor);
  }

  // If this is not a delegating constructor, emit member initializers.
  if (!isDelegating) {
    auto *typeDC = ctor->getDeclContext();
    auto *nominal = typeDC->getSelfNominalTypeDecl();

    // If we have an empty move only struct, then we will not initialize it with
    // any member initializers, breaking SIL. So in that case, just construct a
    // SIL struct value and initialize the memory with that.
    //
    // DISCUSSION: This only happens with noncopyable types since the memory
    // lifetime checker doesn't seem to process trivial locations. But empty
    // move only structs are non-trivial, so we need to handle this here.
    if (nominal->getAttrs().hasAttribute<RawLayoutAttr>()) {
      // Raw memory is not directly decomposable, but we still want to mark
      // it as initialized.
      auto prepInit = getBuiltinValueDecl(getASTContext(),
                getASTContext().getIdentifier("prepareInitialization"));
      B.createBuiltin(ctor, prepInit->getBaseIdentifier(),
                           SILType::getEmptyTupleType(getASTContext()),
                           SubstitutionMap(),
                           selfLV.getLValueAddress());
    } else if (isa<StructDecl>(nominal)
               && lowering.getLoweredType().isMoveOnly()
               && nominal->getStoredProperties().empty()) {
      auto *si = B.createStruct(ctor, lowering.getLoweredType(), {});
      B.emitStoreValueOperation(ctor, si, selfLV.getLValueAddress(),
                                StoreOwnershipQualifier::Init);
    } else {
      emitMemberInitializers(ctor, selfDecl, nominal);
    }
  }

  emitProfilerIncrement(ctor->getTypecheckedBody());
  // Emit the constructor body.
  emitStmt(ctor->getTypecheckedBody());

  // Build a custom epilog block, since the AST representation of the
  // constructor decl (which has no self in the return type) doesn't match the
  // SIL representation.
  SILValue selfValue;
  {
    SILGenSavedInsertionPoint savedIP(*this, ReturnDest.getBlock());
    assert(B.getInsertionBB()->empty() && "Epilog already set up?");
    
    auto cleanupLoc = CleanupLocation(ctor);

    if (selfLV.getType().isMoveOnly()) {
      selfLV = B.createMarkUnresolvedNonCopyableValueInst(
        cleanupLoc, selfLV,
        MarkUnresolvedNonCopyableValueInst::CheckKind::
        AssignableButNotConsumable);
    }
    if (!F.getConventions().hasIndirectSILResults()) {
      // Otherwise, load and return the final 'self' value.
      selfValue = lowering.emitLoad(B, cleanupLoc, selfLV.getValue(),
                                    LoadOwnershipQualifier::Copy);

      // Inject the self value into an optional if the constructor is failable.
      if (ctor->isFailable()) {
        selfValue = B.createEnum(cleanupLoc, selfValue,
                                 getASTContext().getOptionalSomeDecl(),
                                 getLoweredLoadableType(resultType));
      }
    } else {
      // If 'self' is address-only, copy 'self' into the indirect return slot.
      assert(F.getConventions().getNumIndirectSILResults() == 1
             && "no indirect return for address-only ctor?!");

      // Get the address to which to store the result.
      SILValue completeReturnAddress = F.getIndirectResults()[0];
      SILValue returnAddress;
      if  (!ctor->isFailable()) {
        // For non-failable initializers, store to the return address directly.
        returnAddress = completeReturnAddress;
      } else {
        // If this is a failable initializer, project out the payload.
        returnAddress = B.createInitEnumDataAddr(
            cleanupLoc, completeReturnAddress,
            getASTContext().getOptionalSomeDecl(), selfLV.getType());
      }
      
      // We have to do a non-take copy because someone else may be using the
      // box (e.g. someone could have closed over it).
      B.createCopyAddr(cleanupLoc, selfLV.getLValueAddress(), returnAddress,
                       IsNotTake, IsInitialization);

      // Inject the enum tag if the result is optional because of failability.
      if (ctor->isFailable()) {
        // Inject the 'Some' tag.
        B.createInjectEnumAddr(cleanupLoc, completeReturnAddress,
                               getASTContext().getOptionalSomeDecl());
      }
    }
  }
  
  // Finally, emit the epilog and post-matter.
  auto returnLoc = emitEpilog(ctor, /*UsesCustomEpilog*/true);

  // Finish off the epilog by returning.  If this is a failable ctor, then we
  // actually jump to the failure epilog to keep the invariant that there is
  // only one SIL return instruction per SIL function.
  if (B.hasValidInsertionPoint()) {
    if (!failureExitBB) {
      // If we're not returning self, then return () since we're returning Void.
      if (!selfValue) {
        CleanupLocation loc(ctor);
        loc.markAutoGenerated();
        selfValue = emitEmptyTuple(loc);
      }
      
      B.createReturn(returnLoc, selfValue);
    } else {
      if (selfValue)
        B.createBranch(returnLoc, failureExitBB, selfValue);
      else
        B.createBranch(returnLoc, failureExitBB);
    }
  }
}

void SILGenFunction::emitEnumConstructor(EnumElementDecl *element) {
  Type enumIfaceTy = element->getParentEnum()->getDeclaredInterfaceType();
  Type enumTy = F.mapTypeIntoEnvironment(enumIfaceTy);
  auto &enumTI =
      SGM.Types.getTypeLowering(enumTy, TypeExpansionContext::minimal());

  if (element->requiresUnavailableDeclABICompatibilityStubs())
    emitApplyOfUnavailableCodeReached();

  RegularLocation Loc(element);
  CleanupLocation CleanupLoc(element);
  Loc.markAutoGenerated();

  // Emit the indirect return slot.
  InitializationPtr dest;
  if (!enumTI.isLoadableOrOpaque(F)) {
    auto &AC = getASTContext();
    auto VD = new (AC) ParamDecl(SourceLoc(), SourceLoc(),
                                 AC.getIdentifier("$return_value"),
                                 SourceLoc(),
                                 AC.getIdentifier("$return_value"),
                                 element->getDeclContext());  
    VD->setSpecifier(ParamSpecifier::InOut);
    VD->setInterfaceType(enumIfaceTy);
    auto resultSlot =
        F.begin()->createFunctionArgument(enumTI.getLoweredType(), VD);
    dest.reset(new KnownAddressInitialization(resultSlot));
  }

  Scope scope(Cleanups, CleanupLoc);

  LoweredParamsInContextGenerator loweredParams(*this);

  // Emit the exploded constructor argument.
  SmallVector<ArgumentSource, 2> payloads;
  if (element->hasAssociatedValues()) {
    auto elementFnTy =
      cast<AnyFunctionType>(
        cast<AnyFunctionType>(element->getInterfaceType()->getCanonicalType())
          .getResult());
    auto elementParams = elementFnTy.getParams();
    payloads.reserve(elementParams.size());

    for (auto param: elementParams) {
      auto paramType = param.getParameterType();
      RValue arg = emitImplicitValueConstructorArg(*this, Loc, paramType,
                                                   element, loweredParams);
      payloads.emplace_back(Loc, std::move(arg));
    }
  }

  // Emit the metatype argument.
  AllocatorMetatype = emitConstructorMetatypeArg(*this, element);
  (void) loweredParams.claimNext();
  loweredParams.finish();

  // If possible, emit the enum directly into the indirect return.
  SGFContext C = (dest ? SGFContext(dest.get()) : SGFContext());
  ManagedValue mv = emitInjectEnum(Loc, payloads,
                                   enumTI.getLoweredType(),
                                   element, C);

  // Return the enum.
  auto ReturnLoc = ImplicitReturnLocation(Loc);

  if (dest) {
    if (!mv.isInContext()) {
      dest->copyOrInitValueInto(*this, Loc, mv, /*isInit*/ true);
      dest->finishInitialization(*this);
    }
    scope.pop();
    B.createReturn(ReturnLoc, emitEmptyTuple(CleanupLocation(Loc)));
  } else {
    assert(enumTI.isLoadableOrOpaque(F));
    SILValue result = mv.ensurePlusOne(*this, ReturnLoc).forward(*this);
    scope.pop();
    B.createReturn(ReturnLoc, result);
  }
}

void SILGenFunction::emitClassConstructorAllocator(ConstructorDecl *ctor) {
  assert(!ctor->isFactoryInit() && "factories should not be emitted here");

  // Emit the prolog. Since we're just going to forward our args directly
  // to the initializer, don't allocate local variables for them.
  RegularLocation Loc(ctor);
  Loc.markAutoGenerated();

  // Forward the constructor arguments.
  // FIXME: Handle 'self' along with the other body patterns.
  SmallVector<SILValue, 8> args;

  // If the function we're calling has an indirect error result, create an
  // argument for it.
  if (F.getConventions().hasIndirectSILErrorResults()) {
    assert(F.getConventions().getNumIndirectSILErrorResults() == 1);
    auto paramTy = F.mapTypeIntoEnvironment(
                       F.getConventions().getSILErrorType(getTypeExpansionContext()));
    auto inContextParamTy = F.getLoweredType(paramTy.getASTType())
                                .getCategoryType(paramTy.getCategory());
    SILArgument *arg = F.begin()->createFunctionArgument(inContextParamTy);

    IndirectErrorResult = arg;

    args.push_back(arg);
  }

  if (F.isNonisolatedNonsending()) {
    auto paramTy = F.mapTypeIntoEnvironment(
        SILType::getBuiltinImplicitActorType(F.getASTContext()));
    auto inContextParamTy = F.getLoweredType(paramTy.getASTType())
                                .getCategoryType(paramTy.getCategory());
    SILArgument *arg = F.begin()->createFunctionArgument(inContextParamTy);
    args.push_back(arg);
  }

  bindParametersForForwarding(ctor->getParameters(), args);

  if (ctor->requiresUnavailableDeclABICompatibilityStubs())
    emitApplyOfUnavailableCodeReached();

  AllocatorMetatype = emitConstructorMetatypeArg(*this, ctor);
  SILValue selfMetaValue = AllocatorMetatype;

  // Allocate the "self" value.
  VarDecl *selfDecl = ctor->getImplicitSelfDecl();
  SILType selfTy = getLoweredType(selfDecl->getTypeInContext());
  assert(selfTy.hasReferenceSemantics() &&
         "can't emit a value type ctor here");

  // Use alloc_ref to allocate the object.
  // TODO: allow custom allocation?
  // FIXME: should have a cleanup in case of exception
  auto selfClassDecl = ctor->getDeclContext()->getSelfClassDecl();

  SILValue selfValue;

  // Allocate the 'self' value.
  bool useObjCAllocation = usesObjCAllocator(selfClassDecl);

  if (ctor->hasClangNode() ||
      ctor->shouldUseObjCDispatch() ||
      ctor->isConvenienceInit()) {
    assert(ctor->hasClangNode() || ctor->isObjC());
    // For an allocator thunk synthesized for an @objc convenience initializer
    // or imported Objective-C init method, allocate using the metatype.
    SILValue allocArg = selfMetaValue;

    // When using Objective-C allocation, convert the metatype
    // argument to an Objective-C metatype.
    if (useObjCAllocation) {
      auto metaTy = allocArg->getType().castTo<MetatypeType>();
      metaTy = CanMetatypeType::get(metaTy.getInstanceType(),
                                    MetatypeRepresentation::ObjC);
      allocArg = B.createThickToObjCMetatype(Loc, allocArg,
                                             getLoweredType(metaTy));
    }

    selfValue = B.createAllocRefDynamic(Loc, allocArg, selfTy,
                                        useObjCAllocation, false,
                                        StackAllocationIsNested, {}, {});
  } else {
    assert(ctor->isDesignatedInit());
    // For a designated initializer, we know that the static type being
    // allocated is the type of the class that defines the designated
    // initializer.
    F.setIsExactSelfClass(IsExactSelfClass);
    selfValue = B.createAllocRef(Loc, selfTy, useObjCAllocation, false, false,
                                 StackAllocationIsNested,
                                 ArrayRef<SILType>(), ArrayRef<SILValue>());
  }
  args.push_back(selfValue);

  // For now, just do this if we have a nonisolated(nonsending) function so we
  // do not change the semantics of non-nonisolated(nonsending) functions.
  if (F.isNonisolatedNonsending()) {
    emitExpectedExecutorProlog();
  }

  // Call the initializer. Always use the Swift entry point, which will be a
  // bridging thunk if we're calling ObjC.
  auto initConstant = SILDeclRef(ctor, SILDeclRef::Kind::Initializer);

  ManagedValue initVal;
  SILType initTy;

  // Call the initializer.
  auto subMap = F.getForwardingSubstitutionMap();

  std::tie(initVal, initTy)
    = emitSiblingMethodRef(Loc, selfValue, initConstant, subMap);

  SILValue initedSelfValue = emitApplyWithRethrow(
      CleanupLocation(Loc), initVal.forward(*this), initTy, subMap, args);

  // Return the initialized 'self'.
  B.createReturn(ImplicitReturnLocation(Loc), initedSelfValue);
}

static void emitDefaultActorInitialization(
    SILGenFunction &SGF, SILLocation loc, ManagedValue self) {
  auto &ctx = SGF.getASTContext();
  auto builtinName = ctx.getIdentifier(
    getBuiltinName(BuiltinValueKind::InitializeDefaultActor));
  auto resultTy = SGF.SGM.Types.getEmptyTupleType();

  FullExpr scope(SGF.Cleanups, CleanupLocation(loc));
  SGF.B.createBuiltin(loc, builtinName, resultTy, /*subs*/{},
                      { self.borrow(SGF, loc).getValue() });
}

static void emitNonDefaultDistributedActorInitialization(
    SILGenFunction &SGF, SILLocation loc, ManagedValue self) {
  auto &ctx = SGF.getASTContext();
  auto builtinName = ctx.getIdentifier(
    getBuiltinName(BuiltinValueKind::InitializeNonDefaultDistributedActor));
  auto resultTy = SGF.SGM.Types.getEmptyTupleType();

  FullExpr scope(SGF.Cleanups, CleanupLocation(loc));
  SGF.B.createBuiltin(loc, builtinName, resultTy, /*subs*/{},
                      { self.borrow(SGF, loc).getValue() });
}

// MARK: class constructor

void SILGenFunction::emitClassConstructorInitializer(ConstructorDecl *ctor) {
  MagicFunctionName = SILGenModule::getMagicFunctionName(ctor);

  assert(ctor->getTypecheckedBody() && "Class constructor without a body?");

  if (ctor->requiresUnavailableDeclABICompatibilityStubs())
    emitApplyOfUnavailableCodeReached();

  // True if this constructor delegates to a peer constructor with self.init().
  bool isDelegating = false;
  if (!ctor->hasStubImplementation()) {
    isDelegating = ctor->getDelegatingOrChainedInitKind().initKind ==
        BodyInitKind::Delegating;
  }

  // Set up the 'self' argument.  If this class has a superclass, we set up
  // self as a box.  This allows "self reassignment" to happen in super init
  // method chains, which is important for interoperating with Objective-C
  // classes.  We also use a box for delegating constructors, since the
  // delegated-to initializer may also replace self.
  //
  // TODO: If we could require Objective-C classes to have an attribute to get
  // this behavior, we could avoid runtime overhead here.
  VarDecl *selfDecl = ctor->getImplicitSelfDecl();
  auto *dc = ctor->getDeclContext();
  auto selfClassDecl = dc->getSelfClassDecl();
  bool NeedsBoxForSelf = isDelegating ||
    (selfClassDecl->hasSuperclass() && !ctor->hasStubImplementation());
  bool usesObjCAllocator = Lowering::usesObjCAllocator(selfClassDecl);

  // If needed, mark 'self' as uninitialized so that DI knows to
  // enforce its DI properties on stored properties.
  MarkUninitializedInst::Kind MUKind;

  if (isDelegating) {
    if (ctor->isObjC())
      MUKind = MarkUninitializedInst::DelegatingSelfAllocated;
    else
      MUKind = MarkUninitializedInst::DelegatingSelf;
  } else if (selfClassDecl->requiresStoredPropertyInits() &&
             usesObjCAllocator) {
    // Stored properties will be initialized in a separate
    // .cxx_construct method called by the Objective-C runtime.
    assert(selfClassDecl->hasSuperclass() &&
           "Cannot use ObjC allocation without a superclass");
    MUKind = MarkUninitializedInst::DerivedSelfOnly;
  } else if (selfClassDecl->hasSuperclass())
    MUKind = MarkUninitializedInst::DerivedSelf;
  else
    MUKind = MarkUninitializedInst::RootSelf;

  if (NeedsBoxForSelf) {
    // Allocate the local variable for 'self'.
    emitLocalVariableWithCleanup(selfDecl, MUKind)->finishInitialization(*this);
  }

  // Emit the prolog for the non-self arguments.
  // FIXME: Handle self along with the other body patterns.
  uint16_t ArgNo = emitBasicProlog(ctor,
                                   ctor->getParameters(), /*selfParam=*/nullptr,
                                   TupleType::getEmpty(F.getASTContext()),
                                   ctor->getEffectiveThrownErrorType(),
                                   ctor->getThrowsLoc(),
                                   /*ignored parameters*/ 1);

  SILType selfTy = getLoweredLoadableType(selfDecl->getTypeInContext());
  // Force a lexical lifetime for the self argument of an eagerMove class' init
  // to ensure that the body of its deinit always runs after the body of that
  // init.
  LifetimeAnnotation annotation = selfTy.getLifetime(F).isEagerMove()
                                      ? LifetimeAnnotation::Lexical
                                      : LifetimeAnnotation::None;
  ManagedValue selfArg = B.createInputFunctionArgument(
      selfTy, selfDecl, /*isNoImplicitCopy=*/false, annotation);

  // is this a designated initializer for a distributed actor?
  const bool isDesignatedDistActorInit =
    selfClassDecl->isDistributedActor() && !isDelegating;

  // Make sure we've hopped to the right global actor, if any.
  emitConstructorExpectedExecutorProlog();

  if (!NeedsBoxForSelf) {
    SILLocation PrologueLoc(selfDecl);
    PrologueLoc.markAsPrologue();
    SILDebugVariable DbgVar(selfDecl->isLet(), ++ArgNo);
    B.emitDebugDescription(PrologueLoc, selfArg.getValue(), DbgVar);
    enterFormalScopeCleanup(selfDecl, selfArg.getValue());
  }

  if (selfClassDecl->isRootDefaultActor() && !isDelegating) {
    // Initialize the default-actor instance.
    SILLocation PrologueLoc(selfDecl);
    PrologueLoc.markAsPrologue();
    emitDefaultActorInitialization(*this, PrologueLoc, selfArg);
  } else if (selfClassDecl->isNonDefaultExplicitDistributedActor() && !isDelegating) {
    // Initialize the distributed local actor with custom executor,
    // with additional storage such that we can store the local/remote bit.
    //
    // We do this because normally non-default actors do not get any synthesized storage,
    // as their executor is provided via user implementation. However, a distributed actor
    // always needs additional storage for e.g. the isRemote/isLocal information.
    SILLocation PrologueLoc(selfDecl);
    PrologueLoc.markAsPrologue();
    emitNonDefaultDistributedActorInitialization(*this, PrologueLoc, selfArg);
  }

  if (!ctor->hasStubImplementation()) {
    assert(selfTy.hasReferenceSemantics() &&
           "can't emit a value type ctor here");
    if (NeedsBoxForSelf) {
      SILLocation prologueLoc = RegularLocation(ctor);
      prologueLoc.markAsPrologue();
      B.emitStoreValueOperation(prologueLoc, selfArg.forward(*this),
                                VarLocs[selfDecl].value,
                                StoreOwnershipQualifier::Init);
    } else {
      selfArg = B.createMarkUninitialized(selfDecl, selfArg, MUKind);
      if (selfArg.getType().isMoveOnly()) {
        assert(selfArg.getOwnershipKind() == OwnershipKind::Owned);
        selfArg = B.createMarkUnresolvedNonCopyableValueInst(
            selfDecl, selfArg,
            MarkUnresolvedNonCopyableValueInst::CheckKind::
                ConsumableAndAssignable);
      }
      VarLocs[selfDecl] = VarLoc(selfArg.getValue(),
                                 SILAccessEnforcement::Static);
    }
  }

  // Some distributed actor initializers need to init the actorSystem & id now
  if (isDesignatedDistActorInit) {
    emitDistributedActorImplicitPropertyInits(ctor, selfArg);
  }

  // Prepare the end of initializer location.
  SILLocation endOfInitLoc = RegularLocation(ctor);
  endOfInitLoc.pointToEnd();

  // Create a basic block to jump to for the implicit 'self' return.
  // We won't emit the block until after we've emitted the body.
  prepareEpilog(ctor, std::nullopt, ctor->getEffectiveThrownErrorType(),
                CleanupLocation(endOfInitLoc));

  auto resultType = ctor->mapTypeIntoEnvironment(ctor->getResultInterfaceType());

  // If the constructor can fail, set up an alternative epilog for constructor
  // failure.
  SILBasicBlock *failureExitBB = nullptr;
  SILArgument *failureExitArg = nullptr;
  auto &resultLowering = getTypeLowering(resultType);

  if (ctor->isFailable()) {
    SILBasicBlock *failureBB = createBasicBlock(FunctionSection::Postmatter);

    RegularLocation loc(ctor);
    loc.markAutoGenerated();

    // On failure, we'll clean up everything and return nil instead.
    SILGenSavedInsertionPoint savedIP(*this, failureBB,
                                      FunctionSection::Postmatter);

    failureExitBB = createBasicBlock();
    failureExitArg = failureExitBB->createPhiArgument(
        resultLowering.getLoweredType(), OwnershipKind::Owned);

    Cleanups.emitCleanupsForReturn(ctor, IsForUnwind);
    SILValue nilResult =
        B.createEnum(loc, SILValue(), getASTContext().getOptionalNoneDecl(),
                     resultLowering.getLoweredType());
    B.createBranch(loc, failureExitBB, nilResult);

    B.setInsertionPoint(failureExitBB);
    B.createReturn(loc, failureExitArg);

    FailDest = JumpDest(failureBB, Cleanups.getCleanupsDepth(), ctor);
  }

  // Handle member initializers.
  if (isDelegating) {
    // A delegating initializer does not initialize instance
    // variables.
  } else if (ctor->hasStubImplementation()) {
    // Nor does a stub implementation.
  } else if (selfClassDecl->requiresStoredPropertyInits() &&
             usesObjCAllocator) {
    // When the class requires all stored properties to have initial
    // values and we're using Objective-C's allocation, stored
    // properties are initialized via the .cxx_construct method, which
    // will be called by the runtime.

    // Note that 'self' has been fully initialized at this point.
  } else {
    // Emit the member initializers.
    emitMemberInitializers(ctor, selfDecl, selfClassDecl);
  }

  emitProfilerIncrement(ctor->getTypecheckedBody());
  // Emit the constructor body.
  emitStmt(ctor->getTypecheckedBody());

  // Emit the call to super.init() right before exiting from the initializer.
  if (NeedsBoxForSelf) {
    if (auto *SI = ctor->getSuperInitCall()) {
      B.setInsertionPoint(ReturnDest.getBlock());

      emitRValue(SI);

      B.emitBlock(B.splitBlockForFallthrough(), ctor);

      ReturnDest = JumpDest(B.getInsertionBB(),
                            ReturnDest.getDepth(),
                            ReturnDest.getCleanupLocation());
      B.clearInsertionPoint();
    }
  }
  
  // For distributed actors, their synchronous initializers invoke "actor ready"
  // at the very end, just before returning on a successful initialization.
  if (isDesignatedDistActorInit && !ctor->hasAsync()) {
    RegularLocation loc(ctor);
    loc.markAutoGenerated();
    
    SILGenSavedInsertionPoint savedIP(*this, ReturnDest.getBlock());
    emitDistributedActorReady(loc, ctor, selfArg);
  }

  CleanupStateRestorationScope SelfCleanupSave(Cleanups);

  // Build a custom epilog block, since the AST representation of the
  // constructor decl (which has no self in the return type) doesn't match the
  // SIL representation.
  {
    // Ensure that before we add additional cleanups, that we have emitted all
    // cleanups at this point.
    assert(!Cleanups.hasAnyActiveCleanups(getCleanupsDepth(),
                                          ReturnDest.getDepth()) &&
           "emitting epilog in wrong scope");

    SILGenSavedInsertionPoint savedIP(*this, ReturnDest.getBlock());
    auto cleanupLoc = CleanupLocation(ctor);

    // If we're using a box for self, reload the value at the end of the init
    // method.
    if (NeedsBoxForSelf) {
      ManagedValue storedSelf =
          ManagedValue::forBorrowedAddressRValue(VarLocs[selfDecl].value);
      selfArg = B.createLoadCopy(cleanupLoc, storedSelf);
    } else {
      // We have to do a retain because we are returning the pointer +1.
      //
      // SEMANTIC ARC TODO: When the verifier is complete, we will need to
      // change this to selfArg = B.emitCopyValueOperation(...). Currently due
      // to the way that SILGen performs folding of copy_value, destroy_value,
      // the returned selfArg may be deleted causing us to have a
      // dead-pointer. Instead just use the old self value since we have a
      // class.
      selfArg = B.createCopyValue(cleanupLoc, selfArg);
    }

    // Inject the self value into an optional if the constructor is failable.
    if (ctor->isFailable())
      selfArg = B.createEnum(cleanupLoc, selfArg,
                             getASTContext().getOptionalSomeDecl(),
                             getLoweredLoadableType(resultType));

    // Save our cleanup state. We want all other potential cleanups to fire, but
    // not this one.
    if (selfArg.hasCleanup())
      SelfCleanupSave.pushCleanupState(selfArg.getCleanup(),
                                       CleanupState::Dormant);

    // Translate our cleanup to the new top cleanup.
    //
    // This is needed to preserve the invariant in getEpilogBB that when
    // cleanups are emitted, everything above ReturnDest.getDepth() has been
    // emitted. This is not true if we use ManagedValue and friends in the
    // epilogBB, thus the translation. We perform the same check above that
    // getEpilogBB performs to ensure that we still do not have the same
    // problem.
    ReturnDest = std::move(ReturnDest).translate(getTopCleanup());
  }

  // Emit the epilog and post-matter.
  auto returnLoc = emitEpilog(ctor, /*UsesCustomEpilog*/true);

  // Unpop our selfArg cleanup, so we can forward.
  std::move(SelfCleanupSave).pop();

  // Finish off the epilog by returning.  If this is a failable ctor, then we
  // actually jump to the failure epilog to keep the invariant that there is
  // only one SIL return instruction per SIL function.
  if (B.hasValidInsertionPoint()) {
    if (failureExitBB)
      B.createBranch(returnLoc, failureExitBB, selfArg.forward(*this));
    else
      B.createReturn(returnLoc, selfArg.forward(*this));
  }
}

static ManagedValue emitSelfForMemberInit(SILGenFunction &SGF, SILLocation loc,
                                          VarDecl *selfDecl) {
  CanType selfFormalType = selfDecl->getTypeInContext()->getCanonicalType();
  if (selfFormalType->hasReferenceSemantics()) {
    return SGF.emitRValueForDecl(loc, selfDecl, selfFormalType,
                                 AccessSemantics::DirectToStorage,
                                 SGFContext::AllowImmediatePlusZero)
      .getAsSingleValue(SGF, loc);
  } else {
    return SGF.emitAddressOfLocalVarDecl(loc, selfDecl, selfFormalType,
                                         SGFAccessKind::Write);
  }
}

// FIXME: Can emitMemberInit() share code with InitializationForPattern in
// SILGenDecl.cpp? Note that this version operates on stored properties of
// types, whereas the former only knows how to handle local bindings, but
// we could generalize it.
static InitializationPtr
emitMemberInit(SILGenFunction &SGF, VarDecl *selfDecl, Pattern *pattern) {
  switch (pattern->getKind()) {
  case PatternKind::Paren:
    return emitMemberInit(SGF, selfDecl,
                          cast<ParenPattern>(pattern)->getSubPattern());

  case PatternKind::Tuple: {
    TupleInitialization *init = new TupleInitialization(
        cast<TupleType>(pattern->getType()->getCanonicalType()));
    auto tuple = cast<TuplePattern>(pattern);
    for (auto &elt : tuple->getElements()) {
      init->SubInitializations.push_back(
        emitMemberInit(SGF, selfDecl, elt.getPattern()));
    }
    return InitializationPtr(init);
  }

  case PatternKind::Named: {
    auto named = cast<NamedPattern>(pattern);

    auto self = emitSelfForMemberInit(SGF, pattern, selfDecl);

    auto *field = named->getDecl();

    auto selfTy = self.getType();
    auto fieldTy =
      selfTy.getFieldType(field, SGF.SGM.M, SGF.getTypeExpansionContext());
    SILValue slot;

    if (isa<StructDecl>(field->getDeclContext())) {
      slot = SGF.B.createStructElementAddr(pattern, self.forward(SGF), field,
                                           fieldTy.getAddressType());
    } else {
      assert(isa<ClassDecl>(field->getDeclContext()->
                                getImplementedObjCContext()));
      slot = SGF.B.createRefElementAddr(pattern, self.forward(SGF), field,
                                        fieldTy.getAddressType());
    }

    return InitializationPtr(new KnownAddressInitialization(slot));
  }

  case PatternKind::Any:
    return InitializationPtr(new BlackHoleInitialization());;

  case PatternKind::Typed:
    return emitMemberInit(SGF, selfDecl,
                          cast<TypedPattern>(pattern)->getSubPattern());

  case PatternKind::Binding:
    return emitMemberInit(SGF, selfDecl,
                          cast<BindingPattern>(pattern)->getSubPattern());

  case PatternKind::Opaque:
    return emitMemberInit(SGF, selfDecl,
                          cast<OpaquePattern>(pattern)->getSubPattern());
#define PATTERN(Name, Parent)
#define REFUTABLE_PATTERN(Name, Parent) case PatternKind::Name:
#include "swift/AST/PatternNodes.def"
    llvm_unreachable("Refutable pattern in stored property pattern binding");
  }
  llvm_unreachable("covered switch");
}

static std::pair<AbstractionPattern, CanType>
getInitializationTypeInContext(
    DeclContext *fromDC, DeclContext *toDC,
    Pattern *pattern) {
  auto interfaceType = pattern->getType()->mapTypeOutOfEnvironment();

  // If this pattern is initializing the backing storage for a property
  // with an attached wrapper that is initialized with `=`, the
  // initialization type is the original property type.
  if (auto singleVar = pattern->getSingleVar()) {
    if (auto originalProperty = singleVar->getOriginalWrappedProperty()) {
      if (originalProperty->isPropertyMemberwiseInitializedWithWrappedType())
        interfaceType = originalProperty->getPropertyWrapperInitValueInterfaceType();
    }
  }

  AbstractionPattern origType(
    fromDC->getGenericSignatureOfContext().getCanonicalSignature(),
    interfaceType->getCanonicalType());

  auto substType = toDC->mapTypeIntoEnvironment(interfaceType)->getCanonicalType();

  return std::make_pair(origType, substType);
}

static void
emitAndStoreInitialValueInto(SILGenFunction &SGF,
                             SILLocation loc,
                             PatternBindingDecl *pbd, unsigned i,
                             SubstitutionMap subs,
                             AbstractionPattern origType,
                             CanType substType,
                             Initialization *init) {
  bool injectIntoWrapper = false;
  if (auto singleVar = pbd->getSingleVar()) {
    auto originalVar = singleVar->getOriginalWrappedProperty();
    if (originalVar &&
        originalVar->isPropertyMemberwiseInitializedWithWrappedType()) {
      injectIntoWrapper = true;
    }
  }

  SGFContext C = (injectIntoWrapper ? SGFContext() : SGFContext(init));

  RValue result = SGF.emitApplyOfStoredPropertyInitializer(
                            pbd->getExecutableInit(i),
                            pbd->getAnchoringVarDecl(i),
                            subs, substType, origType, C);

  // need to store result into the init if its in context

  // If we have the backing storage for a property with an attached
  // property wrapper initialized with `=`, inject the value into an
  // instance of the wrapper.
  if (injectIntoWrapper) {
    auto *singleVar = pbd->getSingleVar();
    result = maybeEmitPropertyWrapperInitFromValue(
        SGF, pbd->getExecutableInit(i),
        singleVar, subs, std::move(result));
  }

  if (!result.isInContext())
    std::move(result).forwardInto(SGF, loc, init);
}

void SILGenFunction::emitMemberInitializationViaInitAccessor(
    DeclContext *dc, VarDecl *selfDecl, PatternBindingDecl *member,
    SubstitutionMap subs) {
  auto *var = member->getSingleVar();
  assert(var->hasInitAccessor());

  auto init = member->getExecutableInit(0);
  if (!init)
    return;

  auto *varPattern = member->getCheckedPattern(0);

  // Cleanup after this initialization.
  FullExpr scope(Cleanups, varPattern);

  auto resultType =
      getInitializationTypeInContext(member->getDeclContext(), dc, varPattern);

  RValue initResult = emitApplyOfStoredPropertyInitializer(
    init, var, subs, resultType.second, resultType.first, SGFContext());

  SILLocation loc(init);
  loc.markAutoGenerated();

  auto selfValue = emitSelfForMemberInit(*this, varPattern, selfDecl);

  ManagedValue selfRef = selfValue;
  if (selfValue.isLValue()) {
    auto accessToSelf =
      B.createBeginAccess(loc, selfValue.getValue(), SILAccessKind::Modify,
                          SILAccessEnforcement::Unknown,
                          /*noNestedConflict=*/false,
                          /*fromBuiltin=*/false);
    selfRef = ManagedValue::forBorrowedAddressRValue(accessToSelf);
  }

  emitAssignOrInit(loc, selfRef, var,
                   std::move(initResult).getAsSingleValue(*this, loc), subs);

  if (selfValue.isLValue())
    B.createEndAccess(loc, selfRef.getValue(), /*aborted=*/false);
}

void SILGenFunction::emitMemberInitializer(
    DeclContext *dc, VarDecl *selfDecl, PatternBindingDecl *field,
    SubstitutionMap substitutions,
    const llvm::SmallPtrSetImpl<VarDecl *> &initAccessorSubsumedStorage) {
  assert(!field->isStatic());

  for (auto i : range(field->getNumPatternEntries())) {
    auto *var = field->getAnchoringVarDecl(i);
    if (var)
      (void)var->getImplInfo(); // trigger expansion of attached accessor macros

    auto init = field->getExecutableInit(i);
    if (!init || (var && initAccessorSubsumedStorage.count(var)))
      continue;

    // Member initializer expressions are only used in a constructor with
    // matching actor isolation. If the isolation prohibits the member
    // initializer from being evaluated synchronously (or propagating required
    // isolation through closure bodies), then the default value cannot be used
    // and the member must be explicitly initialized in the constructor.
    auto requiredIsolation = var->getInitializerIsolation();
    auto contextIsolation = getActorIsolationOfContext(dc);
    switch (requiredIsolation) {
    // 'nonisolated' expressions can be evaluated from anywhere
    case ActorIsolation::Unspecified:
    case ActorIsolation::Nonisolated:
    case ActorIsolation::NonisolatedConcurrent:
    case ActorIsolation::NonisolatedUnsafe:
    case ActorIsolation::NonisolatedNonsending:
      break;

    case ActorIsolation::Erased:
      llvm_unreachable("context cannot have erased isolation");

    case ActorIsolation::GlobalActor:
    case ActorIsolation::ActorInstance: {
      if (requiredIsolation != contextIsolation) {
        // Implicit initializers diagnose actor isolation violations
        // for property initializers in Sema. Still emit the invalid
        // member initializer here to avoid duplicate diagnostics and
        // to preserve warn-until-Swift-6 behavior.
        auto *init =
            dyn_cast_or_null<ConstructorDecl>(dc->getAsDecl());
        if (init && init->isImplicit())
          break;

        continue;
      }
    }
    }

    auto *varPattern = field->getCheckedPattern(i);

    // Cleanup after this initialization.
    FullExpr scope(Cleanups, varPattern);

    // Get the type of the initialization result, in terms
    // of the constructor context's archetypes.
    auto resultType =
        getInitializationTypeInContext(field->getDeclContext(), dc, varPattern);
    AbstractionPattern origType = resultType.first;
    CanType substType = resultType.second;

    // Figure out what we're initializing.
    auto memberInit = emitMemberInit(*this, selfDecl, varPattern);

    // This whole conversion thing is about eliminating the
    // paired orig-to-subst subst-to-orig conversions that
    // will happen if the storage is at a different abstraction
    // level than the constructor. When emitApply() is used
    // to call the stored property initializer, it naturally
    // wants to convert the result back to the most substituted
    // abstraction level. To undo this, we use a converting
    // initialization and rely on the peephole that optimizes
    // out the redundant conversion.
    SILType loweredResultTy;
    SILType loweredSubstTy;

    // A converting initialization isn't necessary if the member is
    // a property wrapper. Though the initial value can have a
    // reabstractable type, the result of the initialization is
    // always the property wrapper type, which is never reabstractable.
    bool needsConvertingInit = false;
    auto *singleVar = varPattern->getSingleVar();
    if (!(singleVar && singleVar->getOriginalWrappedProperty())) {
      loweredResultTy = getLoweredType(origType, substType);
      loweredSubstTy = getLoweredType(substType);
      needsConvertingInit = loweredResultTy != loweredSubstTy;
    }

    if (needsConvertingInit) {
      Conversion conversion =
          Conversion::getSubstToOrig(origType, substType,
                                     loweredSubstTy, loweredResultTy);

      ConvertingInitialization convertingInit(conversion,
                                              SGFContext(memberInit.get()));

      emitAndStoreInitialValueInto(*this, varPattern, field, i, substitutions,
                                   origType, substType, &convertingInit);

      auto finalValue = convertingInit.finishEmission(
          *this, varPattern, ManagedValue::forInContext());
      if (!finalValue.isInContext())
        finalValue.forwardInto(*this, varPattern, memberInit.get());
    } else {
      emitAndStoreInitialValueInto(*this, varPattern, field, i, substitutions,
                                   origType, substType, memberInit.get());
    }
  }
}

/// The stored properties of \p nominal whose own initializer is subsumed by an
/// init accessor on another property. This is recomputing a fact that should
/// be answered via some requestified bit of code that determine whether to call
/// `setInitializerSubsumed`. That code in Sema is currently only run during
/// primary-file type checking.
static void collectInitAccessorSubsumedStorage(
    NominalTypeDecl *nominal, llvm::SmallPtrSetImpl<VarDecl *> &subsumed) {
  std::multimap<VarDecl *, VarDecl *> initializedViaAccessor;
  nominal->collectPropertiesInitializableByInitAccessors(initializedViaAccessor);

  for (auto &pair : initializedViaAccessor) {
    VarDecl *backing = pair.first;
    VarDecl *accessorProp = pair.second;
    auto *pbd = accessorProp->getParentPatternBinding();
    if (!pbd)
      continue;
    auto idx = pbd->getPatternEntryIndexForVarDecl(accessorProp);
    // Subsumed only if the accessor has an initializer of its own; force its
    // possibly synthesized default (e.g., an Optional's 'nil').
    (void)pbd->getCheckedPatternBindingEntry(idx);
    if (pbd->isInitialized(idx))
      subsumed.insert(backing);
  }
}

void SILGenFunction::emitMemberInitializers(DeclContext *dc,
                                            VarDecl *selfDecl,
                                            NominalTypeDecl *nominal) {
  auto subs = getSubstitutionsForPropertyInitializer(dc, nominal);

  llvm::SmallPtrSet<VarDecl *, 4> initAccessorSubsumedStorage;
  collectInitAccessorSubsumedStorage(nominal, initAccessorSubsumedStorage);

  llvm::SmallPtrSet<PatternBindingDecl *, 4> alreadyInitialized;
  for (auto member : nominal->getImplementationContext()->getAllMembers()) {
    // Find instance pattern binding declarations that have initializers.
    if (auto pbd = dyn_cast<PatternBindingDecl>(member)) {
      if (pbd->isStatic()) continue;

      if (alreadyInitialized.count(pbd))
        continue;

      // Emit default initialization for an init accessor property.
      if (auto *var = pbd->getSingleVar()) {
        if (var->hasInitAccessor()) {
          auto initAccessor = var->getAccessor(AccessorKind::Init);

          // Make sure that initializations for the accessed properties
          // are emitted before the init accessor that uses them.
          for (auto *property : initAccessor->getAccessedProperties()) {
            auto *PBD = property->getParentPatternBinding();
            if (alreadyInitialized.insert(PBD).second)
              emitMemberInitializer(dc, selfDecl, PBD, subs,
                                    initAccessorSubsumedStorage);
          }

          emitMemberInitializationViaInitAccessor(dc, selfDecl, pbd, subs);
          continue;
        }
      }

      emitMemberInitializer(dc, selfDecl, pbd, subs, initAccessorSubsumedStorage);
    }
  }
}

void SILGenFunction::emitIVarInitializer(SILDeclRef ivarInitializer) {
  auto cd = cast<ClassDecl>(ivarInitializer.getDecl());
  RegularLocation loc(cd);
  loc.markAutoGenerated();

  // Emit 'self', then mark it uninitialized.
  auto selfDecl = cd->getDestructor()->getImplicitSelfDecl();
  SILType selfTy = getLoweredLoadableType(selfDecl->getTypeInContext());
  SILValue selfArg = F.begin()->createFunctionArgument(selfTy, selfDecl);
  SILLocation PrologueLoc(selfDecl);
  PrologueLoc.markAsPrologue();
  // Hard-code self as argument number 1.
  SILDebugVariable DbgVar(selfDecl->isLet(), 1);
  B.emitDebugDescription(PrologueLoc, selfArg, DbgVar);
  selfArg = B.createMarkUninitialized(selfDecl, selfArg,
                                      MarkUninitializedInst::RootSelf);
  assert(selfTy.hasReferenceSemantics() && "can't emit a value type ctor here");
  VarLocs[selfDecl] = VarLoc(selfArg, SILAccessEnforcement::Unknown);

  auto cleanupLoc = CleanupLocation(loc);
  prepareEpilog(cd, std::nullopt, std::nullopt, cleanupLoc);

  // Emit the initializers.
  emitMemberInitializers(cd, selfDecl, cd);

  // Return 'self'.
  B.createReturn(loc, selfArg);

  emitEpilog(loc);
}

void SILGenFunction::emitInitAccessor(AccessorDecl *accessor) {
  RegularLocation loc(accessor);
  loc.markAutoGenerated();

  auto accessorTy = F.getLoweredFunctionType();

  // Gives the body a way to reach `property`: an implicit `inout` stand-in decl
  // that `visitMemberRefExpr` finds through InitAccessorArgumentMappings.
  //
  // - `accesses` properties are always @inout arguments.
  // - `initializes` properties are [out] memory that DI checks: the @out
  //    argument with lowered addresses; under opaque values, where the result
  //    is direct, a local that the epilog loads and returns.
  auto bindProperty = [&](VarDecl *property, SILType type, bool initializes) {
    auto *standIn = ParamDecl::createImplicit(
        getASTContext(), property->getBaseIdentifier(),
        property->getBaseIdentifier(), property->getInterfaceType(), accessor,
        ParamSpecifier::InOut);

    RegularLocation loc(property);
    loc.markAutoGenerated();

    SILValue storage = initializes && !useLoweredAddresses()
                           ? emitTemporaryAllocation(loc, type)
                           : F.begin()->createFunctionArgument(type, standIn);
    if (initializes)
      storage = B.createMarkUninitializedOut(loc, storage);

    VarLocs[standIn] = VarLoc(storage, SILAccessEnforcement::Static);
    InitAccessorArgumentMappings[property] = standIn;
  };

  auto bindInitializedProperties = [&] {
    for (auto [i, property] :
         llvm::enumerate(accessor->getInitializedProperties()))
      bindProperty(property,
                   getSILTypeInContext(accessorTy->getResults()[i], accessorTy),
                   /*initializes=*/true);
  };

  // With lowered addresses, the @out results are the first SIL arguments.
  if (useLoweredAddresses())
    bindInitializedProperties();

  // Collect all of the parameters that represent properties listed by
  // "accesses" attribute. They have to be emitted in order of arguments which
  // means after the "newValue" which is emitted by \c emitBasicProlog.
  auto accessedProperties = accessor->getAccessedProperties();

  // Emit `newValue` argument.
  emitBasicProlog(accessor, accessor->getParameters(),
                  /*selfParam=*/nullptr, TupleType::getEmpty(F.getASTContext()),
                  /*errorType=*/std::nullopt,
                  /*throwsLoc=*/SourceLoc(),
                  /*ignored parameters*/
                  accessedProperties.size() + 1);

  // Emit arguments for all `accesses` properties.
  if (!accessedProperties.empty()) {
    auto propertyIter = accessedProperties.begin();
    auto propertyArgs = accessorTy->getParameters().slice(
        accessorTy->getNumParameters() - accessedProperties.size() - 1,
        accessedProperties.size());

    for (const auto &argument : propertyArgs) {
      bindProperty(*propertyIter, getSILTypeInContext(argument, accessorTy),
                   /*initializes*/ false);
      ++propertyIter;
    }
  }

  // Emit `self` argument.
  emitConstructorMetatypeArg(*this, accessor);

  // With opaque values, the results are direct so 'initializes' properties
  // use locals instead.
  // - Must be after prolog to avoid having debug info stripped.
  // - Must be before prepareEpilog, so their deallocations are below ReturnDest
  //   and they run in the epolog.
  if (!useLoweredAddresses())
    bindInitializedProperties();

  prepareEpilog(accessor,
                accessor->getResultInterfaceType(),
                accessor->getEffectiveThrownErrorType(),
                CleanupLocation(accessor));

  emitProfilerIncrement(accessor->getTypecheckedBody());

  // Emit the actual function body as usual
  emitStmt(accessor->getTypecheckedBody());

  if (useLoweredAddresses())
    emitEpilog(accessor);
  else {
    // Guarantee that the epilog block has a predecessor
    if (B.hasValidInsertionPoint())
      Cleanups.emitBranchAndCleanups(ReturnDest,
                                     ImplicitReturnLocation(accessor));

    // Build the direct return value
    SILValue result;
    {
      SILGenSavedInsertionPoint savedIP(*this, ReturnDest.getBlock());
      assert(B.getInsertionBB()->empty() && "Epilog already set up?");
      SmallVector<SILValue> results;
      for (auto *property : accessor->getInitializedProperties()) {
        auto propertyValueAddr =
            VarLocs[InitAccessorArgumentMappings.lookup(property)].value;
        auto propertyValue = B.emitLoadValueOperation(
            loc, propertyValueAddr, LoadOwnershipQualifier::Take);
        results.push_back(propertyValue);
      }

      if (results.empty())
        result = emitEmptyTuple(loc);
      else if (results.size() == 1)
        result = results[0];
      else
        result = B.createTuple(loc, results);
    }

    SILLocation returnLoc = emitEpilog(accessor, /*UsesCustomEpilog=*/true);
    if (B.hasValidInsertionPoint())
      B.createReturn(returnLoc, result);
  }

  finalizeEmission();
}

void SILGenFunction::emitPropertyWrappedFieldInitAccessor(
    SILDeclRef function, Expr *value, bool EmitProfilerIncrement) {
  auto vd = cast<VarDecl>(function.getDecl());
  auto *declContext = function.getDecl()->getInnermostDeclContext();
  auto &ctx = getASTContext();

  RegularLocation Loc(value);
  Loc.markAutoGenerated();

  auto backingStorage = vd->getPropertyWrapperBackingProperty();
  Type returnTy = vd->getPropertyWrapperBackingPropertyType();

  /// This thunk uses its own return convention, unlike a usual function,
  /// by always returning its result indirect, even if the type is trivial.
  ///
  /// Because of that, much of the work that would normally be handled in SILGen
  /// using standard function conventions is done manually here, when
  /// -enable-sil-opaque-values is disabled. Part of the reason for this is
  /// that calls to this accessor are lowered after DefiniteInitialization.
  if (useLoweredAddresses()) {
    returnTy = TupleType::getEmpty(F.getASTContext());

    auto loweredFuncDeclTy = F.getLoweredFunctionType();
    auto createArgument = [&](VarDecl *property, SILType type,
                              bool markUninitialized = false) {
      auto *arg = ParamDecl::createImplicit(
          getASTContext(), property->getBaseIdentifier(),
          property->getBaseIdentifier(), property->getInterfaceType(),
          declContext, ParamSpecifier::InOut);

      RegularLocation loc(property);
      loc.markAutoGenerated();

      SILValue argValue = F.begin()->createFunctionArgument(type, arg);
      if (markUninitialized) {
        argValue = B.createMarkUninitializedOut(loc, argValue);
      }

      VarLocs[arg] = VarLoc(argValue, SILAccessEnforcement::Static);
      InitAccessorArgumentMappings[property] = arg;
    };

    // Emit @out backing storage argument
    auto backingStorageTy = getSILTypeInContext(
        loweredFuncDeclTy->getResults()[0], loweredFuncDeclTy);
    createArgument(backingStorage, backingStorageTy, /*markUninitialized=*/true);
  }

  // Create the `newValue` argument
  ParameterList *params = nullptr;
  auto newValueParam = new (ctx)
      ParamDecl(SourceLoc(), SourceLoc(), ctx.getIdentifier("$input_value"),
                SourceLoc(), ctx.getIdentifier("$input_value"), declContext);
  newValueParam->setSpecifier(ParamSpecifier::LegacyOwned);
  newValueParam->setImplicit();
  newValueParam->setInterfaceType(
      vd->getPropertyWrapperInitValueInterfaceType());
  params =
      ParameterList::create(ctx, SourceLoc(), {newValueParam}, SourceLoc());

  // Nominal contexts have an extra trailing metatype argument,
  // local contexts do not
  const bool isLocalContext = vd->getDeclContext()->isLocalContext();
  auto numIgnoredParams = isLocalContext ? 0 : 1;
  emitBasicProlog(declContext, params,
                  /*selfParam=*/nullptr, returnTy,
                  /*errorType=*/std::nullopt,
                  /*throwsLoc=*/SourceLoc(),
                  /*ignored parameters*/ numIgnoredParams);

  // Emit the `self` argument.
  if (!isLocalContext)
    emitConstructorMetatypeArg(*this, vd);

  prepareEpilog(declContext, returnTy,
                std::nullopt, CleanupLocation(Loc));

  if (EmitProfilerIncrement)
    emitProfilerIncrement(value);

  FullExpr scope(Cleanups, CleanupLocation(value));

  // Create an opaque value binding that maps 'newValue' to the wrapper's
  // wrappedValue AST placeholder. This makes the argument available when
  // init(wrappedValue:) is emitted
  std::optional<SILGenFunction::OpaqueValueRAII> opaqueValue;
  auto initInfo = vd->getPropertyWrapperInitializerInfo();
  auto *placeholder = initInfo.getWrappedValuePlaceholder();
  opaqueValue.emplace(
      *this, placeholder->getOpaqueValuePlaceholder(),
      maybeEmitValueOfLocalVarDecl(newValueParam, AccessKind::Read));
  assert(value == initInfo.getInitFromWrappedValue());

  if (useLoweredAddresses()) {
    // Prepare InitializationPtr for the @out return buffer
    auto backingStorageArg = InitAccessorArgumentMappings[backingStorage];
    auto backingStorageAddr = VarLocs[backingStorageArg].value;
    InitializationPtr init(new KnownAddressInitialization(backingStorageAddr));

    // Intialize the @out buffer with the given expression
    emitExprInto(value, init.get());
  } else {
    emitReturnExpr(Loc, value);
  }

  // Emit epilog/cleanups
  emitEpilog(Loc);
  finalizeEmission();
}
