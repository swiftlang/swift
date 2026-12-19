//===--- IRABIDetailsProvider.cpp - Get ABI details for decls ---*- C++ -*-===//
//
// This source file is part of the Swift.org open source project
//
// Copyright (c) 2014 - 2022 Apple Inc. and the Swift project authors
// Licensed under Apache License v2.0 with Runtime Library Exception
//
// See https://swift.org/LICENSE.txt for license information
// See https://swift.org/CONTRIBUTORS.txt for the list of Swift project authors
//
//===----------------------------------------------------------------------===//

#include "swift/IRGen/IRABIDetailsProvider.h"
#include "BitPatternReader.h"
#include "Callee.h"
#include "FixedTypeInfo.h"
#include "GenEnum.h"
#include "GenPointerAuth.h"
#include "GenType.h"
#include "GenericRequirement.h"
#include "IRGen.h"
#include "IRGenModule.h"
#include "MetadataLayout.h"
#include "NativeConventionSchema.h"

// FIXME: This include should removed once getFunctionLoweredSignature() is
//        updated to take a different approach.
#include "../SILGen/SILGen.h"

#include "swift/AST/ASTContext.h"
#include "swift/AST/AbstractLayout.h"
#include "swift/AST/ASTMangler.h"
#include "swift/AST/IRGenOptions.h"
#include "swift/AST/SerializableHiddenTypeInfoRepresentation.h"
#include "swift/AST/Types.h"
#include "swift/IRGen/Linking.h"
#include "swift/SIL/SILModule.h"
#include "swift/Subsystems.h"
#include "clang/CodeGen/SwiftCallingConv.h"
#include "llvm/IR/DerivedTypes.h"
#include <optional>

using namespace swift;
using namespace irgen;

static std::optional<Type>
getPrimitiveTypeFromLLVMType(ASTContext &ctx, const llvm::Type *type) {
  if (const auto *intType = dyn_cast<llvm::IntegerType>(type)) {
    switch (intType->getBitWidth()) {
    case 1:
      return ctx.getBoolType();
    case 8:
      return ctx.getUInt8Type();
    case 16:
      return ctx.getUInt16Type();
    case 32:
      return ctx.getUInt32Type();
    case 64:
      return ctx.getUInt64Type();
    case 128:
      return ctx.getUInt128Type();
    default:
      return std::nullopt;
    }
  }
  if (type->isFloatTy()) {
    return ctx.getFloatType();
  }
  if (type->isDoubleTy()) {
    return ctx.getDoubleType();
  }
  if (type->isPointerTy()) {
    return ctx.getOpaquePointerType();
  }
  if (const auto *vecTy = dyn_cast<llvm::VectorType>(type)) {
    auto elemTy = getPrimitiveTypeFromLLVMType(ctx, vecTy->getElementType());
    if (!elemTy)
      return std::nullopt;
    auto elemCount = vecTy->getElementCount();
    if (!elemCount.isFixed())
      return std::nullopt;
    return BuiltinVectorType::get(ctx, *elemTy, elemCount.getFixedValue());
  }
  return std::nullopt;
}

namespace swift {

class IRABIDetailsProviderImpl {
public:
  IRABIDetailsProviderImpl(ModuleDecl &mod, const IRGenOptions &opts)
      : typeConverter(mod),
        silMod(SILModule::createEmptyModule(&mod, typeConverter, silOpts)),
        IRGen(opts, *silMod), IGM(IRGen, IRGen.createTargetMachine()) {}

  std::optional<IRABIDetailsProvider::SizeAndAlignment>
  getTypeSizeAlignment(const NominalTypeDecl *TD,
                       ResilienceExpansion expansion) {
    // A layout known inside its defining module may still be opaque to clients.
    if (expansion == ResilienceExpansion::Minimal &&
        !typeConverter
             .getTypeProperties(TD->getDeclaredTypeInContext(),
                                TypeExpansionContext::minimal())
             .isFixedABI())
      return std::nullopt;
    auto *TI = &IGM.getTypeInfoForUnlowered(TD->getDeclaredTypeInContext());
    auto *fixedTI = dyn_cast<FixedTypeInfo>(TI);
    if (!fixedTI)
      return std::nullopt;
    return IRABIDetailsProvider::SizeAndAlignment{
        fixedTI->getFixedSize().getValue(),
        fixedTI->getFixedAlignment().getValue()};
  }

  bool isTypeTrivial(const NominalTypeDecl *TD) {
    auto type = TD->getDeclaredTypeInContext();
    // The TypeInfo can use the defining module's layout. Do not expose those
    // assumptions in a header if the type is nontrivial at minimal expansion.
    if (!typeConverter.getTypeProperties(type, TypeExpansionContext::minimal())
             .isTrivial())
      return false;

    auto &TI = IGM.getTypeInfoForUnlowered(type);
    return TI.isFixedSize(ResilienceExpansion::Minimal) &&
           TI.isTriviallyDestroyable(ResilienceExpansion::Minimal) &&
           TI.isCopyable(ResilienceExpansion::Minimal) &&
           TI.isBitwiseTakable(ResilienceExpansion::Minimal);
  }

  bool isTypeBitwiseTakable(const NominalTypeDecl *TD) {
    auto type = TD->getDeclaredTypeInContext();
    // The header is also used outside this module's resilience domain. The
    // locally lowered TypeInfo alone may expose a resilient field's layout.
    if (!typeConverter.getTypeProperties(type, TypeExpansionContext::minimal())
             .isFixedABI())
      return false;
    const auto &typeInfo = IGM.getTypeInfoForUnlowered(type);
    return typeInfo.isFixedSize(ResilienceExpansion::Minimal) &&
           typeInfo.isBitwiseTakable(ResilienceExpansion::Minimal);
  }

  bool isSingleSwiftRetainablePointer(const NominalTypeDecl *TD) {
    return isTypeBitwiseTakable(TD) &&
           IGM.getTypeInfoForUnlowered(TD->getDeclaredTypeInContext())
               .isSingleSwiftRetainablePointer(ResilienceExpansion::Minimal);
  }

  std::optional<IRABIDetailsProvider::ExtraInhabitant>
  getTypeExtraInhabitant(const NominalTypeDecl *TD) {
    auto layout = getTypeSizeAlignment(TD, ResilienceExpansion::Minimal);
    if (!layout || !layout->size)
      return std::nullopt;
    auto &TI = cast<FixedTypeInfo>(
        IGM.getTypeInfoForUnlowered(TD->getDeclaredTypeInContext()));
    if (!TI.getFixedExtraInhabitantCount(IGM))
      return std::nullopt;

    auto mask = TI.getFixedExtraInhabitantMask(IGM);
    if (mask.isZero() || mask.getBitWidth() != layout->size * 8)
      return std::nullopt;
    auto value = TI.getFixedExtraInhabitantValue(IGM, mask.getBitWidth(), 0);
    BitPatternReader maskReader(mask, IGM.Triple.isLittleEndian());
    BitPatternReader valueReader(value, IGM.Triple.isLittleEndian());
    IRABIDetailsProvider::ExtraInhabitant result;
    for (unsigned i = 0; i < layout->size; ++i) {
      result.mask.push_back(maskReader.read(8).getZExtValue());
      result.value.push_back(valueReader.read(8).getZExtValue());
    }
    return result;
  }

  AbstractTypeLayout getAbstractTypeLayout(const NominalTypeDecl *TD) {
    auto &typeInfo =
        IGM.getTypeInfoForUnlowered(TD->getDeclaredTypeInContext());

    if (IGM.getOptions().DumpAbstractTypeLayoutInfo !=
        IRGenOptions::AbstractTypeLayoutInfoDumpKind::None) {
      auto type = TD->getDeclaredTypeInContext()->getCanonicalType();
      auto mangledName =
          Mangle::ASTMangler(TD->getASTContext()).mangleNominalType(TD);
      IGM.dumpAbstractTypeLayoutInfo(type, mangledName, "serialization");
    }

    AbstractTypeLayout layout;
    auto type = TD->getDeclaredInterfaceType();
    auto properties = typeConverter.getTypeProperties(
        TD->getDeclaredTypeInContext(), TypeExpansionContext::minimal());
    layout.typeProperties = properties;
    if (type->hasReferenceSemantics())
      layout.referenceCountingSystem = type->getReferenceCounting();
    layout.typeInfoRepresentation =
        typeInfo.createSerializableHiddenTypeInfoRepresentation(IGM);
    return layout;
  }

  IRABIDetailsProvider::FunctionABISignature
  getTypeMetadataAccessFunctionSignature() {
    auto &ctx = IGM.getSwiftModule()->getASTContext();
    llvm::StructType *responseTy = IGM.getTypeMetadataResponseTy();
    IRABIDetailsProvider::TypeRecordABIRepresentation::MemberVectorTy members;
    for (auto *elementTy : responseTy->elements())
      members.push_back(*getPrimitiveTypeFromLLVMType(ctx, elementTy));
    auto returnTy =
        IRABIDetailsProvider::TypeRecordABIRepresentation(std::move(members));
    auto paramTy = IRABIDetailsProvider::TypeRecordABIRepresentation(
        {*getPrimitiveTypeFromLLVMType(ctx,
                                       IGM.getTypeMetadataRequestParamTy())});
    return {returnTy, {paramTy}};
  }

  SmallVector<GenericRequirement, 2>
  getTypeMetadataAccessFunctionGenericRequirementParameters(
      NominalTypeDecl *nominal) {
    GenericTypeRequirements requirements(IGM, nominal);
    SmallVector<GenericRequirement, 2> result;
    for (const auto &req : requirements.getRequirements())
      result.push_back(req);
    return result;
  }

  llvm::MapVector<EnumElementDecl *, IRABIDetailsProvider::EnumElementInfo>
  getEnumTagMapping(const EnumDecl *ED) {
    llvm::MapVector<EnumElementDecl *, IRABIDetailsProvider::EnumElementInfo>
        elements;
    auto &enumImplStrat = getEnumImplStrategy(
        IGM, ED->DeclContext::getDeclaredTypeInContext()->getCanonicalType());

    for (auto *element : ED->getAllElements()) {
      auto tagIdx = enumImplStrat.getTagIndex(element);
      auto *global = cast<llvm::GlobalVariable>(
          IGM.getAddrOfEnumCase(element, NotForDefinition).getAddress());
      elements.insert({element, {tagIdx, global->getName()}});
    }

    return elements;
  }

  std::optional<LoweredFunctionSignature>
  getFunctionLoweredSignature(AbstractFunctionDecl *fd) {
    // FIXME: Tuple parameter mapping support.
    for (auto param : *fd->getParameters()) {
      auto paramTy = param->getInterfaceType();
      // A parameter with an error type, e.g. a redeclared one, has no lowered
      // parameter to map to.
      if (paramTy->hasError())
        return std::nullopt;
      if (auto *tuple = paramTy->getAs<TupleType>()) {
        // An 'inout ()' parameter is passed by address, unlike '()', so it
        // can't be skipped like an empty tuple.
        if (tuple->getNumElements() > 0 || param->isInOut())
          return std::nullopt;
      }
    }

    auto declRef = SILDeclRef(fd);
    // Reuse the SILGenModule: destroying one verifies the whole SILModule,
    // which grows with every lowered function.
    if (!silGenMod)
      silGenMod = std::make_unique<Lowering::SILGenModule>(
          *silMod, silMod->getSwiftModule());
    auto function = silGenMod->getFunction(declRef, swift::NotForDefinition);

    IGM.lowerSILFunction(function);
    auto silFuncType = function->getLoweredFunctionType();
    // FIXME: Async function support.
    if (silFuncType->isAsync())
      return std::nullopt;
    if (silFuncType->getLanguage() != SILFunctionLanguage::Swift)
      return std::nullopt;

    llvm::SmallVector<const ParamDecl *, 8> silParamMapping;

    auto funcPointerKind =
        FunctionPointerKind(FunctionPointerKind::BasicKind::Function);

    auto *abiDetails = new (signatureExpansions.Allocate())
        SignatureExpansionABIDetails(Signature::getUncachedABIDetails(
            IGM, silFuncType, funcPointerKind));

    auto result = LoweredFunctionSignature(fd, *this, *abiDetails);
    // Save metadata source types to avoid keeping the SIL func around.
    for (const auto &typeSource :
         abiDetails->polymorphicSignatureExpandedTypeSources) {
      typeSource.visit(
          [&](const GenericRequirement &reqt) {},
          [&](const MetadataSource &metadataSource) {
            auto index = metadataSource.getParamIndex();
            auto canType =
                silFuncType->getParameters()[index].getInterfaceType();
            result.metadataSourceTypes.push_back(canType);
          });
    }
    // Verify that the signature param count matches the IR param count.
    size_t signatureParamCount = 0;
    result.visitParameterList(
        [&](const LoweredFunctionSignature::IndirectResultValue
                &indirectResult) { ++signatureParamCount; },
        [&](const LoweredFunctionSignature::DirectParameter &param) {
          param.enumerateRecordMembers([&](clang::CharUnits, clang::CharUnits,
                                           Type) { ++signatureParamCount; });
        },
        [&](const LoweredFunctionSignature::IndirectParameter &param) {
          ++signatureParamCount;
        },
        [&](const LoweredFunctionSignature::GenericRequirementParameter
                &genericRequirementParam) { ++signatureParamCount; },
        [&](const LoweredFunctionSignature::MetadataSourceParameter
                &metadataSrcParam) { ++signatureParamCount; },
        [&](const LoweredFunctionSignature::ContextParameter &) {
          ++signatureParamCount;
        },
        [&](const LoweredFunctionSignature::ErrorResultValue &) {
          ++signatureParamCount;
        });
    // Return nothing if we were unable to represent the exact signature
    // parameters.
    if (signatureParamCount != abiDetails->numParamIRTypesInSignature)
      return std::nullopt;

    return result;
  }

  using MethodDispatchInfo = IRABIDetailsProvider::MethodDispatchInfo;

  std::optional<MethodDispatchInfo::PointerAuthDiscriminator>
  getMethodPointerAuthInfo(const AbstractFunctionDecl *funcDecl,
                           SILDeclRef method) {
    // FIXME: Async support.
    if (funcDecl->hasAsync())
      return std::nullopt;
    const auto &schema = IGM.getOptions().PointerAuth.SwiftClassMethods;
    if (!schema)
      return std::nullopt;
    auto discriminator =
        PointerAuthInfo::getOtherDiscriminator(IGM, schema, method);
    return MethodDispatchInfo::PointerAuthDiscriminator{
        discriminator->getZExtValue()};
  }

  std::optional<MethodDispatchInfo>
  getMethodDispatchInfo(const AbstractFunctionDecl *funcDecl) {
    if (funcDecl->isSemanticallyFinal())
      return MethodDispatchInfo::direct();
    // If this is an override of an existing method, then lookup
    // its base method in its base class.
    if (auto *overridenDecl = funcDecl->getOverriddenDecl())
      funcDecl = overridenDecl;
    auto *parentClass = dyn_cast<ClassDecl>(funcDecl->getDeclContext());
    if (!parentClass)
      return MethodDispatchInfo::direct();
    // Resilient indirect calls should go through a thunk.
    if (parentClass->hasResilientMetadata())
      return MethodDispatchInfo::thunk(
          LinkEntity::forDispatchThunk(
              SILDeclRef(const_cast<AbstractFunctionDecl *>(funcDecl)))
              .mangleAsString(IGM.Context));
    auto &layout = IGM.getMetadataLayout(parentClass);
    if (!isa<ClassMetadataLayout>(layout))
      return {};
    auto &classLayout = cast<ClassMetadataLayout>(layout);
    auto silDecl = SILDeclRef(const_cast<AbstractFunctionDecl *>(funcDecl));
    auto *mi = classLayout.getStoredMethodInfoIfPresent(silDecl);
    if (!mi)
      return {};
    switch (mi->TheKind) {
    case ClassMetadataLayout::MethodInfo::Kind::DirectImpl:
      return MethodDispatchInfo::direct();
    case ClassMetadataLayout::MethodInfo::Kind::Offset:
      if (mi->TheOffset.isStatic()) {
        return MethodDispatchInfo::indirectVTableStaticOffset(
            /*offset=*/mi->TheOffset.getStaticOffset().getValue(),
            getMethodPointerAuthInfo(funcDecl, silDecl));
      }
      assert(mi->TheOffset.isDynamic());
      return MethodDispatchInfo::indirectVTableRelativeOffset(
          /*offset=*/mi->TheOffset.getRelativeOffset().getValue(),
          /*symbolName=*/
          LinkEntity::forClassMetadataBaseOffset(parentClass).mangleAsString(IGM.Context),
          getMethodPointerAuthInfo(funcDecl, silDecl));
    }
    llvm_unreachable("invalid kind");
  }

  Type getClassBaseOffsetSymbolType() const {
    return *getPrimitiveTypeFromLLVMType(
        silMod->getASTContext(), IGM.ClassMetadataBaseOffsetTy->elements()[0]);
  }

  Lowering::TypeConverter typeConverter;
  // Default silOptions are sufficient, as we don't need to generated SIL.
  SILOptions silOpts;
  std::unique_ptr<SILModule> silMod;
  IRGenerator IRGen;
  IRGenModule IGM;
  // Destroyed before IGM and silMod; its destructor verifies silMod.
  std::unique_ptr<Lowering::SILGenModule> silGenMod;
  llvm::SpecificBumpPtrAllocator<SignatureExpansionABIDetails>
      signatureExpansions;
};

} // namespace swift

static bool enumerateNativeSchemaComponents(
    IRGenModule &IGM, const NativeConventionSchema &schema,
    const irgen::TypeInfo &typeDetails,
    llvm::function_ref<void(clang::CharUnits, clang::CharUnits, Type)>
        callback) {
  assert(!schema.requiresIndirect());
  auto typeSize = clang::CharUnits::fromQuantity(
      cast<FixedTypeInfo>(typeDetails).getFixedSize().getValue());
  bool hasError = false;
  schema.enumerateComponents(
      [&](clang::CharUnits offset, clang::CharUnits end, llvm::Type *type) {
        auto primitiveType = getPrimitiveTypeFromLLVMType(
            IGM.getSwiftModule()->getASTContext(), type);
        if (!primitiveType) {
          hasError = true;
          return;
        }
        assert(offset < typeSize &&
               "offset can't be higher than the size of the type.");
        callback(offset, std::min(end, typeSize), *primitiveType);
      });
  return hasError;
}

LoweredFunctionSignature::LoweredFunctionSignature(
    const AbstractFunctionDecl *FD, IRABIDetailsProviderImpl &owner,
    const irgen::SignatureExpansionABIDetails &abiDetails)
    : FD(FD), owner(owner), abiDetails(abiDetails) {}

LoweredFunctionSignature::DirectResultType::DirectResultType(
    IRABIDetailsProviderImpl &owner, const irgen::TypeInfo &typeDetails)
    : owner(owner), typeDetails(typeDetails) {}

bool LoweredFunctionSignature::DirectResultType::enumerateRecordMembers(
    llvm::function_ref<void(clang::CharUnits, clang::CharUnits, Type)> callback)
    const {
  auto &schema = typeDetails.nativeReturnValueSchema(owner.IGM);
  return enumerateNativeSchemaComponents(owner.IGM, schema, typeDetails,
                                         callback);
}

LoweredFunctionSignature::DirectParameter::DirectParameter(
    IRABIDetailsProviderImpl &owner, const irgen::TypeInfo &typeDetails,
    const ParamDecl &paramDecl, ParameterConvention convention)
    : owner(owner), typeDetails(typeDetails), paramDecl(paramDecl),
      convention(convention) {}

LoweredFunctionSignature::IndirectParameter::IndirectParameter(
    const ParamDecl &paramDecl, ParameterConvention convention)
    : paramDecl(paramDecl), convention(convention) {}

bool LoweredFunctionSignature::DirectParameter::enumerateRecordMembers(
    llvm::function_ref<void(clang::CharUnits, clang::CharUnits, Type)> callback)
    const {
  auto &schema = typeDetails.nativeParameterValueSchema(owner.IGM);
  return enumerateNativeSchemaComponents(owner.IGM, schema, typeDetails,
                                         callback);
}

LoweredFunctionSignature::GenericRequirementParameter::
    GenericRequirementParameter(const GenericRequirement &requirement)
    : requirement(requirement) {}

LoweredFunctionSignature::MetadataSourceParameter::MetadataSourceParameter(
    const CanType &type)
    : type(type) {}

std::optional<LoweredFunctionSignature::DirectResultType>
LoweredFunctionSignature::getDirectResultType() const {
  if (!abiDetails.directResult)
    return std::nullopt;
  // A result with an empty native representation, like `Never` or an empty C++
  // record, is not returned in the LLVM IR signature.
  const auto &typeInfo = abiDetails.directResult->typeInfo.get();
  if (typeInfo.nativeReturnValueSchema(owner.IGM).empty())
    return std::nullopt;
  return DirectResultType(owner, typeInfo);
}

size_t LoweredFunctionSignature::getNumIndirectResultValues() const {
  return abiDetails.indirectResults.size();
}

void LoweredFunctionSignature::visitParameterList(
    llvm::function_ref<void(const IndirectResultValue &)> indirectResultVisitor,
    llvm::function_ref<void(const DirectParameter &)> directParamVisitor,
    llvm::function_ref<void(const IndirectParameter &)> indirectParamVisitor,
    llvm::function_ref<void(const GenericRequirementParameter &)>
        genericRequirementVisitor,
    llvm::function_ref<void(const MetadataSourceParameter &)>
        metadataSourceVisitor,
    llvm::function_ref<void(const ContextParameter &)> contextParamVisitor,
    llvm::function_ref<void(const ErrorResultValue &)> errorResultVisitor)
    const {
  // Indirect result values come before parameters.
  for (const auto &r : abiDetails.indirectResults)
    indirectResultVisitor(IndirectResultValue(r.hasSRet));

  // Traverse ABI parameters, mapping them back to the AST parameters.
  llvm::SmallVector<const ParamDecl *, 8> silParamMapping;
  for (auto param : *FD->getParameters()) {
    // FIXME: tuples map to more than one sil param (but they're not yet
    // representable by the consumer).
    if (!param->getInterfaceType()->isVoid())
      silParamMapping.push_back(param);
  }
  size_t currentSilParam = 0;
  for (const auto &abiParam : abiDetails.parameters) {
    bool isIndirect = true;
    if (!isIndirectFormalParameter(abiParam.convention)) {
      const auto &schema =
          abiParam.typeInfo.get().nativeParameterValueSchema(owner.IGM);
      if (!schema.requiresIndirect()) {
        // Skip ABI parameters with empty native representation, as they're not
        // emitted in the LLVM IR signature.
        if (schema.empty()) {
          ++currentSilParam;
          continue;
        }
        isIndirect = false;
      }
    }

    const ParamDecl *paramDecl = abiParam.isSelf
                                     ? FD->getImplicitSelfDecl()
                                     : silParamMapping[currentSilParam];
    ++currentSilParam;
    if (!isIndirect) {
      DirectParameter param(owner, abiParam.typeInfo, *paramDecl,
                            abiParam.convention);
      directParamVisitor(param);
    } else {
      IndirectParameter param(*paramDecl, abiParam.convention);
      indirectParamVisitor(param);
    }
  }
  // FIXME: Use one assert for indirect self too.
  if (FD->getImplicitSelfDecl())
    assert(currentSilParam == (silParamMapping.size() + 1) ||
           currentSilParam == silParamMapping.size());
  else
    assert(currentSilParam == silParamMapping.size());

  // Generic requirements come next.
  size_t metadataSourceIndex = 0;
  for (const auto &typeSource :
       abiDetails.polymorphicSignatureExpandedTypeSources) {
    typeSource.visit(
        [&](const GenericRequirement &reqt) {
          genericRequirementVisitor(GenericRequirementParameter(reqt));
        },
        [&](const MetadataSource &metadataSource) {
          metadataSourceVisitor(MetadataSourceParameter(
              metadataSourceTypes[metadataSourceIndex]));
          ++metadataSourceIndex;
        });
  }

  if (abiDetails.hasTrailingSelfParam) {
    assert(!abiDetails.hasContextParam);
    indirectParamVisitor(IndirectParameter(
        *FD->getImplicitSelfDecl(),
        FD->getImplicitSelfDecl()->getValueOwnership() == ValueOwnership::Owned
            ? ParameterConvention::Direct_Owned
            : ParameterConvention::Direct_Guaranteed));
  } else if (abiDetails.hasContextParam) {
    contextParamVisitor(ContextParameter());
  }

  if (abiDetails.hasErrorResult)
    errorResultVisitor(ErrorResultValue());
}

IRABIDetailsProvider::IRABIDetailsProvider(ModuleDecl &mod,
                                           const IRGenOptions &opts)
    : impl(std::make_unique<IRABIDetailsProviderImpl>(mod, opts)) {}

IRABIDetailsProvider::~IRABIDetailsProvider() {}

std::optional<IRABIDetailsProvider::SizeAndAlignment>
IRABIDetailsProvider::getTypeSizeAlignment(const NominalTypeDecl *TD,
                                           ResilienceExpansion expansion) {
  return impl->getTypeSizeAlignment(TD, expansion);
}

std::optional<IRABIDetailsProvider::ExtraInhabitant>
IRABIDetailsProvider::getTypeExtraInhabitant(const NominalTypeDecl *TD) {
  return impl->getTypeExtraInhabitant(TD);
}

bool IRABIDetailsProvider::isTypeTrivial(const NominalTypeDecl *TD) {
  return impl->isTypeTrivial(TD);
}

bool IRABIDetailsProvider::isTypeBitwiseTakable(const NominalTypeDecl *TD) {
  return impl->isTypeBitwiseTakable(TD);
}

bool IRABIDetailsProvider::isSingleSwiftRetainablePointer(
    const NominalTypeDecl *TD) {
  return impl->isSingleSwiftRetainablePointer(TD);
}

AbstractTypeLayout IRABIDetailsProvider::getAbstractTypeLayout(
    const NominalTypeDecl *TD) {
  return impl->getAbstractTypeLayout(TD);
}

std::optional<LoweredFunctionSignature>
IRABIDetailsProvider::getFunctionLoweredSignature(AbstractFunctionDecl *fd) {
  return impl->getFunctionLoweredSignature(fd);
}

IRABIDetailsProvider::FunctionABISignature
IRABIDetailsProvider::getTypeMetadataAccessFunctionSignature() {
  return impl->getTypeMetadataAccessFunctionSignature();
}

SmallVector<GenericRequirement, 2>
IRABIDetailsProvider::getTypeMetadataAccessFunctionGenericRequirementParameters(
    NominalTypeDecl *nominal) {
  return impl->getTypeMetadataAccessFunctionGenericRequirementParameters(
      nominal);
}

llvm::MapVector<EnumElementDecl *, IRABIDetailsProvider::EnumElementInfo>
IRABIDetailsProvider::getEnumTagMapping(const EnumDecl *ED) {
  return impl->getEnumTagMapping(ED);
}

std::optional<IRABIDetailsProvider::MethodDispatchInfo>
IRABIDetailsProvider::getMethodDispatchInfo(
    const AbstractFunctionDecl *funcDecl) {
  return impl->getMethodDispatchInfo(funcDecl);
}

Type IRABIDetailsProvider::getClassBaseOffsetSymbolType() const {
  return impl->getClassBaseOffsetSymbolType();
}
