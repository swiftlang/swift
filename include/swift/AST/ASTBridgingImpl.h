//===--- ASTBridgingImpl.h - header for the swift ASTBridging module ------===//
//
// This source file is part of the Swift.org open source project
//
// Copyright (c) 2023 - 2025 Apple Inc. and the Swift project authors
// Licensed under Apache License v2.0 with Runtime Library Exception
//
// See https://swift.org/LICENSE.txt for license information
// See https://swift.org/CONTRIBUTORS.txt for the list of Swift project authors
//
//===----------------------------------------------------------------------===//

#ifndef SWIFT_AST_ASTBRIDGINGIMPL_H
#define SWIFT_AST_ASTBRIDGINGIMPL_H

#include "swift/AST/ASTContext.h"
#include "swift/AST/ArgumentList.h"
#include "swift/AST/AvailabilityDomain.h"
#include "swift/AST/ConformanceLookup.h"
#include "swift/AST/Decl.h"
#include "swift/AST/Expr.h"
#include "swift/AST/GenericSignature.h"
#include "swift/AST/GenericEnvironment.h"
#include "swift/AST/IfConfigClauseRangeInfo.h"
#include "swift/AST/MacroDeclaration.h"
#include "swift/AST/ProtocolConformance.h"
#include "swift/AST/ProtocolConformanceRef.h"
#include "swift/AST/SourceFile.h"
#include "swift/AST/Stmt.h"
#include "swift/Basic/Assertions.h"
#include "swift/Basic/Fingerprint.h"

SWIFT_BEGIN_NULLABILITY_ANNOTATIONS

//===----------------------------------------------------------------------===//
// MARK: BridgedConsumedLookupResult
//===----------------------------------------------------------------------===//

BridgedConsumedLookupResult::BridgedConsumedLookupResult(
    swift::Identifier name, swift::SourceLoc sourceLoc, SwiftInt flag)
    : Name(name), NameLoc(swift::SourceLoc(sourceLoc)), Flag(flag) {}

//===----------------------------------------------------------------------===//
// MARK: BridgedDeclNameRef
//===----------------------------------------------------------------------===//

BridgedDeclNameRef::BridgedDeclNameRef()
    : BridgedDeclNameRef(swift::DeclNameRef()) {}

BridgedDeclNameRef::BridgedDeclNameRef(swift::DeclNameRef name)
  : opaque(name.getOpaqueValue()) {}

swift::DeclNameRef BridgedDeclNameRef::unbridged() const {
  return swift::DeclNameRef::getFromOpaqueValue(opaque);
}

//===----------------------------------------------------------------------===//
// MARK: BridgedDeclNameLoc
//===----------------------------------------------------------------------===//

BridgedDeclNameLoc::BridgedDeclNameLoc(swift::DeclNameLoc loc)
    : LocationInfo(loc.LocationInfo),
      NumArgumentLabels(loc.NumArgumentLabels),
      HasModuleSelectorLoc(loc.HasModuleSelectorLoc) {}

swift::DeclNameLoc BridgedDeclNameLoc::unbridged() const {
  return swift::DeclNameLoc(LocationInfo, NumArgumentLabels,
                            HasModuleSelectorLoc);
}

//===----------------------------------------------------------------------===//
// MARK: BridgedLangOptions
//===----------------------------------------------------------------------===//

BridgedLangOptions::BridgedLangOptions(const swift::LangOptions &langOpts)
  : LangOpts(&langOpts) { }

const swift::LangOptions &BridgedLangOptions::unbridged() const {
  return *LangOpts;
}

//===----------------------------------------------------------------------===//
// MARK: BridgedASTContext
//===----------------------------------------------------------------------===//

BridgedASTContext::BridgedASTContext(swift::ASTContext &ctx) : Ctx(&ctx) {}

swift::ASTContext &BridgedASTContext::unbridged() const { return *Ctx; }

BridgedASTContext BridgedASTContext_fromRaw(void * _Nonnull ptr) {
  return *static_cast<swift::ASTContext *>(ptr);
}

void *_Nullable BridgedASTContext_allocate(BridgedASTContext bridged,
                                           size_t size, size_t alignment) {
  return bridged.unbridged().Allocate(size, alignment);
}

BridgedStringRef BridgedASTContext_allocateCopyString(BridgedASTContext bridged,
                                                      BridgedStringRef cStr) {
  return bridged.unbridged().AllocateCopy(cStr.unbridged());
}

#define IDENTIFIER_WITH_NAME(Name, _)                                          \
  swift::Identifier BridgedASTContext_id_##Name(BridgedASTContext bridged) {   \
    return bridged.unbridged().Id_##Name;                                      \
  }
#include "swift/AST/KnownIdentifiers.def"

//===----------------------------------------------------------------------===//
// MARK: BridgedDeclContext
//===----------------------------------------------------------------------===//

bool BridgedDeclContext_isLocalContext(BridgedDeclContext dc) {
  return dc.unbridged()->isLocalContext();
}

bool BridgedDeclContext_isTypeContext(BridgedDeclContext dc) {
  return dc.unbridged()->isTypeContext();
}

bool BridgedDeclContext_isModuleScopeContext(BridgedDeclContext dc) {
  return dc.unbridged()->isModuleScopeContext();
}

bool BridgedDeclContext_isClosureExpr(BridgedDeclContext dc) {
  return llvm::isa_and_present<swift::ClosureExpr>(
      llvm::dyn_cast<swift::AbstractClosureExpr>(dc.unbridged()));
}

BridgedClosureExpr BridgedDeclContext_castToClosureExpr(BridgedDeclContext dc) {
  return llvm::cast<swift::ClosureExpr>(
      llvm::cast<swift::AbstractClosureExpr>(dc.unbridged()));
}

BridgedASTContext BridgedDeclContext_getASTContext(BridgedDeclContext dc) {
  return dc.unbridged()->getASTContext();
}

BridgedSourceFile
BridgedDeclContext_getParentSourceFile(BridgedDeclContext dc) {
  return dc.unbridged()->getParentSourceFile();
}

//===----------------------------------------------------------------------===//
// MARK: BridgedSoureFile
//===----------------------------------------------------------------------===//

bool BridgedSourceFile_isScriptMode(BridgedSourceFile sf) {
  return sf.unbridged()->isScriptMode();
}

void BridgedSourceFile_addTopLevelDecl(BridgedSourceFile sf, BridgedDecl decl) {
  auto &file = sf.unbridged()->getOrCreateSynthesizedFile();
  file.addTopLevelDecl(decl.unbridged());
  file.getParentModule()->clearLookupCache();
}

BridgedNullableSourceFile
BridgedFileUnit_castToSourceFile(BridgedFileUnit fileUnit) {
  return llvm::dyn_cast<swift::SourceFile>(fileUnit.unbridged());
}

//===----------------------------------------------------------------------===//
// MARK: BridgedDeclObj
//===----------------------------------------------------------------------===//

BridgedDeclObj::BridgedDeclObj(BridgedDecl decl)
    : obj(static_cast<SwiftObject>(decl.unbridged())) {}

swift::SourceLoc BridgedDeclObj::getLoc() const {
  return unbridged()->getLoc();
}

BridgedDeclObj BridgedDeclObj::getModuleContext() const {
  return {unbridged()->getModuleContext()};
}

OptionalBridgedDeclObj BridgedDeclObj::getParent() const {
  return {unbridged()->getDeclContext()->getAsDecl()};
}

BridgedNullableDeclContext BridgedDeclObj::getDeclContext() const {
  return {unbridged()->getDeclContext()};
}

BridgedDeclContext BridgedDeclObj::asGenericContext() const {
  return {static_cast<swift::DeclContext *>(getAs<swift::GenericContext>())};
}

BridgedDeclContext BridgedDeclObj::asTopLevelCodeDecl() const {
  return {static_cast<swift::DeclContext *>(getAs<swift::TopLevelCodeDecl>())};
}

BridgedDeclContext BridgedDeclObj::asModuleDecl() const {
  return {static_cast<swift::DeclContext *>(getAs<swift::ModuleDecl>())};
}

void BridgedDeclObj::setImplicit() const {
  unbridged()->setImplicit();
}

BridgedStringRef BridgedDeclObj::Type_getName() const {
  return getAs<swift::TypeDecl>()->getName().str();
}

BridgedStringRef BridgedDeclObj::Value_getUserFacingName() const {
  return getAs<swift::ValueDecl>()->getBaseName().userFacingName();
}

swift::SourceLoc BridgedDeclObj::Value_getNameLoc() const {
  return getAs<swift::ValueDecl>()->getNameLoc();
}

swift::Identifier BridgedDeclObj::Value_getBaseIdentifier() const {
  return getAs<swift::ValueDecl>()->getBaseIdentifier();
}

bool BridgedDeclObj::hasClangNode() const {
  return unbridged()->hasClangNode();
}

bool BridgedDeclObj::Value_isObjC() const {
  return getAs<swift::ValueDecl>()->isObjC();
}

bool BridgedDeclObj::AbstractStorage_isConst() const {
  return getAs<swift::AbstractStorageDecl>()->isConstValue();
}

bool BridgedDeclObj::Var_isLet() const {
  return getAs<swift::VarDecl>()->isLet();
}

bool BridgedDeclObj::Var_hasInitialValue() const {
  return getAs<swift::VarDecl>()->getParentExecutableInitializer() != nullptr;
}

void BridgedDeclObj::Var_emitLetToVarNoteIfSimple() const {
  getAs<swift::VarDecl>()->emitLetToVarNoteIfSimple(nullptr);
}

bool BridgedDeclObj::GenericType_isGenericAtAnyLevel() const {
  return getAs<swift::GenericTypeDecl>()->isGenericContext();
}

bool BridgedDeclObj::NominalType_isGlobalActor() const {
  return getAs<swift::NominalTypeDecl>()->isGlobalActor();
}

bool BridgedDeclObj::NominalType_hasNonUniqueDefinition() const {
  return getAs<swift::NominalTypeDecl>()->hasNonUniqueDefinition();
}

OptionalBridgedDeclObj BridgedDeclObj::NominalType_getValueTypeDestructor() const {
  return {getAs<swift::NominalTypeDecl>()->getValueTypeDestructor()};
}

SwiftInt BridgedDeclObj::NominalType_getNumStoredProperties() const {
  return (SwiftInt)getAs<swift::NominalTypeDecl>()->getStoredProperties().size();
}

BridgedDeclObj BridgedDeclObj::NominalType_getStoredProperty(SwiftInt index) const {
  return {getAs<swift::NominalTypeDecl>()->getStoredProperties()[index]};
}

BridgedASTType BridgedDeclObj::Enum_getRawType() const {
  swift::Type rawTy = getAs<swift::EnumDecl>()->getRawType();
  if (rawTy)
    return {rawTy.getPointer()};
  return {nullptr};
}

bool BridgedDeclObj::Enum_hasCasesUnavailableDuringLowering() const {
  return getAs<swift::EnumDecl>()->hasCasesUnavailableDuringLowering();
}

bool BridgedDeclObj::Struct_hasUnreferenceableStorage() const {
  return getAs<swift::StructDecl>()->hasUnreferenceableStorage();
}

BridgedASTType BridgedDeclObj::Class_getSuperclass() const {
  return {getAs<swift::ClassDecl>()->getSuperclass().getPointer()};
}

OptionalBridgedDeclObj BridgedDeclObj::Class_getSuperclassDecl() const {
  return {getAs<swift::ClassDecl>()->getSuperclassDecl()};
}

BridgedDeclObj BridgedDeclObj::Class_getDestructor() const {
  return {getAs<swift::ClassDecl>()->getDestructor()};
}

BridgedDeclObj BridgedDeclObj::Accessor_getStorage() const {
  return {getAs<swift::AccessorDecl>()->getStorage()};
}

bool BridgedDeclObj::Class_isForeign() const {
  return getAs<swift::ClassDecl>()->isForeign();
}

bool BridgedDeclObj::ProtocolDecl_requiresClass() const {
  return getAs<swift::ProtocolDecl>()->requiresClass();
}

bool BridgedDeclObj::ProtocolDecl_isMarkerProtocol() const {
  return getAs<swift::ProtocolDecl>()->isMarkerProtocol();
}

bool BridgedDeclObj::ProtocolDecl_isEligibleForFastCasting() const {
  return getAs<swift::ProtocolDecl>()->isEligibleForFastCasting();
}

OptionalBridgedDeclObj BridgedDeclObj::ProtocolDecl_getSuperClassDecl() const {
  return {getAs<swift::ProtocolDecl>()->getSuperclassDecl()};
}

SwiftInt BridgedDeclObj::ProtocolDecl_getNumInheritedProtocols() const {
  auto *protocolDecl = getAs<swift::ProtocolDecl>();
  return (SwiftInt)protocolDecl->getAllInheritedProtocols().size();
}

BridgedDeclObj BridgedDeclObj::ProtocolDecl_getInheritedProtocols(SwiftInt index) const {
  auto *protocolDecl = getAs<swift::ProtocolDecl>();
  return {protocolDecl->getAllInheritedProtocols()[index]};
}

bool BridgedDeclObj::AbstractFunction_isOverridden() const {
  return getAs<swift::AbstractFunctionDecl>()->isOverridden();
}

bool BridgedDeclObj::AbstractFunction_isDistributedWitnessWithAdHocSerializationRequirement() const {
  return getAs<swift::AbstractFunctionDecl>()
      ->isDistributedWitnessWithAdHocSerializationRequirement();
}

BridgedParameterList BridgedDeclObj::AbstractFunction_getParameterList() const {
  return getAs<swift::AbstractFunctionDecl>()->getParameters();
}

bool BridgedDeclObj::Constructor_isInheritable() const {
  return getAs<swift::ConstructorDecl>()->isInheritable();
}

bool BridgedDeclObj::Constructor_isFailable() const {
  return getAs<swift::ConstructorDecl>()->isFailable();
}

bool BridgedDeclObj::Destructor_isIsolated() const {
  auto dd = getAs<swift::DestructorDecl>();
  auto ai = swift::getActorIsolation(dd);
  return ai.isActorIsolated();
}

bool BridgedDeclObj::EnumElementDecl_hasAssociatedValues() const {
  return getAs<swift::EnumElementDecl>()->hasAssociatedValues();
}

BridgedParameterList BridgedDeclObj::EnumElementDecl_getParameterList() const {
  return getAs<swift::EnumElementDecl>()->getParameterList();
}

BridgedStringRef BridgedDeclObj::EnumElementDecl_getNameStr() const {
  return getAs<swift::EnumElementDecl>()->getNameStr();
}

BridgedASTType BridgedDeclObj::NominalType_getDeclaredInterfaceType() const {
  return {
      getAs<swift::NominalTypeDecl>()->getDeclaredInterfaceType().getPointer()};
}

BridgedASTType BridgedDeclObj::NominalType_getSelfInterfaceType() const {
  return { getAs<swift::NominalTypeDecl>()->getSelfInterfaceType().getPointer()};
}

void BridgedDeclObj::NominalType_getAllProtocols(
        void * _Nonnull resultArray,
        void (* _Nonnull appendFn)(void * _Nonnull resultArray, BridgedDeclObj protocol)) const {
  auto allProtocols = getAs<swift::NominalTypeDecl>()->getAllProtocols(/*sorted=*/ false);
  for (auto *protoDecl : allProtocols) {
    appendFn(resultArray, {protoDecl});
  }
}

void BridgedDeclObj::GenericContext_setGenericSignature(BridgedGenericSignature genericSignature) const {
  getAs<swift::GenericContext>()->setGenericSignature(genericSignature.unbridged());
}

void BridgedDeclObj::ValueDecl_setAccess(swift::AccessLevel accessLevel) const {
  getAs<swift::ValueDecl>()->setAccess(accessLevel);
}

bool BridgedDeclObj::ValueDecl_hasOpenAccess(BridgedDeclContext useDC) const {
  return getAs<swift::ValueDecl>()->hasOpenAccess(useDC.unbridged());
}

bool BridgedDeclObj::ValueDecl_hasOpenAccess() const {
  return getAs<swift::ValueDecl>()->hasOpenAccess(/*useDC=*/ nullptr);
}

void BridgedDeclObj::NominalTypeDecl_addMember(BridgedDeclObj member) const {
  getAs<swift::NominalTypeDecl>()->addMember(member.unbridged());
}

//===----------------------------------------------------------------------===//
// MARK: BridgedASTNode
//===----------------------------------------------------------------------===//

BridgedASTNode::BridgedASTNode(void *_Nonnull pointer, BridgedASTNodeKind kind)
    : opaque(intptr_t(pointer) | kind) {
  assert(getPointer() == pointer && getKind() == kind);
}

BridgedExpr BridgedASTNode::castToExpr() const {
  assert(getKind() == BridgedASTNodeKindExpr);
  return static_cast<swift::Expr *>(getPointer());
}
BridgedStmt BridgedASTNode::castToStmt() const {
  assert(getKind() == BridgedASTNodeKindStmt);
  return static_cast<swift::Stmt *>(getPointer());
}
BridgedDecl BridgedASTNode::castToDecl() const {
  assert(getKind() == BridgedASTNodeKindDecl);
  return static_cast<swift::Decl *>(getPointer());
}

swift::ASTNode BridgedASTNode::unbridged() const {
  switch (getKind()) {
  case BridgedASTNodeKindExpr:
    return castToExpr().unbridged();
  case BridgedASTNodeKindStmt:
    return castToStmt().unbridged();
  case BridgedASTNodeKindDecl:
    return castToDecl().unbridged();
  }
  llvm_unreachable("covered switch");
}

//===----------------------------------------------------------------------===//
// MARK: Diagnostic Engine
//===----------------------------------------------------------------------===//

BridgedDiagnosticArgument::BridgedDiagnosticArgument(const swift::DiagnosticArgument &arg) {
  *reinterpret_cast<swift::DiagnosticArgument *>(&storage) = arg;
}

const swift::DiagnosticArgument &BridgedDiagnosticArgument::unbridged() const {
  return *reinterpret_cast<const swift::DiagnosticArgument *>(&storage);
}

BridgedDiagnosticArgument BridgedDeclObj::Value_asDiagnosticArgument() const {
  return swift::DiagnosticArgument(getAs<swift::ValueDecl>()->getName());
}

//===----------------------------------------------------------------------===//
// MARK: BridgedDeclAttributes
//===----------------------------------------------------------------------===//

BridgedDeclAttributes::BridgedDeclAttributes(swift::DeclAttributes attrs)
    : chain(attrs.getRawAttributeChain()) {}

swift::DeclAttributes BridgedDeclAttributes::unbridged() const {
  swift::DeclAttributes attrs;
  attrs.setRawAttributeChain(chain.unbridged());
  return attrs;
}

//===----------------------------------------------------------------------===//
// MARK: AvailabilityDomainOrIdentifier
//===----------------------------------------------------------------------===//

BridgedAvailabilityDomainOrIdentifier::BridgedAvailabilityDomainOrIdentifier(
    swift::AvailabilityDomainOrIdentifier domainOrIdentifier)
    : opaque(domainOrIdentifier.getOpaqueValue()) {}

swift::AvailabilityDomainOrIdentifier
BridgedAvailabilityDomainOrIdentifier::unbridged() const {
  return swift::AvailabilityDomainOrIdentifier::fromOpaque(opaque);
}

bool BridgedAvailabilityDomainOrIdentifier_isDomain(
    BridgedAvailabilityDomainOrIdentifier cVal) {
  return cVal.unbridged().isDomain();
}

swift::Identifier BridgedAvailabilityDomainOrIdentifier_getAsIdentifier(
    BridgedAvailabilityDomainOrIdentifier cVal) {
  if (auto ident = cVal.unbridged().getAsIdentifier())
    return *ident;
  return swift::Identifier();
}

//===----------------------------------------------------------------------===//
// MARK: BridgedParamDecl
//===----------------------------------------------------------------------===//

swift::ParamSpecifier unbridge(BridgedParamSpecifier specifier) {
  switch (specifier) {
#define CASE(ID)                                                               \
  case BridgedParamSpecifier##ID:                                              \
    return swift::ParamSpecifier::ID;
    CASE(Default)
    CASE(InOut)
    CASE(Borrowing)
    CASE(Consuming)
    CASE(LegacyShared)
    CASE(LegacyOwned)
    CASE(ImplicitlyCopyableConsuming)
#undef CASE
  }
  llvm_unreachable("covered switch");
}

BridgedParamDecl BridgedParamDecl_cloneWithoutType(BridgedParamDecl cDecl) {
  return swift::ParamDecl::cloneWithoutType(cDecl.unbridged()->getASTContext(),
                                            cDecl.unbridged());
}

void BridgedParamDecl_setTypeRepr(BridgedParamDecl cDecl,
                                  BridgedTypeRepr cType) {
  cDecl.unbridged()->setTypeRepr(cType.unbridged());
}

void BridgedParamDecl_setInterfaceType(BridgedParamDecl cDecl,
                                       BridgedASTType cType) {
  cDecl.unbridged()->setInterfaceType(cType.unbridged());
}

void BridgedParamDecl_setSpecifier(BridgedParamDecl cDecl,
                                   BridgedParamSpecifier cSpecifier) {
  cDecl.unbridged()->setSpecifier(unbridge(cSpecifier));
}

void BridgedParamDecl_setImplicit(BridgedParamDecl cDecl) {
  cDecl.unbridged()->setImplicit();
}

bool BridgedParamDecl_hasName(BridgedParamDecl cDecl) {
  return cDecl.unbridged()->hasName();
}

BridgedStringRef BridgedParamDecl_getNameStr(BridgedParamDecl cDecl) {
  return cDecl.unbridged()->getNameStr();
}

//===----------------------------------------------------------------------===//
// MARK: BridgedSubscriptDecl
//===----------------------------------------------------------------------===//

BridgedAbstractStorageDecl
BridgedSubscriptDecl_asAbstractStorageDecl(BridgedSubscriptDecl decl) {
  return decl.unbridged();
}

//===----------------------------------------------------------------------===//
// MARK: BridgedVarDecl
//===----------------------------------------------------------------------===//

BridgedAbstractStorageDecl
BridgedVarDecl_asAbstractStorageDecl(BridgedVarDecl decl) {
  return decl.unbridged();
}

//===----------------------------------------------------------------------===//
// MARK: BridgedCallArgument
//===----------------------------------------------------------------------===//

swift::Argument BridgedCallArgument::unbridged() const {
  return swift::Argument(labelLoc, label, argExpr.unbridged());
}

//===----------------------------------------------------------------------===//
// MARK: BridgedLabeledStmtInfo
//===----------------------------------------------------------------------===//

swift::LabeledStmtInfo BridgedLabeledStmtInfo::unbridged() const {
  return {Name, Loc};
}

//===----------------------------------------------------------------------===//
// MARK: BridgedASTType
//===----------------------------------------------------------------------===//

swift::Type BridgedASTType::unbridged() const {
  return type;
}

BridgedCanType BridgedASTType::getCanonicalType() const {
  return unbridged()->getCanonicalType();
}

BridgedDiagnosticArgument BridgedASTType::asDiagnosticArgument() const {
  return swift::DiagnosticArgument(unbridged());
}

bool BridgedASTType::hasArchetype() const {
  return unbridged()->hasArchetype();
}

bool BridgedASTType::isLegalFormalType() const {
  return unbridged()->isLegalFormalType();
}

bool BridgedASTType::isGenericAtAnyLevel() const {
  return unbridged()->isSpecialized();
}


bool BridgedASTType::hasTypeParameter() const {
  return unbridged()->hasTypeParameter();
}

bool BridgedASTType::hasLocalArchetype() const {
  return unbridged()->hasLocalArchetype();
}

bool BridgedASTType::hasOpaqueArchetype() const {
  return unbridged()->hasOpaqueArchetype();
}

bool BridgedASTType::hasExistentialArchetype() const {
  return unbridged()->hasOpenedExistential();
}

bool BridgedASTType::hasPrimaryArchetype() const {
  return unbridged()->hasPrimaryArchetype();
}

bool BridgedASTType::hasDynamicSelf() const {
  return unbridged()->hasDynamicSelfType();
}

bool BridgedASTType::isArchetype() const {
  return unbridged()->is<swift::ArchetypeType>();
}

bool BridgedASTType::archetypeRequiresClass() const {
  return unbridged()->castTo<swift::ArchetypeType>()->requiresClass();
}

bool BridgedASTType::isExistentialArchetype() const {
  return unbridged()->is<swift::ExistentialArchetypeType>();
}

bool BridgedASTType::isExistentialArchetypeWithError() const {
  return unbridged()->isOpenedExistentialWithError();
}

bool BridgedASTType::isExistential() const {
  return unbridged()->is<swift::ExistentialType>();
}

bool BridgedASTType::isDynamicSelf() const {
  return unbridged()->is<swift::DynamicSelfType>();
}

bool BridgedASTType::isClassExistential() const {
  return unbridged()->isClassExistentialType();
}

bool BridgedASTType::isGenericTypeParam() const {
  return unbridged()->is<swift::GenericTypeParamType>();
}

bool BridgedASTType::isEscapable() const {
  return unbridged()->isEscapable();
}

bool BridgedASTType::isNoEscape() const {
  return unbridged()->isNoEscape();
}

bool BridgedASTType::isInteger() const {
  return unbridged()->is<swift::IntegerType>();
}

bool BridgedASTType::isMetatypeType() const {
  return unbridged()->is<swift::MetatypeType>();
}

bool BridgedASTType::isExistentialMetatypeType() const {
  return unbridged()->is<swift::ExistentialMetatypeType>();
}

bool BridgedASTType::isTuple() const {
  return unbridged()->is<swift::TupleType>();
}

bool BridgedASTType::isFunction() const {
  return unbridged()->is<swift::FunctionType>();
}

bool BridgedASTType::isLoweredFunction() const {
  return unbridged()->is<swift::SILFunctionType>();
}

bool BridgedASTType::isNoEscapeFunction() const {
  if (auto *fTy = unbridged()->getAs<swift::SILFunctionType>()) {
    return fTy->isNoEscape();
  }
  return false;
}

bool BridgedASTType::isThickFunction() const {
  if (auto *fTy = unbridged()->getAs<swift::SILFunctionType>()) {
    return fTy->getRepresentation() == swift::SILFunctionType::Representation::Thick;
  }
  return false;
}

bool BridgedASTType::isAsyncFunction() const {
  if (auto *fTy = unbridged()->getAs<swift::SILFunctionType>()) {
    return fTy->isAsync();
  }
  return false;
}

bool BridgedASTType::isCalleeConsumedFunction() const {
  auto *funcTy = unbridged()->castTo<swift::SILFunctionType>();
  return funcTy->isCalleeConsumed() && !funcTy->isNoEscape();
}

bool BridgedASTType::isBuiltinInteger() const {
  return unbridged()->is<swift::BuiltinIntegerType>();
}

bool BridgedASTType::isBuiltinFloat() const {
  return unbridged()->is<swift::BuiltinFloatType>();
}

bool BridgedASTType::isBuiltinVector() const {
  return unbridged()->is<swift::BuiltinVectorType>();
}

bool BridgedASTType::isBuiltinFixedArray() const {
  return unbridged()->is<swift::BuiltinFixedArrayType>();
}

bool BridgedASTType::isBuiltinBridgeObject() const {
  return unbridged()->is<swift::BuiltinBridgeObjectType>();
}

bool BridgedASTType::isBox() const {
  return unbridged()->is<swift::SILBoxType>();
}

bool BridgedASTType::isPack() const {
  return unbridged()->is<swift::PackType>();
}

bool BridgedASTType::isPackExpansion() const {
  return unbridged()->is<swift::PackExpansionType>();
}

bool BridgedASTType::isSILPack() const {
  return unbridged()->is<swift::SILPackType>();
}

BridgedASTType BridgedASTType::getBuiltinVectorElementType() const {
  return {unbridged()->castTo<swift::BuiltinVectorType>()->getElementType().getPointer()};
}

BridgedCanType BridgedASTType::getBuiltinFixedArrayElementType() const {
  return unbridged()->castTo<swift::BuiltinFixedArrayType>()->getElementType();
}

BridgedCanType BridgedASTType::getBuiltinFixedArraySizeType() const {
  return unbridged()->castTo<swift::BuiltinFixedArrayType>()->getSize();
}

BridgedASTType BridgedASTType::getOptionalType() const {
  return {swift::OptionalType::get(unbridged())};
}

bool BridgedASTType::isBuiltinFixedWidthInteger(SwiftInt width) const {
  if (auto *intTy = unbridged()->getAs<swift::BuiltinIntegerType>())
    return intTy->isFixedWidth((unsigned)width);
  return false;
}

bool BridgedASTType::isOptional() const {
  return unbridged()->getCanonicalType()->isOptional();
}

bool BridgedASTType::isStructurallyUninhabited() const {
  return unbridged()->isStructurallyUninhabited();
}

bool BridgedASTType::isUnownedStorageType() const {
  return unbridged()->is<swift::UnownedStorageType>();
}

bool BridgedASTType::isReferenceStorageType() const {
  return unbridged()->is<swift::ReferenceStorageType>();
}

bool BridgedASTType::isBuiltinType() const {
  return unbridged()->isBuiltinType();
}

BridgedASTType BridgedASTType::getAnyPointerElementType() const {
  return {unbridged()->getCanonicalType()->getAnyPointerElementType().getPointer()};
}

bool BridgedASTType::isUnsafeBufferPointerType() const {
  return unbridged()->isUnsafeBufferPointer();
}

bool BridgedASTType::isUnsafeMutableBufferPointerType() const {
  return unbridged()->isUnsafeMutableBufferPointer();
}

bool BridgedASTType::isUnsafeRawBufferPointerType() const {
  return unbridged()->isUnsafeRawBufferPointer();
}

bool BridgedASTType::isUnsafeMutableRawBufferPointerType() const {
  return unbridged()->isUnsafeMutableRawBufferPointer();
}

OptionalBridgedDeclObj BridgedASTType::getNominalDecl() const {
  return {unbridged()->getNominalDecl()};
}

BridgedASTType::TraitResult BridgedASTType::canBeClass() const {
  return (TraitResult)unbridged()->canBeClass();
}

OptionalBridgedDeclObj BridgedASTType::getAnyNominal() const {
  return {unbridged()->getAnyNominal()};
}

BridgedASTType BridgedASTType::getInstanceTypeOfMetatype() const {
  return {unbridged()->getAs<swift::AnyMetatypeType>()->getInstanceType().getPointer()};
}

BridgedASTType BridgedASTType::getStaticTypeOfDynamicSelf() const {
  return {unbridged()->getAs<swift::DynamicSelfType>()->getSelfType().getPointer()};
}

BridgedASTType BridgedASTType::getInterfaceTypeOfArchetype() const {
  return {unbridged()->getAs<swift::ArchetypeType>()->getInterfaceType().getPointer()};
}

BridgedASTType BridgedASTType::getSuperClassType() const {
  return {unbridged()->getSuperclass().getPointer()};
}

BridgedASTType::MetatypeRepresentation BridgedASTType::getRepresentationOfMetatype() const {
  return MetatypeRepresentation(unbridged()->getAs<swift::AnyMetatypeType>()->getRepresentation());
}

BridgedOptionalInt BridgedASTType::getValueOfIntegerType() const {
  if (auto *intType = unbridged()->getAs<swift::IntegerType>())
    return getFromAPInt(intType->getValue());
  return BridgedOptionalInt();
}

BridgedSubstitutionMap BridgedASTType::getContextSubstitutionMap() const {
  return unbridged()->getContextSubstitutionMap();
}

BridgedGenericSignature BridgedASTType::getInvocationGenericSignatureOfFunctionType() const {
  return {unbridged()->castTo<swift::SILFunctionType>()->getInvocationGenericSignature().getPointer()};
}

BridgedASTType::FunctionTypeRepresentation BridgedASTType::getFunctionTypeRepresentation() const {
  static_assert((int)FunctionTypeRepresentation::Thick == (int)swift::SILFunctionTypeRepresentation::Thick);
  static_assert((int)FunctionTypeRepresentation::Block == (int)swift::SILFunctionTypeRepresentation::Block);
  static_assert((int)FunctionTypeRepresentation::Thin == (int)swift::SILFunctionTypeRepresentation::Thin);
  static_assert((int)FunctionTypeRepresentation::CFunctionPointer == (int)swift::SILFunctionTypeRepresentation::CFunctionPointer);
  static_assert((int)FunctionTypeRepresentation::Method == (int)swift::SILFunctionTypeRepresentation::Method);
  static_assert((int)FunctionTypeRepresentation::ObjCMethod == (int)swift::SILFunctionTypeRepresentation::ObjCMethod);
  static_assert((int)FunctionTypeRepresentation::WitnessMethod == (int)swift::SILFunctionTypeRepresentation::WitnessMethod);
  static_assert((int)FunctionTypeRepresentation::Closure == (int)swift::SILFunctionTypeRepresentation::Closure);
  static_assert((int)FunctionTypeRepresentation::CXXMethod == (int)swift::SILFunctionTypeRepresentation::CXXMethod);
  static_assert((int)FunctionTypeRepresentation::KeyPathAccessorGetter == (int)swift::SILFunctionTypeRepresentation::KeyPathAccessorGetter);
  static_assert((int)FunctionTypeRepresentation::KeyPathAccessorSetter == (int)swift::SILFunctionTypeRepresentation::KeyPathAccessorSetter);
  static_assert((int)FunctionTypeRepresentation::KeyPathAccessorEquals == (int)swift::SILFunctionTypeRepresentation::KeyPathAccessorEquals);
  static_assert((int)FunctionTypeRepresentation::KeyPathAccessorHash == (int)swift::SILFunctionTypeRepresentation::KeyPathAccessorHash);
  static_assert((int)FunctionTypeRepresentation::COMMethod ==
                (int)swift::SILFunctionTypeRepresentation::COMMethod);

  auto fnType = unbridged()->castTo<swift::SILFunctionType>();
  return (FunctionTypeRepresentation)(fnType->getRepresentation());
}

BridgedASTType BridgedASTType::subst(BridgedSubstitutionMap substMap) const {
  return {unbridged().subst(substMap.unbridged()).getPointer()};
}

BridgedConformance BridgedASTType::checkConformance(BridgedDeclObj proto) const {
  return swift::checkConformance(unbridged(), proto.getAs<swift::ProtocolDecl>(), /*allowMissing=*/ false);
}

bool BridgedASTType::containsSILPackExpansionType() const {
  return unbridged()->castTo<swift::SILPackType>()->containsPackExpansionType();
}

bool BridgedASTType::isSILPackElementAddress() const {
  return unbridged()->castTo<swift::SILPackType>()->isElementAddress();
}

BridgedASTType BridgedASTType::mapOutOfEnvironment() const {
  return {unbridged()->mapTypeOutOfEnvironment().getPointer()};
}

BridgedCanType
BridgedASTType::getReducedType(BridgedGenericSignature sig) const {
  return {unbridged()->getReducedType(sig.unbridged())};
}

swift::Identifier BridgedASTType::GenericTypeParam_getName() const {
  return llvm::cast<swift::GenericTypeParamType>(type)->getName();
}

SwiftInt BridgedASTType::GenericTypeParam_getDepth() const {
  return llvm::cast<swift::GenericTypeParamType>(type)->getDepth();
}

SwiftInt BridgedASTType::GenericTypeParam_getIndex() const {
  return llvm::cast<swift::GenericTypeParamType>(type)->getIndex();
}

swift::GenericTypeParamKind
BridgedASTType::GenericTypeParam_getParamKind() const {
  return llvm::cast<swift::GenericTypeParamType>(type)->getParamKind();
}

bool BridgedASTType::Tuple_containsPackExpansionType() const {
  return llvm::cast<swift::TupleType>(type)->containsPackExpansionType();
}

BridgedASTTypeArray BridgedASTType::NominalType_getGenericArgs() const {
  return {llvm::cast<swift::NominalType>(type)->getGenericArgs()};
}

BridgedASTTypeArray BridgedASTType::PackType_getElementTypes() const {
  return {llvm::cast<swift::PackType>(type)->getElementTypes()};
}

BridgedASTType BridgedASTType::getTypeOfMember(BridgedDeclObj varDecl) const {
  return {unbridged()->getTypeOfMember(varDecl.getAs<swift::VarDecl>()).getPointer()};
}

static_assert((int)BridgedASTType::TraitResult::IsNot == (int)swift::TypeTraitResult::IsNot);
static_assert((int)BridgedASTType::TraitResult::CanBe == (int)swift::TypeTraitResult::CanBe);
static_assert((int)BridgedASTType::TraitResult::Is == (int)swift::TypeTraitResult::Is);

static_assert((int)BridgedASTType::MetatypeRepresentation::Thin == (int)swift::MetatypeRepresentation::Thin);
static_assert((int)BridgedASTType::MetatypeRepresentation::Thick == (int)swift::MetatypeRepresentation::Thick);
static_assert((int)BridgedASTType::MetatypeRepresentation::ObjC == (int)swift::MetatypeRepresentation::ObjC);

//===----------------------------------------------------------------------===//
// MARK: BridgedCanType
//===----------------------------------------------------------------------===//

BridgedCanType::BridgedCanType() : type(nullptr) {
}

BridgedCanType::BridgedCanType(swift::CanType ty) : type(ty.getPointer()) {
}

swift::CanType BridgedCanType::unbridged() const {
  return swift::CanType(type);
}

BridgedASTType BridgedCanType::getRawType() const {
  return {type};
}

bool BridgedCanType::hasLocalArchetypeFromEnvironment(BridgedGenericEnvironment env) const {
  return unbridged()->hasLocalArchetypeFromEnvironment(env.unbridged());
}

BridgedCanGenericSignature
BridgedCanType::SILFunctionType_getSubstGenericSignature() const {
  return {swift::CanSILFunctionType(llvm::cast<swift::SILFunctionType>(type))
              ->getSubstGenericSignature()
              .getPointer()};
}

BridgedConformanceArray
BridgedCanType::collectExistentialConformances(BridgedCanType existential) const {
  return {swift::collectExistentialConformances(unbridged(),
                                                existential.unbridged(),
                                                /*allowMissing=*/ false)};
}

//===----------------------------------------------------------------------===//
// MARK: BridgedASTTypeArray
//===----------------------------------------------------------------------===//

BridgedASTType BridgedASTTypeArray::getAt(SwiftInt index) const {
  return {typeArray.unbridged<swift::Type>()[index].getPointer()};
}


//===----------------------------------------------------------------------===//
// MARK: BridgedConformance
//===----------------------------------------------------------------------===//

static_assert(sizeof(BridgedConformance) == sizeof(swift::ProtocolConformanceRef));

BridgedConformance::BridgedConformance(swift::ProtocolConformanceRef conformance)
    : opaqueValue(conformance.getOpaqueValue()) {}

swift::ProtocolConformanceRef BridgedConformance::unbridged() const {
  return swift::ProtocolConformanceRef::getFromOpaqueValue(opaqueValue);
}

bool BridgedConformance::isConcrete() const {
  return unbridged().isConcrete();
}

bool BridgedConformance::isValid() const {
  return !unbridged().isInvalid();
}

bool BridgedConformance::isSpecializedConformance() const {
  return swift::isa<swift::SpecializedProtocolConformance>(unbridged().getConcrete());
}

bool BridgedConformance::isInheritedConformance() const {
  return swift::isa<swift::InheritedProtocolConformance>(unbridged().getConcrete());
}

BridgedASTType BridgedConformance::getType() const {
  return {unbridged().getConcrete()->getType().getPointer()};
}

BridgedDeclObj BridgedConformance::getRequirement() const {
  return {unbridged().getProtocol()};
}

BridgedConformance BridgedConformance::getGenericConformance() const {
  auto *specPC = swift::cast<swift::SpecializedProtocolConformance>(unbridged().getConcrete());
  return {swift::ProtocolConformanceRef(specPC->getGenericConformance())};
}

BridgedConformance BridgedConformance::getCanonicalConformance() const {
  return {unbridged().getCanonicalConformanceRef()};
}

BridgedConformance BridgedConformance::getInheritedConformance() const {
  auto *inheritedConf = swift::cast<swift::InheritedProtocolConformance>(unbridged().getConcrete());
  return {swift::ProtocolConformanceRef(inheritedConf->getInheritedConformance())};
}

BridgedSubstitutionMap BridgedConformance::getSpecializedSubstitutions() const {
  auto *specPC = swift::cast<swift::SpecializedProtocolConformance>(unbridged().getConcrete());
  return {specPC->getSubstitutionMap()};
}

BridgedConformance BridgedConformance::getAssociatedConformance(BridgedASTType assocType, BridgedDeclObj proto) const {
  return {unbridged().getConcrete()->getAssociatedConformance(assocType.unbridged(),
                                                              proto.getAs<swift::ProtocolDecl>())};
}

BridgedConformance BridgedConformanceArray::getAt(SwiftInt index) const {
  return pcArray.unbridged<swift::ProtocolConformanceRef>()[index];
}

//===----------------------------------------------------------------------===//
// MARK: BridgedLayoutConstraint
//===----------------------------------------------------------------------===//

BridgedLayoutConstraint::BridgedLayoutConstraint()
    : raw(swift::LayoutConstraint().getPointer()) {}

BridgedLayoutConstraint::BridgedLayoutConstraint(
    swift::LayoutConstraint constraint)
    : raw(constraint.getPointer()) {}

swift::LayoutConstraint BridgedLayoutConstraint::unbridged() const {
  return raw;
}

bool BridgedLayoutConstraint::getIsNull() const { return unbridged().isNull(); }

bool BridgedLayoutConstraint::getIsKnownLayout() const {
  return unbridged()->isKnownLayout();
}

bool BridgedLayoutConstraint::getIsTrivial() const {
  return unbridged()->isTrivial();
}

//===----------------------------------------------------------------------===//
// MARK: Macros
//===----------------------------------------------------------------------===//

swift::MacroRole unbridge(BridgedMacroRole cRole) {
  switch (cRole) {
#define MACRO_ROLE(Name, Description)                                          \
  case BridgedMacroRole##Name:                                                 \
    return swift::MacroRole::Name;
#include "swift/Basic/MacroRoles.def"
  case BridgedMacroRoleNone:
    break;
  }
  llvm_unreachable("invalid macro role");
}

swift::MacroIntroducedDeclNameKind
unbridge(BridgedMacroIntroducedDeclNameKind kind) {
  switch (kind) {
#define CASE(ID)                                                               \
  case BridgedMacroIntroducedDeclNameKind##ID:                                 \
    return swift::MacroIntroducedDeclNameKind::ID;
    CASE(Named)
    CASE(Overloaded)
    CASE(Prefixed)
    CASE(Suffixed)
    CASE(Arbitrary)
#undef CASE
  }
  llvm_unreachable("covered switch");
}

bool BridgedMacroRole_isAttached(BridgedMacroRole role) {
  return isAttachedMacro(unbridge(role));
}

swift::MacroIntroducedDeclName
BridgedMacroIntroducedDeclName::unbridged() const {
  return swift::MacroIntroducedDeclName(unbridge(kind),
                                        name.unbridged().getFullName());
}

//===----------------------------------------------------------------------===//
// MARK: BridgedSubstitutionMap
//===----------------------------------------------------------------------===//

BridgedSubstitutionMap::BridgedSubstitutionMap(swift::SubstitutionMap map) {
  *reinterpret_cast<swift::SubstitutionMap *>(&storage) = map;
}

swift::SubstitutionMap BridgedSubstitutionMap::unbridged() const {
  return *reinterpret_cast<const swift::SubstitutionMap *>(&storage);
}

BridgedSubstitutionMap::BridgedSubstitutionMap()
  : BridgedSubstitutionMap(swift::SubstitutionMap()) {}

bool BridgedSubstitutionMap::isEmpty() const {
  return unbridged().empty();
}

bool BridgedSubstitutionMap::isEqualTo(BridgedSubstitutionMap rhs) const {
  return unbridged() == rhs.unbridged();
}

bool BridgedSubstitutionMap::isEffectivelyGeneric() const {
  return unbridged().isEffectivelyGeneric();
}

BridgedSubstitutionMap
BridgedSubstitutionMap::subst(BridgedSubstitutionMap subMap) const {
  return unbridged().subst(subMap.unbridged());
}

SwiftInt BridgedSubstitutionMap::getNumConformances() const {
  return (SwiftInt)unbridged().getConformances().size();
}

BridgedConformance BridgedSubstitutionMap::getConformance(SwiftInt index) const {
  return unbridged().getConformances()[index];
}

BridgedASTTypeArray BridgedSubstitutionMap::getReplacementTypes() const {
  return {unbridged().getReplacementTypes()};
}

//===----------------------------------------------------------------------===//
// MARK: BridgedGenericSignature
//===----------------------------------------------------------------------===//

swift::GenericSignature BridgedGenericSignature::unbridged() const {
  return swift::GenericSignature(impl);
}

BridgedASTTypeArray BridgedGenericSignature::getGenericParams() const {
  return {unbridged().getGenericParams()};
}

BridgedASTType BridgedGenericSignature::mapTypeIntoEnvironment(BridgedASTType type) const {
  return {unbridged().getGenericEnvironment()->mapTypeIntoEnvironment(type.unbridged()).getPointer()};
}

BridgedCanGenericSignature
BridgedGenericSignature::getCanonicalSignature() const {
  return BridgedCanGenericSignature{impl};
}

bool BridgedGenericSignature::isEffectivelyGeneric() const {
  return unbridged().isEffectivelyGeneric();
}

bool BridgedGenericSignature::canBeEmittedInEmbeddedSwift() const {
  return unbridged()->canBeEmittedInEmbeddedSwift();
}

swift::CanGenericSignature BridgedCanGenericSignature::unbridged() const {
  return swift::GenericSignature(impl).getCanonicalSignature();
}

BridgedGenericSignature
BridgedCanGenericSignature::getGenericSignature() const {
  return BridgedGenericSignature{impl};
}

//===----------------------------------------------------------------------===//
// MARK: BridgedGenericEnvironment
//===----------------------------------------------------------------------===//

swift::GenericEnvironment * _Nonnull BridgedGenericEnvironment::unbridged() const {
  return env;
}

BridgedGenericSignature BridgedGenericEnvironment::getGenericSignature() const {
  return {unbridged()->getGenericSignature().getPointer()};
}

//===----------------------------------------------------------------------===//
// MARK: BridgedFingerprint
//===----------------------------------------------------------------------===//

swift::Fingerprint BridgedFingerprint::unbridged() const {
  return swift::Fingerprint(swift::Fingerprint::Core{this->v1, this->v2});
}

//===----------------------------------------------------------------------===//
// MARK: BridgedIfConfigClauseRangeInfo
//===----------------------------------------------------------------------===//

swift::IfConfigClauseRangeInfo BridgedIfConfigClauseRangeInfo::unbridged() const {
  swift::IfConfigClauseRangeInfo::ClauseKind clauseKind;
  switch (kind) {
  case IfConfigActive:
    clauseKind = swift::IfConfigClauseRangeInfo::ActiveClause;
    break;

  case IfConfigInactive:
    clauseKind = swift::IfConfigClauseRangeInfo::InactiveClause;
    break;

  case IfConfigEnd:
    clauseKind = swift::IfConfigClauseRangeInfo::EndDirective;
    break;
  }

  return swift::IfConfigClauseRangeInfo(directiveLoc, bodyLoc, endLoc,
                                        clauseKind);
}

//===----------------------------------------------------------------------===//
// MARK: BridgedRegexLiteralPatternFeature
//===----------------------------------------------------------------------===//

BridgedRegexLiteralPatternFeatureKind::BridgedRegexLiteralPatternFeatureKind(
    SwiftInt rawValue)
    : RawValue(rawValue) {
  ASSERT(rawValue >= 0);
  ASSERT(rawValue == RawValue);
}

BridgedRegexLiteralPatternFeatureKind::BridgedRegexLiteralPatternFeatureKind(
    UnbridgedTy kind)
    : RawValue(kind.getRawValue()) {}

BridgedRegexLiteralPatternFeatureKind::UnbridgedTy
BridgedRegexLiteralPatternFeatureKind::unbridged() const {
  return UnbridgedTy(RawValue);
}

BridgedRegexLiteralPatternFeature::BridgedRegexLiteralPatternFeature(
    UnbridgedTy feature)
    : Range(feature.getRange()), Kind(feature.getKind()) {}

BridgedRegexLiteralPatternFeature::UnbridgedTy
BridgedRegexLiteralPatternFeature::unbridged() const {
  return UnbridgedTy(Kind.unbridged(), Range);
}

BridgedRegexLiteralPatternFeatures::UnbridgedTy
BridgedRegexLiteralPatternFeatures::unbridged() const {
  return UnbridgedTy(Data, Count);
}

//===----------------------------------------------------------------------===//
// MARK: BridgedStmtConditionElement
//===----------------------------------------------------------------------===//

BridgedStmtConditionElement::BridgedStmtConditionElement(swift::StmtConditionElement elem)
    : Raw(elem.getOpaqueValue()) {}

swift::StmtConditionElement BridgedStmtConditionElement::unbridged() const {
  return swift::StmtConditionElement::fromOpaqueValue(Raw);
}

//===----------------------------------------------------------------------===//
// MARK: BridgedCaptureListEntry
//===----------------------------------------------------------------------===//

BridgedCaptureListEntry::BridgedCaptureListEntry(swift::CaptureListEntry CLE)
    : PBD(CLE.PBD) {}

swift::CaptureListEntry BridgedCaptureListEntry::unbridged() const {
  return swift::CaptureListEntry(PBD);
}

BridgedVarDecl BridgedCaptureListEntry::getVarDecl() const {
  return unbridged().getVar();
}

//===----------------------------------------------------------------------===//
// MARK: NumberLiteralExpr
//===----------------------------------------------------------------------===//

void BridgedFloatLiteralExpr_setNegative(BridgedFloatLiteralExpr cExpr,
                                         swift::SourceLoc loc) {
  cExpr.unbridged()->setNegative(loc);
}

void BridgedIntegerLiteralExpr_setNegative(BridgedIntegerLiteralExpr cExpr,
                                           swift::SourceLoc loc) {
  cExpr.unbridged()->setNegative(loc);
}

//===----------------------------------------------------------------------===//
// MARK: BridgedTypeOrCustomAttr
//===----------------------------------------------------------------------===//

BridgedTypeOrCustomAttr::BridgedTypeOrCustomAttr(void *_Nonnull pointer,
                                                 Kind kind)
    : opaque(intptr_t(pointer) | kind) {
  assert(getPointer() == pointer && getKind() == kind);
}

BridgedTypeAttribute BridgedTypeOrCustomAttr::castToTypeAttr() const {
  assert(getKind() == Kind::TypeAttr);
  return static_cast<swift::TypeAttribute *>(getPointer());
}

BridgedCustomAttr BridgedTypeOrCustomAttr::castToCustomAttr() const {
  assert(getKind() == Kind::CustomAttr);
  return static_cast<swift::CustomAttr *>(getPointer());
}

SWIFT_END_NULLABILITY_ANNOTATIONS

#endif // SWIFT_AST_ASTBRIDGINGIMPL_H
