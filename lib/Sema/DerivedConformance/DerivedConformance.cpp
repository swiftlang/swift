//===--- DerivedConformance.cpp ---------------------------------*- C++ -*-===//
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

#include "DerivedConformance.h"
#include "CodeSynthesis.h"
#include "TypeCheckConcurrency.h"
#include "TypeChecker.h"
#include "swift/AST/ASTPrinter.h"
#include "swift/AST/AvailabilitySpec.h"
#include "swift/AST/ConformanceLookup.h"
#include "swift/AST/Decl.h"
#include "swift/AST/Expr.h"
#include "swift/AST/MacroDefinition.h"
#include "swift/AST/ParameterList.h"
#include "swift/AST/Pattern.h"
#include "swift/AST/ProtocolConformance.h"
#include "swift/AST/SourceFile.h"
#include "swift/AST/Stmt.h"
#include "swift/AST/SynthesizedDeclBuilder.h"
#include "swift/AST/TypeCheckRequests.h"
#include "swift/AST/Types.h"
#include "swift/Basic/Assertions.h"
#include "swift/Basic/Feature.h"
#include "swift/Basic/QuotedString.h"
#include "swift/ClangImporter/ClangModule.h"
#include "llvm/ADT/STLExtras.h"
#include "llvm/Support/ErrorHandling.h"
#include "llvm/Support/raw_ostream.h"

using namespace swift;

enum NonconformingMemberKind { AssociatedValue, StoredProperty };

DerivedConformance::DerivedConformance(
    const NormalProtocolConformance *conformance, NominalTypeDecl *nominal,
    ProtocolDecl *protocol)
    : Context(nominal->getASTContext()), Conformance(conformance),
      Nominal(nominal), Protocol(protocol) {
  auto *DC = Conformance->getDeclContext();
  ConformanceDecl = DC->getInnermostDeclarationDeclContext();
  assert(ConformanceDecl);
  assert(DC->getSelfNominalTypeDecl() == nominal);
}

DeclContext *DerivedConformance::getConformanceContext() const {
  return Conformance->getDeclContext();
}

ModuleDecl *DerivedConformance::getParentModule() const {
  return getConformanceContext()->getParentModule();
}

void DerivedConformance::addMembersToConformanceContext(
    ArrayRef<Decl *> children) {
  auto IDC = cast<IterableDeclContext>(ConformanceDecl);
  for (auto child : children)
    IDC->addMember(child);
}

void DerivedConformance::addMemberToConformanceContext(
    Decl *member, Decl *hint) {
  auto IDC = cast<IterableDeclContext>(ConformanceDecl);
  IDC->addMember(member, hint, /*insertAtHead=*/false);
}

void DerivedConformance::addMemberToConformanceContext(
    Decl *member, bool insertAtHead) {
  auto IDC = cast<IterableDeclContext>(ConformanceDecl);
  IDC->addMember(member, /*hint=*/nullptr, insertAtHead);
}

Type DerivedConformance::getProtocolType() const {
  return Protocol->getDeclaredInterfaceType();
}

bool DerivedConformance::derivesProtocolConformance(
      NormalProtocolConformance *Conformance) {
  auto *Protocol = Conformance->getProtocol();

  const auto derivableKind = Protocol->getKnownDerivableProtocolKind();
  if (!derivableKind)
    return false;

  // When the necessary requirements are met, the conformance to OptionSet
  // is serendipitously derived via memberwise initializer synthesis.
  if (*derivableKind == KnownDerivableProtocolKind::OptionSet) {
    return false;
  }

  auto *DC = Conformance->getDeclContext();
  auto *Nominal = DC->getSelfNominalTypeDecl();

  if (*derivableKind == KnownDerivableProtocolKind::Hashable) {
    // We can always complete a partial Hashable implementation, and we can
    // synthesize a full Hashable implementation for structs and enums with
    // Hashable components.
    return canDeriveHashable(Nominal);
  }

  if (*derivableKind == KnownDerivableProtocolKind::Actor)
    return canDeriveActor(DC, Nominal);

  if (*derivableKind == KnownDerivableProtocolKind::DistributedActor)
    return canDeriveDistributedActor(Nominal, DC);
  if (*derivableKind == KnownDerivableProtocolKind::DistributedActorSystem)
    return canDeriveDistributedActorSystem(Nominal, DC);

  if (*derivableKind == KnownDerivableProtocolKind::AdditiveArithmetic)
    return canDeriveAdditiveArithmetic(Nominal, DC);

  // Eagerly return true here. Actual synthesis conditions are checked in
  // `DerivedConformance::deriveDifferentiable`: they are complicated and depend
  // on the requirement being derived.
  if (*derivableKind == KnownDerivableProtocolKind::Differentiable)
    return true;

  if (*derivableKind == KnownDerivableProtocolKind::Encodable) {
    return canDeriveEncodable(Nominal);
  }

  if (*derivableKind == KnownDerivableProtocolKind::Decodable) {
    return canDeriveDecodable(Nominal);
  }

  if (auto *enumDecl = dyn_cast<EnumDecl>(Nominal)) {
    switch (*derivableKind) {
        // The presence of a raw type is an explicit declaration that
        // the compiler should derive a RawRepresentable conformance.
      case KnownDerivableProtocolKind::RawRepresentable:
        return canDeriveRawRepresentable(DC, Nominal);

        // Enums without associated values can implicitly derive Equatable
        // conformance.
      case KnownDerivableProtocolKind::Equatable:
        return canDeriveEquatable(DC, Nominal);

      case KnownDerivableProtocolKind::Comparable:
        return canDeriveComparable(DC, enumDecl);

        // "Simple" enums without availability attributes can explicitly derive
        // a CaseIterable conformance.
        //
        // FIXME: Lift the availability restriction.
      case KnownDerivableProtocolKind::CaseIterable:
        return !enumDecl->hasPotentiallyUnavailableCaseValue()
            && enumDecl->hasOnlyCasesWithoutAssociatedValues();

        // @objc enums can explicitly derive their _BridgedNSError conformance.
      case KnownDerivableProtocolKind::BridgedNSError:
        return enumDecl->isObjC() && enumDecl->hasCases()
            && enumDecl->hasOnlyCasesWithoutAssociatedValues();

        // Enums without associated values and enums with a raw type of String
        // or Int can explicitly derive CodingKey conformance.
      case KnownDerivableProtocolKind::CodingKey: {
        Type rawType = enumDecl->getRawType();
        if (rawType) {
          return rawType->isString() || rawType->isInt();
        }

        // hasOnlyCasesWithoutAssociatedValues will return true for empty enums;
        // empty enums are allowed to conform as well.
        return enumDecl->hasOnlyCasesWithoutAssociatedValues();
      }

      default:
        return false;
    }
  } else if (isa<StructDecl>(Nominal)) {
    switch (*derivableKind) {
    case KnownDerivableProtocolKind::Equatable:
      // Structs can explicitly derive Equatable conformance.
      return canDeriveEquatable(DC, Nominal);
    default:
      return false;
    }
  }
  return false;
}

SmallVector<VarDecl *, 3>
DerivedConformance::storedPropertiesNotConformingToProtocol(
    DeclContext *DC, StructDecl *theStruct, ProtocolDecl *protocol) {
  auto storedProperties = theStruct->getStoredProperties();
  SmallVector<VarDecl *, 3> nonconformingProperties;
  for (auto propertyDecl : storedProperties) {
    if (!propertyDecl->isUserAccessible())
      continue;

    auto type = propertyDecl->getValueInterfaceType();
    if (!type)
      nonconformingProperties.push_back(propertyDecl);

    if (!checkConformance(DC->mapTypeIntoEnvironment(type), protocol)) {
      nonconformingProperties.push_back(propertyDecl);
    }
  }
  return nonconformingProperties;
}

void DerivedConformance::tryDiagnoseFailedDerivation(DeclContext *DC,
                                                     NominalTypeDecl *nominal,
                                                     ProtocolDecl *protocol) {
  auto knownProtocol = protocol->getKnownProtocolKind();
  if (!knownProtocol)
    return;
  
  if (*knownProtocol == KnownProtocolKind::Equatable) {
    tryDiagnoseFailedEquatableDerivation(DC, nominal);
  }

  if (*knownProtocol == KnownProtocolKind::Hashable) {
    tryDiagnoseFailedHashableDerivation(DC, nominal);
  }

  if (*knownProtocol == KnownProtocolKind::Comparable) {
    tryDiagnoseFailedComparableDerivation(DC, nominal);
  }

  if (*knownProtocol == KnownProtocolKind::DistributedActor) {
    tryDiagnoseFailedDistributedActorDerivation(DC, nominal);
  }

  if (*knownProtocol == KnownProtocolKind::DistributedActorSystem) {
    tryDiagnoseFailedDistributedActorSystemDerivation(DC, nominal);
  }
}

void DerivedConformance::diagnoseAnyNonConformingMemberTypes(
    DeclContext *DC, NominalTypeDecl *nominal, ProtocolDecl *protocol) {
  ASTContext &ctx = DC->getASTContext();

  if (auto *enumDecl = dyn_cast<EnumDecl>(nominal)) {
    auto nonconformingAssociatedTypes =
        associatedValuesNotConformingToProtocol(DC, enumDecl, protocol);
    for (auto *typeToDiagnose : nonconformingAssociatedTypes) {
      SourceLoc reprLoc;
      if (auto *repr = typeToDiagnose->getTypeRepr())
        reprLoc = repr->getStartLoc();
      ctx.Diags.diagnose(
          reprLoc, diag::missing_member_type_conformance_prevents_synthesis,
          NonconformingMemberKind::AssociatedValue,
          typeToDiagnose->getInterfaceType(),
          protocol->getDeclaredInterfaceType(),
          nominal->getDeclaredInterfaceType());
    }
  }

  if (auto *structDecl = dyn_cast<StructDecl>(nominal)) {
    auto nonconformingStoredProperties =
        storedPropertiesNotConformingToProtocol(DC, structDecl, protocol);
    for (auto *propertyToDiagnose : nonconformingStoredProperties) {
      ctx.Diags.diagnose(
          propertyToDiagnose->getLoc(),
          diag::missing_member_type_conformance_prevents_synthesis,
          NonconformingMemberKind::StoredProperty,
          propertyToDiagnose->getInterfaceType(),
          protocol->getDeclaredInterfaceType(),
          nominal->getDeclaredInterfaceType());
    }
  }
}

void DerivedConformance::diagnoseIfSynthesisUnsupportedForDecl(
    NominalTypeDecl *nominal, ProtocolDecl *protocol) {
  auto shouldDiagnose = false;

  if (protocol->isSpecificProtocol(KnownProtocolKind::Equatable) ||
      protocol->isSpecificProtocol(KnownProtocolKind::Hashable)) {
    shouldDiagnose = isa<ClassDecl>(nominal);
  }

  if (protocol->isSpecificProtocol(KnownProtocolKind::Comparable)) {
    shouldDiagnose = !isa<EnumDecl>(nominal);
  }

  if (isa<BuiltinTupleDecl>(nominal))
    shouldDiagnose = false;

  if (shouldDiagnose) {
    auto &ctx = nominal->getASTContext();
    ctx.Diags.diagnose(nominal->getLoc(),
                       diag::automatic_protocol_synthesis_unsupported, protocol,
                       nominal);
  }
}

ValueDecl *DerivedConformance::getDerivableRequirement(NominalTypeDecl *nominal,
                                                       ValueDecl *requirement) {
  // Note: whenever you update this function, also update
  // deriveProtocolRequirement.
  ASTContext &ctx = nominal->getASTContext();
  const auto name = requirement->getName();

  // Local function that retrieves the requirement with the same name as
  // the provided requirement, but within the given known protocol.
  auto getRequirement = [&](KnownProtocolKind kind) -> ValueDecl * {
    // Dig out the protocol.
    auto proto = ctx.getProtocol(kind);
    if (!proto) return nullptr;

    auto conformance = lookupConformance(
        nominal->getDeclaredInterfaceType(), proto);
    if (conformance.isConcrete()) {
      // Check whether this nominal type derives conformances to the protocol.
      if (!DerivedConformance::derivesProtocolConformance(
            conformance.getConcrete()->getRootNormalConformance()))
        return nullptr;
    }

    // Retrieve the requirement.
    return proto->getSingleRequirement(name);
  };

  // Properties.
  if (isa<VarDecl>(requirement)) {
    // RawRepresentable.rawValue
    if (name.isSimpleName(ctx.Id_rawValue))
      return getRequirement(KnownProtocolKind::RawRepresentable);

    // Hashable.hashValue
    if (name.isSimpleName(ctx.Id_hashValue))
      return getRequirement(KnownProtocolKind::Hashable);

    // CaseIterable.allValues
    if (name.isSimpleName(ctx.Id_allCases))
      return getRequirement(KnownProtocolKind::CaseIterable);

    // _BridgedNSError._nsErrorDomain
    if (name.isSimpleName(ctx.Id_nsErrorDomain))
      return getRequirement(KnownProtocolKind::BridgedNSError);

    // CodingKey.stringValue
    if (name.isSimpleName(ctx.Id_stringValue))
      return getRequirement(KnownProtocolKind::CodingKey);

    // CodingKey.intValue
    if (name.isSimpleName(ctx.Id_intValue))
      return getRequirement(KnownProtocolKind::CodingKey);

    // AdditiveArithmetic.zero
    if (name.isSimpleName(ctx.Id_zero))
      return getRequirement(KnownProtocolKind::AdditiveArithmetic);

    // Actor.unownedExecutor
    if (name.isSimpleName(ctx.Id_unownedExecutor)) {
      if (nominal->isDistributedActor()) {
        return getRequirement(KnownProtocolKind::DistributedActor);
      } else {
        return getRequirement(KnownProtocolKind::Actor);
      }
    }

    return nullptr;
  }

  // Functions.
  if (auto func = dyn_cast<FuncDecl>(requirement)) {
    if (func->isOperator() && name.getBaseName() == "<")
      return getRequirement(KnownProtocolKind::Comparable);
    
    if (func->isOperator() && name.getBaseName() == "==")
      return getRequirement(KnownProtocolKind::Equatable);

    // AdditiveArithmetic.+
    // AdditiveArithmetic.-
    if (func->isOperator() && name.getArgumentNames().size() == 2 &&
        (name.getBaseName() == "+" || name.getBaseName() == "-")) {
      return getRequirement(KnownProtocolKind::AdditiveArithmetic);
    }

    // Differentiable.move(by:)
    if (name.isCompoundName() && name.getBaseName() == ctx.Id_move) {
      auto argumentNames = name.getArgumentNames();
      if (argumentNames.size() == 1 && argumentNames[0] == ctx.Id_by)
        return getRequirement(KnownProtocolKind::Differentiable);
    }

    // Encodable.encode(to: Encoder)
    if (name.isCompoundName() && name.getBaseName() == ctx.Id_encode) {
      auto argumentNames = name.getArgumentNames();
      if (argumentNames.size() == 1 && argumentNames[0] == ctx.Id_to)
        return getRequirement(KnownProtocolKind::Encodable);
    }

    // Hashable.hash(into: inout Hasher)
    if (name.isCompoundName() && name.getBaseName() == ctx.Id_hash) {
      auto argumentNames = name.getArgumentNames();
      if (argumentNames.size() == 1 && argumentNames[0] == ctx.Id_into)
        return getRequirement(KnownProtocolKind::Hashable);
    }

    // static DistributedActor.resolve(id:using:)
    if (name.isCompoundName() && name.getBaseName() == ctx.Id_resolve &&
        func->isStatic()) {
      auto argumentNames = name.getArgumentNames();
      if (argumentNames.size() == 2 &&
          argumentNames[0] == ctx.Id_id &&
          argumentNames[1] == ctx.Id_using) {
        return getRequirement(KnownProtocolKind::DistributedActor);
      }
    }

    // Embedded Swift only:
    // DistributedActor._executeDistributedTarget(target:invocationDecoder:resultHandler:)
    if (ctx.LangOpts.hasFeature(Feature::Embedded) &&
        name.isCompoundName() &&
        name.getBaseName() == ctx.Id_executeDistributedTarget) {
      auto argumentNames = name.getArgumentNames();
      if (argumentNames.size() == 3 &&
          argumentNames[0] == ctx.getIdentifier("target") &&
          argumentNames[1] == ctx.getIdentifier("invocationDecoder") &&
          argumentNames[2] == ctx.getIdentifier("resultHandler")) {
        return getRequirement(KnownProtocolKind::DistributedActor);
      }
    }

    // DistributedActor.actorSystem
    if (name.isCompoundName() &&
        name.getBaseName() == ctx.Id_invokeHandlerOnReturn)
      return getRequirement(KnownProtocolKind::DistributedActorSystem);

    return nullptr;
  }

  // Initializers.
  if (auto ctor = dyn_cast<ConstructorDecl>(requirement)) {
    auto argumentNames = name.getArgumentNames();
    if (argumentNames.size() == 1) {
      if (argumentNames[0] == ctx.Id_rawValue)
        return getRequirement(KnownProtocolKind::RawRepresentable);

      // CodingKey.init?(stringValue:), CodingKey.init?(intValue:)
      if (ctor->isFailable() &&
          !ctor->isImplicitlyUnwrappedOptional() &&
          (argumentNames[0] == ctx.Id_stringValue ||
           argumentNames[0] == ctx.Id_intValue))
        return getRequirement(KnownProtocolKind::CodingKey);

      // Decodable.init(from: Decoder)
      if (argumentNames[0] == ctx.Id_from)
        return getRequirement(KnownProtocolKind::Decodable);
    }

    return nullptr;
  }

  // Associated types.
  if (isa<AssociatedTypeDecl>(requirement)) {
    // RawRepresentable.RawValue
    if (name.isSimpleName(ctx.Id_RawValue))
      return getRequirement(KnownProtocolKind::RawRepresentable);

    // CaseIterable.AllCases
    if (name.isSimpleName(ctx.Id_AllCases))
      return getRequirement(KnownProtocolKind::CaseIterable);

    // Differentiable.TangentVector
    if (name.isSimpleName(ctx.Id_TangentVector))
      return getRequirement(KnownProtocolKind::Differentiable);

    return nullptr;
  }

  return nullptr;
}

DeclRefExpr *
DerivedConformance::createSelfDeclRef(AbstractFunctionDecl *fn) {
  ASTContext &C = fn->getASTContext();

  auto selfDecl = fn->getImplicitSelfDecl();
  return new (C) DeclRefExpr(selfDecl, DeclNameLoc(), /*implicit*/true);
}

CallExpr *
DerivedConformance::createBuiltinCall(ASTContext &ctx,
                                      BuiltinValueKind builtin,
                                      ArrayRef<Type> typeArgs,
                                      ArrayRef<Expr *> args) {
  auto name = ctx.getIdentifier(getBuiltinName(builtin));
  auto decl = getBuiltinValueDecl(ctx, name);
  assert(decl);

  ConcreteDeclRef declRef = decl;
  auto fnType = decl->getInterfaceType();
  if (auto genericFnType = fnType->getAs<GenericFunctionType>()) {
    auto generics = genericFnType->getGenericSignature();
    auto subs = SubstitutionMap::get(generics, typeArgs,
                                     LookUpConformanceInModule{});
    declRef = ConcreteDeclRef(decl, subs);
    fnType = genericFnType->substGenericArgs(subs);
  } else {
    assert(typeArgs.empty());
  }

  auto resultType = fnType->castTo<FunctionType>()->getResult();

  Expr *ref = new (ctx) DeclRefExpr(declRef, DeclNameLoc(),
                                    /*Implicit=*/true,
                                    AccessSemantics::Ordinary, fnType);
  auto *argList = ArgumentList::forImplicitUnlabeled(ctx, args);
  auto *call = CallExpr::createImplicit(ctx, ref, argList);
  call->setType(resultType);
  call->setThrows(nullptr);

  return call;
}

CallExpr *DerivedConformance::createDiagnoseUnavailableCodeReachedCallExpr(
    ASTContext &ctx) {
  FuncDecl *diagnoseDecl = ctx.getDiagnoseUnavailableCodeReached();
  assert(diagnoseDecl);
  auto diagnoseDeclRefExpr =
      new (ctx) DeclRefExpr(diagnoseDecl, DeclNameLoc(), true);
  diagnoseDeclRefExpr->setType(diagnoseDecl->getInterfaceType());
  auto argList = ArgumentList::createImplicit(ctx, {});
  auto callExpr = CallExpr::createImplicit(ctx, diagnoseDeclRefExpr, argList);
  callExpr->setType(ctx.getNeverType());
  callExpr->setThrows(nullptr);
  return callExpr;
}

AccessorDecl *
DerivedConformance::addGetterToReadOnlyDerivedProperty(VarDecl *property) {
  auto getter = declareDerivedPropertyGetter(property);

  property->setImplInfo(StorageImplInfo::getImmutableComputed());
  property->setAccessors(SourceLoc(), {getter}, SourceLoc());

  return getter;
}

AccessorDecl *
DerivedConformance::declareDerivedPropertyGetter(VarDecl *property) {
  auto &C = property->getASTContext();
  auto parentDC = property->getDeclContext();
  ParameterList *params = ParameterList::createEmpty(C);

  auto getterDecl = AccessorDecl::create(
      C,
      /*FuncLoc=*/SourceLoc(), /*AccessorKeywordLoc=*/SourceLoc(),
      AccessorKind::Get, property,
      /*Async=*/false, /*AsyncLoc=*/SourceLoc(),
      /*Throws=*/false, /*ThrowsLoc=*/SourceLoc(), /*ThrownType=*/TypeLoc(),
      params, property->getInterfaceType(), parentDC);
  getterDecl->setImplicit();
  getterDecl->setIsTransparent(false);
  getterDecl->copyFormalAccessFrom(property);

  return getterDecl;
}

static VarDecl::Introducer
mapIntroducer(DerivedConformance::SynthesizedIntroducer intro) {
  switch (intro) {
  case DerivedConformance::SynthesizedIntroducer::Let:
    return VarDecl::Introducer::Let;
  case DerivedConformance::SynthesizedIntroducer::Var:
    return VarDecl::Introducer::Var;
  }
  llvm_unreachable("Invalid synthesized introducer!");
}

std::pair<VarDecl *, PatternBindingDecl *>
DerivedConformance::declareDerivedProperty(SynthesizedIntroducer intro,
                                           Identifier name,
                                           Type propertyInterfaceType,
                                           bool isStatic, bool isFinal) {
  auto parentDC = getConformanceContext();

  VarDecl *propDecl = VarDeclBuilder(parentDC, name)
                          .introducer(mapIntroducer(intro))
                          .static_(isStatic)
                          .type(propertyInterfaceType);
  propDecl->copyFormalAccessFrom(Nominal, /*sourceIsParentContext*/ true);

  PatternBindingDecl *pbDecl = PatternBindingDeclBuilder(propDecl);
  return {propDecl, pbDecl};
}

bool DerivedConformance::checkAndDiagnoseDisallowedContext(
    ValueDecl *synthesizing) const {
  // In general, conformances can't be synthesized in extensions across files;
  // but we have to allow it as a special case for Equatable and Hashable on
  // enums with no associated values to preserve source compatibility.
  bool allowCrossfileExtensions = false;
  if (Protocol->isSpecificProtocol(KnownProtocolKind::Equatable) ||
      Protocol->isSpecificProtocol(KnownProtocolKind::Hashable)) {
    auto ED = dyn_cast<EnumDecl>(Nominal);
    allowCrossfileExtensions = ED && ED->hasOnlyCasesWithoutAssociatedValues();
  }

  if (!allowCrossfileExtensions &&
      Nominal->getModuleScopeContext() !=
          getConformanceContext()->getModuleScopeContext()) {
    ConformanceDecl->diagnose(diag::cannot_synthesize_in_crossfile_extension,
                              Nominal, synthesizing->getName(),
                              getProtocolType());
    Nominal->diagnose(diag::kind_declared_here, DescriptiveDeclKind::Type);

    // Try to insert a stub.
    auto Extension = cast<ExtensionDecl>(getConformanceContext());
    auto FixitLocation = Extension->getBraces().Start;
    llvm::SmallString<128> Text;
    {
      llvm::raw_svector_ostream SS(Text);
      swift::printRequirementStub(synthesizing, Nominal,
                                  Nominal->getDeclaredType(),
                                  Extension->getStartLoc(), SS);
      if (!Text.empty()) {
        ConformanceDecl->diagnose(diag::missing_witnesses_general)
          .fixItInsertAfter(FixitLocation, Text.str());
      }
    }
    return true;
  }

  // A non-final class can't have a protocol-witnesses initializer in an
  // extension.
  if (auto CD = dyn_cast<ClassDecl>(Nominal)) {
    if (!CD->isSemanticallyFinal() && isa<ConstructorDecl>(synthesizing) &&
        isa<ExtensionDecl>(ConformanceDecl)) {
      ConformanceDecl->diagnose(
          diag::cannot_synthesize_init_in_extension_of_nonfinal,
          getProtocolType(), synthesizing->getName());
      return true;
    }
  }

  if (auto ED = dyn_cast<EnumDecl>(Nominal)) {
    if (ED->getAllCases().empty() &&
        (Protocol->isSpecificProtocol(KnownProtocolKind::Encodable) ||
         Protocol->isSpecificProtocol(KnownProtocolKind::Decodable))) {
      ED->diagnose(diag::codable_synthesis_empty_enum_not_supported,
                   getProtocolType(), Nominal->getBaseIdentifier());
      return false;
    }
  }

  return false;
}

/// Returns a generated guard statement that checks whether the given lhs and
/// rhs expressions are equal. If not equal, the else block for the guard
/// returns `guardReturnValue`.
/// \p C The AST context.
/// \p lhsExpr The first expression to compare for equality.
/// \p rhsExpr The second expression to compare for equality.
/// \p guardReturnValue The expression to return if the two sides are not equal 
GuardStmt *DerivedConformance::returnIfNotEqualGuard(ASTContext &C,
                                        Expr *lhsExpr,
                                        Expr *rhsExpr, 
                                        Expr *guardReturnValue) {
  SmallVector<StmtConditionElement, 1> conditions;
  SmallVector<ASTNode, 1> statements;

  auto *returnStmt = ReturnStmt::createImplicit(C, guardReturnValue);
  statements.push_back(returnStmt);

  // Next, generate the condition being checked.
  // lhs == rhs
  auto cmpFuncExpr = new (C) UnresolvedDeclRefExpr(
    DeclNameRef(C.Id_EqualsOperator), DeclRefKind::BinaryOperator,
    DeclNameLoc());
  auto *cmpExpr = BinaryExpr::create(C, lhsExpr, cmpFuncExpr, rhsExpr,
                                     /*implicit*/ true);
  conditions.emplace_back(cmpExpr);

  // Build and return the complete guard statement.
  // guard lhs == rhs else { return lhs < rhs }
  auto body = BraceStmt::create(C, SourceLoc(), statements, SourceLoc());
  return new (C) GuardStmt(SourceLoc(), C.AllocateCopy(conditions), body);
}
/// Returns a generated guard statement that checks whether the given lhs and
/// rhs expressions are equal. If not equal, the else block for the guard
/// returns `false`.
/// \p C The AST context.
/// \p lhsExpr The first expression to compare for equality.
/// \p rhsExpr The second expression to compare for equality. 
GuardStmt *DerivedConformance::returnFalseIfNotEqualGuard(ASTContext &C,
                                        Expr *lhsExpr,
                                        Expr *rhsExpr) {
  // return false
  auto falseExpr = new (C) BooleanLiteralExpr(false, SourceLoc(), true);
  return returnIfNotEqualGuard(C, lhsExpr, rhsExpr, falseExpr);
}
/// Returns a generated guard statement that checks whether the given expr is true.
/// If it is false, the else block for the guard returns `nil`.
/// \p C The AST context.
/// \p testExpr The expression that should be tested.
/// \p baseType The wrapped type of the to-be-returned Optional<Wrapped>.
GuardStmt *DerivedConformance::returnNilIfFalseGuardTypeChecked(ASTContext &C,
                                        Expr *testExpr,
                                        Type optionalWrappedType) {
  auto nilExpr = new (C) NilLiteralExpr(SourceLoc(), /*implicit=*/true);
  nilExpr->setType(optionalWrappedType->wrapInOptionalType());

  SmallVector<StmtConditionElement, 1> conditions;
  SmallVector<ASTNode, 1> statements;

  auto *returnStmt = ReturnStmt::createImplicit(C, nilExpr);
  statements.push_back(returnStmt);

  // Next, generate the condition being checked.
  conditions.emplace_back(testExpr);

  // Build and return the complete guard statement.
  // guard lhs == rhs else { return lhs < rhs }
  auto body = BraceStmt::create(C, SourceLoc(), statements, SourceLoc());
  return new (C) GuardStmt(SourceLoc(), C.AllocateCopy(conditions), body);
}

GuardStmt *DerivedConformance::returnNilIfAvailabilityQueryFailsGuard(
    ASTContext &C, const AvailabilityQuery &query) {
  // "return nil"
  auto earlyReturn = new (C) FailStmt(SourceLoc(), SourceLoc());
  return createAvailabilityQueryGuard(C, query, earlyReturn);
}

GuardStmt *DerivedConformance::createAvailabilityQueryGuard(
    ASTContext &C, const AvailabilityQuery &query, Stmt *exitStmt) {
  auto domain = query.getDomain();
  bool isUnavailability = query.isUnavailability();

  // domainSpec = "\(domain) \(version)", e.g. "iOS 10". Domains that don't
  // support versioned availability have no version, e.g. "MyDomain".
  llvm::VersionTuple version;
  if (auto primaryRange = query.getPrimaryRange()) {
    if (primaryRange->hasMinimumVersion())
      version = primaryRange->getRawMinimumVersion();
  }
  auto domainSpec = AvailabilitySpec::createForDomain(C, domain, SourceLoc(),
                                                      version, SourceLoc());

  SmallVector<AvailabilitySpec *, 2> specs;
  specs.push_back(domainSpec);

  // Availability in some domains, like custom domains, must be specified alone,
  // and an "#unavailable" query never takes a wildcard. For the rest, add the
  // wildcard spec "*".
  if (!isUnavailability && !domain.mustBeSpecifiedAlone())
    specs.push_back(AvailabilitySpec::createWildcard(C, SourceLoc()));

  // availableInfo = "#available(\(specs))", or "#unavailable(\(specs))"
  auto availableInfo = PoundAvailableInfo::create(
      C, SourceLoc(), SourceLoc(), specs, SourceLoc(), isUnavailability);

  // This won't be filled in by TypeCheckAvailability because synthesized code
  // has invalid source locations.
  availableInfo->setAvailabilityQuery(query);

  // exitBody = "{ \(exitStmt) }"
  auto exitBody = BraceStmt::create(C, SourceLoc(), ASTNode(exitStmt),
                                    SourceLoc(), /*implicit=*/true);

  // guardStmt = "guard \(availableInfo) else \(exitBody)"
  StmtConditionElement conds[1] = {availableInfo};
  return new (C) GuardStmt(SourceLoc(), C.AllocateCopy(conds), exitBody,
                           /*implicit=*/true);
}

/// Returns a generated guard statement that checks whether the given lhs and
/// rhs expressions are equal. If not equal, the else block for the guard
/// returns lhs < rhs.
/// \p C The AST context.
/// \p lhsExpr The first expression to compare for equality.
/// \p rhsExpr The second expression to compare for equality. 
GuardStmt *DerivedConformance::returnComparisonIfNotEqualGuard(ASTContext &C,
                                        Expr *lhsExpr,
                                        Expr *rhsExpr) {
  // return lhs < rhs
  auto ltFuncExpr = new (C) UnresolvedDeclRefExpr(
    DeclNameRef(C.Id_LessThanOperator), DeclRefKind::BinaryOperator,
    DeclNameLoc());
  auto *ltExpr = BinaryExpr::create(C, lhsExpr, ltFuncExpr, rhsExpr,
                                    /*implicit*/ true);
  return returnIfNotEqualGuard(C, lhsExpr, rhsExpr, ltExpr);
}

/// Build a type-checked integer literal.
static IntegerLiteralExpr *buildIntegerLiteral(ASTContext &C, unsigned index) {
  Type intType = C.getIntType();

  auto literal = IntegerLiteralExpr::createFromUnsigned(C, index, SourceLoc());
  literal->setType(intType);
  literal->setBuiltinInitializer(C.getIntBuiltinInitDecl(C.getIntDecl()));

  return literal;
}

/// Create AST statements which convert from an enum to an Int with a switch.
/// \p stmts The generated statements are appended to this vector.
/// \p parentDC Either an extension or the enum itself.
/// \p enumDecl The enum declaration.
/// \p enumVarDecl The enum input variable.
/// \p funcDecl The parent function.
/// \p indexName The name of the output variable.
/// \return A DeclRefExpr of the output variable (of type Int).
DeclRefExpr *DerivedConformance::convertEnumToIndex(SmallVectorImpl<ASTNode> &stmts,
                                       DeclContext *parentDC,
                                       EnumDecl *enumDecl,
                                       VarDecl *enumVarDecl,
                                       AbstractFunctionDecl *funcDecl,
                                       const char *indexName) {
  ASTContext &C = enumDecl->getASTContext();
  Type enumType = enumVarDecl->getTypeInContext();
  Type intType = C.getIntType();

  VarDecl *indexVar = VarDeclBuilder(funcDecl, C.getIdentifier(indexName))
                          .introducer(VarDecl::Introducer::Var)
                          .type(intType)
                          .synthesized(false);

  // generate: var indexVar
  Pattern *indexPat = NamedPattern::createImplicit(C, indexVar, intType);
  indexPat = TypedPattern::createImplicit(C, indexPat, intType);

  auto *indexBind = PatternBindingDecl::createImplicit(
      C, StaticSpellingKind::None, indexPat, /*InitExpr*/ nullptr, funcDecl);

  unsigned index = 0;
  SmallVector<CaseStmt *, 4> cases;
  for (auto elt : enumDecl->getAllElements()) {
    if (auto *unavailableElementCase =
            DerivedConformance::unavailableEnumElementCaseStmt(enumType, elt,
                                                               funcDecl)) {
      cases.push_back(unavailableElementCase);
      continue;
    }

    // generate: case .<Case>:
    auto *pat = EnumElementPattern::createImplicit(
        enumType, elt, /*subPattern*/ nullptr, /*DC*/ funcDecl);

    auto labelItem = CaseLabelItem(pat);

    // generate: indexVar = <index>
    auto indexExpr = buildIntegerLiteral(C, index++);

    auto indexRef = new (C) DeclRefExpr(indexVar, DeclNameLoc(),
                                        /*implicit*/true,
                                        AccessSemantics::Ordinary,
                                        LValueType::get(intType));
    auto assignExpr = new (C) AssignExpr(indexRef, SourceLoc(),
                                         indexExpr, /*implicit*/ true);
    assignExpr->setType(TupleType::getEmpty(C));
    auto body = BraceStmt::create(C, SourceLoc(), ASTNode(assignExpr),
                                  SourceLoc());
    cases.push_back(
        CaseStmt::createImplicit(C, CaseParentKind::Switch, labelItem, body));
  }

  // generate: switch enumVar { }
  auto enumRef = new (C) DeclRefExpr(enumVarDecl, DeclNameLoc(),
                                     /*implicit*/true,
                                     AccessSemantics::Ordinary,
                                     enumVarDecl->getTypeInContext());
  auto switchStmt =
      SwitchStmt::createImplicit(LabeledStmtInfo(), enumRef, cases, C);

  stmts.push_back(indexBind);
  stmts.push_back(switchStmt);

  return new (C) DeclRefExpr(indexVar, DeclNameLoc(), /*implicit*/ true,
                             AccessSemantics::Ordinary, intType);
}

/// Returns the ParamDecl for each associated value of the given enum whose type
/// does not conform to a protocol
/// \p theEnum The enum whose elements and associated values should be checked.
/// \p protocol The protocol being requested.
/// \return The ParamDecl of each associated value whose type does not conform.
SmallVector<ParamDecl *, 4>
DerivedConformance::associatedValuesNotConformingToProtocol(
    DeclContext *DC, EnumDecl *theEnum, ProtocolDecl *protocol) {
  SmallVector<ParamDecl *, 4> nonconformingAssociatedValues;
  for (auto elt : theEnum->getAllElements()) {
    auto PL = elt->getParameterList();
    if (!PL)
      continue;

    for (auto param : *PL) {
      auto type = param->getInterfaceType();
      if (checkConformance(DC->mapTypeIntoEnvironment(type), protocol).isInvalid()) {
        nonconformingAssociatedValues.push_back(param);
      }
    }
  }
  return nonconformingAssociatedValues;
}

/// Returns true if, for every element of the given enum, it either has no
/// associated values or all of them conform to a protocol.
/// \p theEnum The enum whose elements and associated values should be checked.
/// \p protocol The protocol being requested.
/// \return True if all associated values of all elements of the enum conform.
bool DerivedConformance::allAssociatedValuesConformToProtocol(DeclContext *DC,
                                                 EnumDecl *theEnum,
                                                 ProtocolDecl *protocol) {
  return associatedValuesNotConformingToProtocol(DC, theEnum, protocol).empty();
}

/// Returns the pattern used to match and bind the associated values (if any) of
/// an enum case.
/// \p enumElementDecl The enum element to match.
/// \p varPrefix The prefix character for variable names (e.g., a0, a1, ...).
/// \p varContext The context into which payload variables should be declared.
/// \p boundVars The array to which the pattern's variables will be appended.
/// \p useLabels If the argument has a label, use it instead of the generated
/// name.
Pattern *DerivedConformance::enumElementPayloadSubpattern(
    EnumElementDecl *enumElementDecl, char varPrefix, DeclContext *varContext,
    SmallVectorImpl<VarDecl *> &boundVars, bool useLabels) {
  auto parentDC = enumElementDecl->getDeclContext();
  ASTContext &C = parentDC->getASTContext();

  // No arguments, so no subpattern to match.
  if (!enumElementDecl->hasAssociatedValues())
    return nullptr;

  auto payloadType = enumElementDecl->getPayloadInterfaceType();
  if (auto tupleType = payloadType->getAs<TupleType>()) {
    // Either multiple (labeled or unlabeled) arguments, or one labeled
    // argument. Return a tuple pattern that matches the enum element in arity,
    // types, and labels. For example:
    // case a(x: Int) => (x: let a0)
    // case b(Int, String) => (let a0, let a1)
    SmallVector<TuplePatternElt, 4> elementPatterns;
    int index = 0;
    for (auto tupleElement : tupleType->getElements()) {
      VarDecl *payloadVar;
      if (useLabels && tupleElement.hasName()) {
        payloadVar = VarDeclBuilder(varContext, tupleElement.getName())
                         .introducer(VarDecl::Introducer::Let)
                         .type(tupleElement.getType())
                         .implicit(false)
                         .synthesized(false);
      } else {
        payloadVar = indexedVarDecl(varPrefix, index++, tupleElement.getType(),
                                    varContext);
      }
      boundVars.push_back(payloadVar);

      auto namedPattern = new (C) NamedPattern(payloadVar);
      namedPattern->setImplicit();
      auto letPattern = BindingPattern::createImplicit(
          C, VarDecl::Introducer::Let, namedPattern);
      elementPatterns.push_back(TuplePatternElt(tupleElement.getName(),
                                                SourceLoc(), letPattern));
    }

    auto pat = TuplePattern::createImplicit(C, elementPatterns);
    pat->setImplicit();
    return pat;
  }

  // Otherwise, a one-argument unlabeled payload. Return a paren pattern whose
  // underlying type is the same as the payload. For example:
  // case a(Int) => (let a0)
  auto payloadVar = indexedVarDecl(varPrefix, 0, payloadType, varContext);
  boundVars.push_back(payloadVar);

  auto namedPattern = new (C) NamedPattern(payloadVar);
  namedPattern->setImplicit();
  auto letPattern = new (C)
      BindingPattern(SourceLoc(), VarDecl::Introducer::Let, namedPattern);
  return ParenPattern::createImplicit(C, letPattern);
}

CaseStmt *DerivedConformance::unavailableEnumElementCaseStmt(
    Type enumType, EnumElementDecl *elt, DeclContext *parentDC,
    unsigned subPatternCount) {
  assert(subPatternCount > 0);

  ASTContext &C = parentDC->getASTContext();
  if (!elt->isUnreachableAtRuntime() ||
      elt->getParentEnum()->isUnreachableAtRuntime())
    return nullptr;

  // If the stdlib isn't new enough to contain the helper function for
  // diagnosing execution of unavailable code then just synthesize this case
  // normally.
  if (!C.getDiagnoseUnavailableCodeReached())
    return nullptr;

  auto createElementPattern = [&]() -> EnumElementPattern * {
    // .<elt>
    return EnumElementPattern::createImplicit(
        enumType, elt, /*subPattern*/ nullptr, /*DC*/ parentDC);
  };

  Pattern *labelItemPattern;
  if (subPatternCount > 1) {
    SmallVector<TuplePatternElt, 2> tuplePatternElts;
    for (unsigned i = 0; i < subPatternCount; i++) {
      tuplePatternElts.push_back(TuplePatternElt(createElementPattern()));
    }

    // (.<elt>, ..., .<elt>)
    auto caseTuplePattern = TuplePattern::createImplicit(C, tuplePatternElts);
    caseTuplePattern->setImplicit();
    labelItemPattern = caseTuplePattern;
  } else {
    labelItemPattern = createElementPattern();
  }

  auto labelItem = CaseLabelItem(labelItemPattern);
  auto *callExpr =
      DerivedConformance::createDiagnoseUnavailableCodeReachedCallExpr(C);
  auto body = BraceStmt::create(C, SourceLoc(), {callExpr}, SourceLoc());
  return CaseStmt::createImplicit(C, CaseParentKind::Switch, labelItem, body);
}

/// Creates a named variable based on a prefix character and a numeric index.
/// \p prefixChar The prefix character for the variable's name.
/// \p index The numeric index to append to the variable's name.
/// \p type The type of the variable.
/// \p varContext The context of the variable.
/// \return A VarDecl named with the prefix and number.
VarDecl *DerivedConformance::indexedVarDecl(char prefixChar, int index, Type type,
                               DeclContext *varContext) {
  ASTContext &C = varContext->getASTContext();

  llvm::SmallString<8> indexVal;
  indexVal.append(1, prefixChar);
  APInt(32, index).toString(indexVal, 10, /*signed*/ false);
  auto indexStr = C.AllocateCopy(indexVal);
  auto indexStrRef = StringRef(indexStr.data(), indexStr.size());

  VarDecl *varDecl = VarDeclBuilder(varContext, C.getIdentifier(indexStrRef))
                         .introducer(VarDecl::Introducer::Let)
                         .type(type)
                         .implicit(false)
                         .synthesized(false);
  return varDecl;
}

bool swift::memberwiseAccessorsRequireActorIsolation(NominalTypeDecl *nominal) {
  if (!getActorIsolation(nominal).isActorIsolated())
    return false;

  for (auto property : nominal->getStoredProperties()) {
    if (!property->isUserAccessible())
      continue;

    if (!property->isLet())
      return true;
  }

  return false;
}

/// Provides the location to use when plumbing the synthesized macro expansion
/// with its parent context for name lookup.
static SourceLoc getValidParentLocForDerivation(DerivedConformance &derived,
                                                ValueDecl *requirement) {
  auto braces = cast<IterableDeclContext>(derived.ConformanceDecl)->getBraces();
  if (braces.Start.isValid())
    return braces.Start;

  auto atLoc = derived.Conformance->getLoc();
  if (atLoc.isValid())
    return atLoc;

  ABORT("Could not find suitable source loc");
}

/// Returns a unique name for the buffer being created for `derived`
/// conformance.
static std::string getUniqueBufferNameForDerivation(DerivedConformance &derived,
                                                    ValueDecl *requirement) {

  std::string res = "__derivation_macro__";
  res += derived.Nominal->getNameStr();
  res += "@";
  res += requirement->getBaseName().userFacingName();
  res += "__buffer";
  return res;
}

/// Function supposed to be called for every ASTNode produced by the expansion
/// of a synthesized macro declaration. It is generally used to set-up these
/// declarations but also to return a valid `ValueDecl *` if the node could be a
/// witness.
static ValueDecl *
handleASTNodeForDerivation(ASTContext &C, DerivedConformance &derived,
                           ASTNode node, bool addNonIsolated = true,
                           bool getterShouldBeImmutableComputed = true) {
  auto *decl = dyn_cast<Decl *>(node);
  if (!decl)
    return nullptr;

  if (isa<PatternBindingDecl>(decl))
    return nullptr;

  auto *vDecl = dyn_cast<ValueDecl>(decl);
  if (!vDecl)
    return nullptr;

  // Handling function decls
  if (auto *fDecl = dyn_cast<AbstractFunctionDecl>(vDecl)) {
    if (addNonIsolated)
      addNonIsolatedToSynthesized(derived, fDecl);
  } else if (auto *varDecl = dyn_cast<VarDecl>(vDecl)) {
    // In all derivation cases for the moment, the getter of a
    // derived var decl should be immutable computed, so the default
    // value of this flag is true
    if (getterShouldBeImmutableComputed)
      varDecl->setImplInfo(StorageImplInfo::getImmutableComputed());

    // The derived property of an actor must be nonisolated, otherwise it
    // cannot satisfy the nonisolated requirement it witnesses.
    if (addNonIsolated &&
        !varDecl->getAttrs().hasAttribute<NonisolatedAttr>() &&
        !addNonIsolatedToSynthesized(derived, varDecl) &&
        derived.Nominal->isActor())
      varDecl->addAttribute(NonisolatedAttr::createImplicit(C));
  }

  return vDecl;
}

ValueDecl *
swift::deriveRequirementViaMacro(DerivedConformance &derived,
                                 ValueDecl *requirement, StringRef code,
                                 BuiltinDerivedConformanceMacroKind macroKind) {
  auto *parentDC = derived.getConformanceContext();
  auto &C = parentDC->getASTContext();

  // Creating the buffer containing `code`. It is needed as macro need explicit
  // buffers to be expanded.
  auto bufferID =
      C.SourceMgr.addNewSourceBuffer(llvm::MemoryBuffer::getMemBufferCopy(
          code, getUniqueBufferNameForDerivation(derived, requirement)));

  auto parentLoc = getValidParentLocForDerivation(derived, requirement);

  // Setting up the GSI
  GeneratedSourceInfo info;
  info.kind = GeneratedSourceInfo::Kind::SyntheticMacro;
  info.originalSourceRange = CharSourceRange(parentLoc, 0);
  info.generatedSourceRange = C.SourceMgr.getRangeForBuffer(bufferID);
  info.astNode = ASTNode(derived.ConformanceDecl).getOpaqueValue();
  info.declContext = parentDC;
  C.SourceMgr.setGeneratedSourceInfo(bufferID, info);

  auto *SF = new (C) SourceFile(*derived.getParentModule(),
                                SourceFileKind::SyntheticMacro, bufferID);

  // Find the parsed MacroExpansionDecl * from the parsed source file.
  MacroExpansionDecl *expansion = nullptr;
  for (auto *decl : SF->getTopLevelDecls()) {
    decl->setImplicit();
    auto mDecl = dyn_cast<MacroExpansionDecl>(decl);
    if (!mDecl)
      continue;

    ASSERT(!expansion &&
           "Expected a single macro expansion decl in the code buffer.");

    expansion = mDecl;
  }
  ASSERT(expansion);

  auto *macro = C.getBuiltinDerivedConformanceMacroDecl(macroKind);

  auto external = macro->getDefinition().getExternalMacro();
  auto externalDef =
      evaluateOrDefault(C.evaluator,
                        ExternalMacroDefinitionRequest{&C, external.moduleName,
                                                       external.macroTypeName},
                        ExternalMacroDefinition::error(""));
  if (externalDef.isError()) {
    derived.ConformanceDecl->diagnose(
        diag::derivation_macro_could_not_be_loaded,
        external.macroTypeName, requirement->getName(), external.moduleName);
    return nullptr;
  }

  // Resolve the macro reference directly to the builtin MacroDecl, bypassing
  // name lookup.
  expansion->setMacroRef(ConcreteDeclRef(macro));

  // Find the expanded `ValueDecl *` and return it. There should only ever be a
  // single one.
  ValueDecl *witness = nullptr;
  expansion->forEachExpandedNode([&](ASTNode node) {
    auto *vDecl = handleASTNodeForDerivation(C, derived, node);
    if (!vDecl)
      return;

    ASSERT(!witness && "Expected a single ValueDecl * from the expansion of "
                       "the synthesized macro decl.");

    witness = vDecl;
  });
  
  if (!witness) {
    derived.ConformanceDecl->diagnose(
        diag::failed_to_expand_derived_conformance, derived.getProtocolType());
    return nullptr;
  }

  expansion->forEachExpandedNode([&](ASTNode node) {
    auto *decl = dyn_cast<Decl *>(node);
    if (!decl)
      return;
    auto *vDecl = dyn_cast<ValueDecl>(decl);
    if (!vDecl)
      return;
    vDecl->copyFormalAccessFrom(derived.Nominal,
                                /*sourceIsParentContext=*/true);
    derived.addMemberToConformanceContext(vDecl, /*insertAtHead=*/true);
  });

  return witness;
}

AvailabilityContext
swift::availabilityContextForDerivedMembers(const DeclContext *conformanceDC) {
  auto &ctx = conformanceDC->getASTContext();
  auto deploymentTarget = AvailabilityContext::forDeploymentTarget(ctx);

  // A derived member can only run where the enum or extension that declares
  // the conformance is available, so the restrictions on an element that it
  // already imposes don't need to be checked again at runtime.
  auto availability =
      AvailabilityContext::forDeclSignature(conformanceDC->getAsDecl());
  availability.constrainWithContext(deploymentTarget, ctx);

  // An unavailable context ignores the unavailability of the elements, but the
  // derived members must still leave out the elements that can never be
  // reached. Compare the elements with the deployment target instead.
  if (availability.isUnavailable())
    return deploymentTarget;

  return availability;
}

bool swift::checkAvailabilityForElement(
    const EnumElementDecl *elt, AvailabilityContext availabilityContext,
    SmallVectorImpl<AvailabilityQuery> &availabilityQueries) {
  auto &C = elt->getASTContext();

  // A case should not be emitted for an element that is unreachable at runtime
  // since otherwise that unavailable element could be constructed illegally via
  // instantiation from a specific raw value. Hand-written versions of
  // init(rawValue:) would most likely handle this by wrapping the case in an
  // appropriate `#if` condition, which we cannot do in code synthesis. Leaving
  // the case out also keeps its raw value from appearing in the generated code,
  // which matters for an element that is hidden behind a disabled domain.
  //
  // An element of an enum that is itself unreachable is exempt. Every element
  // of such an enum inherits its unreachability, so honoring it here would
  // leave init(rawValue:) with no cases at all.
  if (elt->isUnreachableAtRuntime() &&
      !elt->getParentEnum()->isUnreachableAtRuntime())
    return false;

  for (auto const &restriction :
       availabilityContext.allRestrictionsForDecl(elt)) {
    // Deprecation doesn't prevent the case from being reached.
    if (restriction.isDeprecated())
      continue;

    auto domain = restriction.getDomain();

    // Unavailability restrictions must be handled carefully. If there is no
    // way to express an availability query that corresponds to the restriction
    // then a case cannot be synthesized for this element.
    if (restriction.isUnavailable() &&
        (domain.isVersioned() || !domain.supportsQueries()))
      return false;

    // Some restrictions are active for type checking but can't translate to
    // runtime restrictions.
    if (!restriction.isActiveForRuntimeQueries(C))
      continue;

    // There is no query that can guard the case, so it can never be reached.
    if (!domain.supportsQueries())
      return false;

    // Comparisons must be made in the canonical domain for the current
    // compilation, which may differ from the domain that was written.
    auto domainAndRange = restriction.getDomainAndRange(C);
    domain = domainAndRange.getDomain();

    // Only a versioned domain takes a version argument in a query.
    std::optional<AvailabilityRange> range;
    if (domain.isVersioned())
      range.emplace(domainAndRange.getRange());

    auto query = AvailabilityQuery::forDomain(domain, range,
                                              /*variantRange=*/std::nullopt)
                     .asUnavailable(restriction.isUnavailable());

    availabilityQueries.push_back(query);
  }

  return true;
}

/// Prints the minimum version of \p range as a string literal, or `nil` if the
/// range does not constrain the version to \p out.
static void printAvailabilityRange(llvm::raw_ostream &out,
                                   std::optional<AvailabilityRange> range) {
  if (!range || !range->hasMinimumVersion()) {
    out << "nil";
    return;
  }

  out << QuotedString(range->getRawMinimumVersion().getAsString());
}

/// Prints the AvailabilityDomain \p domain as a quoted string to \p
/// out.
static void printAvailabilityDomain(llvm::raw_ostream &out,
                                    AvailabilityDomain domain) {
  std::string scratch = {};
  auto s = llvm::raw_string_ostream(scratch);
  domain.print(s);
  printAsQuotedString(out, s.str());
}

/// Prints a string containing swift syntax describing the AvailabilityQuery \p
/// query to \p out.
static void printAvailabilityQuery(llvm::raw_ostream &out,
                                   const AvailabilityQuery &query) {
  out << "AvailabilityQuery(domain: ";
  printAvailabilityDomain(out, query.getDomain());
  out << ", primaryRange: ";
  printAvailabilityRange(out, query.getPrimaryRange());
  out << ", variantRange: ";
  printAvailabilityRange(out, query.getVariantRange());
  out << ", isUnavailability: "
      << (query.isUnavailability() ? "true" : "false");
  out << ", constantResult: ";
  auto constantResult = query.getConstantResult();
  out << (constantResult ? ((*constantResult) ? "true" : "false") : "nil");
  out << ", mustBeSpecifiedAlone: "
      << (query.getDomain().mustBeSpecifiedAlone() ? "true" : "false");
  out << ")";
}

/// Prints the Swift source text of an enum case's raw value literal
/// expression \p raw to \p out.
static void printRawValueLiteral(llvm::raw_ostream &out,
                                 const LiteralExpr *raw) {
  if (auto *intLit = dyn_cast<IntegerLiteralExpr>(raw)) {
    if (intLit->isNegative())
      out << "-";
    out << intLit->getDigitsText();
  } else if (isa<NilLiteralExpr>(raw)) {
    out << "nil";
  } else if (auto *stringLit = dyn_cast<StringLiteralExpr>(raw)) {
    out << QuotedString(stringLit->getValue());
  } else if (auto *floatLit = dyn_cast<FloatLiteralExpr>(raw)) {
    if (floatLit->isNegative())
      out << "-";
    out << floatLit->getDigitsText();
  } else if (auto *boolLit = dyn_cast<BooleanLiteralExpr>(raw)) {
    out << (boolLit->getValue() ? "true" : "false");
  } else {
    llvm_unreachable("invalid raw literal expr");
  }
}

/// Prints a string containing swift syntax describing the case \p  decl with
/// relevant information to \p out.
static void printEnumCaseInfo(llvm::raw_ostream &out,
                              const EnumElementDecl *decl,
                              AvailabilityContext availabilityContext) {
  // Escape names as they must appear in source so a keyword-named case or
  // label (`init`, `class`, ...) round-trips as a valid reference in the
  // macros.
  out << "EnumCaseInfo(name: "
      << QuotedString(identifierEscapingIfNeeded(decl->getNameStr(),
                                                 PrintNameContext::TypeMember))
      << ", associatedValueLabels: [";
  llvm::interleaveComma(
      decl->getName().getArgumentNames(), out, [&](Identifier name) {
        if (name.empty()) {
          out << "nil";
        } else {
          printAsQuotedString(
              out,
              identifierEscapingIfNeeded(
                  name.str(), PrintNameContext::FunctionParameterExternal));
        }
      });
  SmallVector<AvailabilityQuery, 2> availabilityQueries;
  bool isConstructible = checkAvailabilityForElement(decl, availabilityContext,
                                                     availabilityQueries);
  bool isReachable = !decl->isUnreachableAtRuntime() ||
                     decl->getParentEnum()->isUnreachableAtRuntime();

  out << "], rawValue: ";
  if (auto *raw = decl->getRawValueExpr()) {
    std::string literalText;
    auto litOut = llvm::raw_string_ostream(literalText);
    printRawValueLiteral(litOut, raw);
    out << QuotedString(litOut.str());
  } else {
    out << "nil";
  }
  out << ", isReachable: " << (isReachable ? "true" : "false")
      << ", isConstructible: " << (isConstructible ? "true" : "false")
      << ", runtimeAvailabilityQueries: [";
  llvm::interleaveComma(availabilityQueries, out,
                        [&out](const AvailabilityQuery &query) {
                          printAvailabilityQuery(out, query);
                        });
  out << "])";
}

std::string swift::getEnumTypeInfoString(EnumDecl *decl,
                                         const DeclContext *conformanceDC) {
  std::string s;
  llvm::raw_string_ostream out(s);
  out << "EnumTypeInfo(isObjC: " << (decl->isObjC() ? "true" : "false")
      << ", cases: [";
  auto availabilityContext =
      availabilityContextForDerivedMembers(conformanceDC);
  llvm::interleaveComma(decl->getAllElements(), out,
                        [&](const EnumElementDecl *elem) {
                          printEnumCaseInfo(out, elem, availabilityContext);
                        });
  out << "], rawTypeName: ";
  if (Type rawType = decl->getRawType()) {
    out << QuotedString(rawType->getString());
  } else {
    out << "nil";
  }
  out << ")";
  return s;
}

/// Prints a string containing swift syntax describing the enum \p
/// decl with relevant information to \p out.
static void printEnumTypeKind(llvm::raw_ostream &out, EnumDecl *decl,
                              const DeclContext *conformanceDC) {
  out << "enumLike(" << getEnumTypeInfoString(decl, conformanceDC) << ")";
}

/// Prints a string containing swift syntax describing the stored property \p
/// decl with relevant information to \p out.
static void printStoredProperty(llvm::raw_ostream &out, const VarDecl *decl) {
  bool isVar = decl->getIntroducer() == VarDecl::Introducer::Var;
  // Escape the name as above so a keyword-named property is emitted as a valid
  // member reference by the macros.
  out << "StoredProperty(name: "
      << QuotedString(identifierEscapingIfNeeded(decl->getNameStr(),
                                                 PrintNameContext::TypeMember))
      << ", typeName: " << QuotedString(decl->getTypeInContext().getString())
      << ", isVar: " << (isVar ? "true" : "false")
      << ", isStatic: " << (decl->isStatic() ? "true" : "false")
      << ", isUserAccessible: " << (decl->isUserAccessible() ? "true" : "false")
      << ")";
}

/// Prints a string containing swift syntax describing struct \p decl with
/// relevant information to \p out.
static void printStructTypeKind(llvm::raw_ostream &out, StructDecl *decl) {
  out << "structLike(StructTypeInfo(properties: [";
  llvm::interleaveComma(
      decl->getStoredProperties(), out,
      [&](const VarDecl *prop) { printStoredProperty(out, prop); });
  out << "]))";
}

/// Prints a string containing swift syntax describing \p decl with relevant
/// information to \p out. For the moment, only struct and enum types are
/// supported.
static void printNominalTypeKind(llvm::raw_ostream &out, NominalTypeDecl *decl,
                                 const DeclContext *conformanceDC) {
  if (auto *enumDecl = dyn_cast<EnumDecl>(decl)) {
    printEnumTypeKind(out, enumDecl, conformanceDC);
    return;
  }

  if (auto *structDecl = dyn_cast<StructDecl>(decl)) {
    printStructTypeKind(out, structDecl);
    return;
  }

  llvm_unreachable("todo");
}

std::string swift::getNominalTypeInfoString(DerivedConformance &derived) {
  bool isUnsafe =
      derived.Conformance->getExplicitSafety() == ExplicitSafety::Unsafe ||
      derived.Nominal->getExplicitSafety() == ExplicitSafety::Unsafe;

  // A parameter of noncopyable type has to state its ownership explicitly.
  // The old synthesis built parameters without a TypeRepr, which is the only
  // thing `diagnoseMissingOwnership` checks, so it never had to say so; the
  // source a macro writes does.
  bool isNoncopyable =
      !derived.getConformanceContext()->getSelfTypeInContext()->isCopyable();

  std::string res;
  llvm::raw_string_ostream out(res);
  out << "NominalTypeInfo(name: " << QuotedString(derived.Nominal->getNameStr())
      << ", kind: ";
  printNominalTypeKind(out, derived.Nominal, derived.getConformanceContext());
  out << ", isUnsafe: " << (isUnsafe ? "true" : "false")
      << ", isNoncopyable: " << (isNoncopyable ? "true" : "false") << ")";
  return res;
}
