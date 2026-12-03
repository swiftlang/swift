//===--- Subtyping.cpp - Swift subtyping and conversion rules -------------===//
//
// This source file is part of the Swift.org open source project
//
// Copyright (c) 2026 Apple Inc. and the Swift project authors
// Licensed under Apache License v2.0 with Runtime Library Exception
//
// See https://swift.org/LICENSE.txt for license information
// See https://swift.org/CONTRIBUTORS.txt for the list of Swift project authors
//
//===----------------------------------------------------------------------===//
//
// This file implements various utilities for reasoning about the Swift
// subtyping relation.
//
//===----------------------------------------------------------------------===//

#include "TypeChecker.h"
#include "swift/Sema/Subtyping.h"
#include "swift/AST/ConformanceLookup.h"
#include "swift/AST/Decl.h"
#include "swift/AST/ExistentialLayout.h"
#include "swift/AST/GenericSignature.h"
#include "swift/AST/Type.h"
#include "swift/AST/Types.h"
#include "swift/Sema/ConstraintSystem.h"
#include "swift/Sema/TypeVariableType.h"

#define DEBUG_TYPE "Subtyping"
#include "llvm/Support/Debug.h"

using namespace swift;
using namespace constraints;

void swift::constraints::getTypeVariablesWithVariance(
    TypeVarOccurrences *result,
    Type type, TypePosition pos,
    bool funcResultIsInvariant) {
  if (!type->hasTypeVariable())
    return;

  auto rec = [&](Type type, TypePosition pos) {
    getTypeVariablesWithVariance(result, type, pos,
                                 /*funcResultIsInvariant=*/false);
  };

  switch (pos) {
  case TypePosition::Covariant:
  case TypePosition::Contravariant: {
    if (auto *typeVar = type->getAs<TypeVariableType>()) {
      switch (pos) {
      case TypePosition::Covariant:
        result->covariant.insert(typeVar);
        break;
      case TypePosition::Contravariant:
        result->contravariant.insert(typeVar);
        break;
      case TypePosition::Shape:
      case TypePosition::Invariant:
        ASSERT(false && "Handled above");
        break;
      }

      return;
    } else if (auto *funcTy = type->getAs<FunctionType>()) {
      for (auto param : funcTy->getParams()) {
        auto paramTy = param.getOldType();
        if (param.isInOut())
          rec(paramTy, TypePosition::Invariant);
        else
          rec(paramTy, pos.flipped());
      }

      auto resultTy = funcTy->getResult();
      if (funcResultIsInvariant)
        rec(resultTy, TypePosition::Invariant);
      else
        rec(resultTy, pos);

      // FIXME: Error type variance?
      if (auto thrownError = funcTy->getThrownError())
        rec(thrownError, TypePosition::Invariant);

      return;
    } else if (auto *tupleTy = type->getAs<TupleType>()) {
      for (auto eltTy : tupleTy->getElementTypes())
        rec(eltTy, pos);

      return;
    } else if (auto *metatypeTy = type->getAs<MetatypeType>()) {
      auto instanceTy = metatypeTy->getInstanceType();
      rec(instanceTy, pos);

      return;
    } else if (auto objectTy = type->getOptionalObjectType()) {
      rec(objectTy, pos);

      return;
    } else if (auto elementTy = type->getArrayElementType()) {
      rec(elementTy, pos);

      return;
    } else if (auto elementTy = ConstraintSystem::isSetType(type)) {
      // FIXME: This differs from TypeTransform.h because we say that
      // the Set element type is covariant, which is correct.
      rec(*elementTy, pos);

      return;
    } else if (auto pair = ConstraintSystem::isDictionaryType(type)) {
      // FIXME: This differs from TypeTransform.h because we say that
      // the Dictionary key type is covariant, which is correct.
      rec(pair->first, pos);
      rec(pair->second, pos);

      return;
    }

    // We return upon encountering a known case above.
    break;
  }
  case TypePosition::Invariant:
  case TypePosition::Shape:
    break;
  }

  // Handle all remaining occurrences.
  class Walker : public TypeWalker {
    SmallPtrSetImpl<TypeVariableType *> &invariant;
    SmallPtrSetImpl<TypeVariableType *> &base;

  public:
    explicit Walker(SmallPtrSetImpl<TypeVariableType *> &invariant,
                    SmallPtrSetImpl<TypeVariableType *> &base)
        : invariant(invariant), base(base) {}

    Action walkToTypePre(Type ty) override {
      // Skip children that don't contain type variables.
      if (!ty->hasTypeVariable())
        return Action::SkipNode;

      if (ty->is<DependentMemberType>()) {
        if (auto *tv = ty->getDependentMemberRoot()->getAs<TypeVariableType>())
          base.insert(tv);

        return Action::SkipNode;
      } else if (auto *tv = dyn_cast<TypeVariableType>(ty.getPointer())) {
        invariant.insert(tv);
      }

      return Action::Continue;
    }
  };

  Walker walker(result->invariant, result->base);
  type.walk(walker);
}

/// Determine whether the candidate type is a subclass of the superclass type.
bool swift::constraints::isSubclassOf(Type candidateType, Type superclassType) {
  if (!superclassType->getClassDecl())
    return false;

  if (!candidateType->getClassDecl()) {
    candidateType = candidateType->getSuperclass();
    if (!candidateType)
      return false;
  }

  do {
    auto result = isLikelyExactMatch(candidateType, superclassType);
    ASSERT(result);
    if (*result)
      return true;

    candidateType = candidateType->getSuperclass();
  } while (candidateType);

  return false;
}

/// Determine whether the candidate type can be erased to the given
/// existential type. This check is approximate, because it disregards
/// conditional conformance and parameterized protocol types.
bool swift::constraints::isSubtypeOfExistentialType(Type candidateType,
                                                    Type existentialType) {
  auto layout = existentialType->getExistentialLayout();

  if (auto layoutConstraint = layout.getLayoutConstraint()) {
    if (layoutConstraint->isClass() &&
        !(candidateType->isClassExistentialType() ||
          candidateType->mayHaveSuperclass()))
      return false;
  }

  if (layout.explicitSuperclass &&
      !isSubclassOf(candidateType, layout.explicitSuperclass))
    return false;

  return llvm::all_of(layout.getProtocols(), [&](ProtocolDecl *P) {
    auto result = TypeChecker::containsProtocol(candidateType, P,
                                                /*allowMissing=*/false);
    return result.first || result.second;
  });
}

std::optional<bool>
swift::constraints::isLikelyExactMatch(Type lhs, Type rhs) {
  if (!lhs->hasTypeVariable() && !lhs->hasTypeParameter() &&
      !rhs->hasTypeVariable() && !rhs->hasTypeParameter()) {
    // Hack to deal with matchSendableExistentialToAnyInGenericArgumentPosition().
    {
      auto hasAnySendable = [](Type t) -> bool {
        return t.findIf([](Type t) -> bool {
          // Don't recurse into protocol compositions.
          if (t->is<ProtocolCompositionType>())
            return false;
          return t->getKnownProtocol() == KnownProtocolKind::Sendable;
        });
      };

      auto rewriteAnySendableToAny = [](Type t) -> Type {
        return t.transformRec([](TypeBase *t) -> std::optional<Type> {
          // Don't recurse into protocol compositions.
          if (t->is<ProtocolCompositionType>())
            return t;
          if (t->getKnownProtocol() == KnownProtocolKind::Sendable)
            return t->getASTContext().TheAnyType;
          return std::nullopt;
        });
      };

      if (hasAnySendable(lhs))
        lhs = rewriteAnySendableToAny(lhs);
      if (hasAnySendable(rhs))
        rhs = rewriteAnySendableToAny(rhs);
    }

    return lhs->isEqual(rhs);
  }

  // FIXME: Make this more precise.
  if (auto *lhsDecl = lhs->getAnyNominal()) {
    if (!rhs->isTypeVariableOrMember() && !rhs->isTypeParameter()) {
      auto *rhsDecl = rhs->getAnyNominal();
      return lhsDecl == rhsDecl;
    }
  }

  // FIXME: Handle other type kinds.
  return std::nullopt;
}

ConversionBehavior
swift::constraints::getConversionBehavior(Type type) {
  auto canType = type->getCanonicalType();
  auto &ctx = canType->getASTContext();

  auto containsParameterPacks = [&]() -> bool {
    if (canType->hasParameterPack())
      return true;

    SmallPtrSetVector<TypeVariableType *, 4> referencedTypeVars;
    canType->getTypeVariables(referencedTypeVars);
    for (auto *typeVar : referencedTypeVars) {
      if (typeVar->getImpl().isPackExpansion())
        return true;
    }

    return false;
  };

  switch (canType->getKind()) {
  #define TYPE(id, parent)
  #define BUILTIN_TYPE(id, parent) case TypeKind::id: return ConversionBehavior::None;
  #define SUGARED_TYPE(id, parent) case TypeKind::id: llvm_unreachable("");

  #include "swift/AST/TypeNodes.def"
  #undef BUILTIN_TYPE
  #undef SUGARED_TYPE
  #undef TYPE

  case TypeKind::Struct: {
    auto structTy = cast<StructType>(canType);
    auto *decl = structTy->getDecl();

    // These are all non-generic declarations.
    if (decl == ctx.getArrayDecl())
      return ConversionBehavior::Array;
    else if (decl == ctx.getDictionaryDecl())
      return ConversionBehavior::Dictionary;
    else if (decl == ctx.getSetDecl())
      return ConversionBehavior::Set;
    else if (decl == ctx.getUnsafePointerDecl() ||
             decl == ctx.getUnsafeMutablePointerDecl() ||
             decl == ctx.getAutoreleasingUnsafeMutablePointerDecl())
      return ConversionBehavior::Pointer;

    // These are all generic declarations.
    else if (decl == ctx.getAnyHashableDecl())
      return ConversionBehavior::AnyHashable;
    else if (decl == ctx.getStringDecl())
      return ConversionBehavior::String;
    else if (decl == ctx.getDoubleDecl() ||
             decl == ctx.getCGFloatDecl())
      return ConversionBehavior::Double;
    else if (decl == ctx.getUnsafeRawPointerDecl() ||
             decl == ctx.getUnsafeMutableRawPointerDecl())
      return ConversionBehavior::Pointer;

    return ConversionBehavior::None;
  }

  case TypeKind::Class:
  case TypeKind::DynamicSelf:
    return ConversionBehavior::Class;

  case TypeKind::Enum: {
    auto enumTy = cast<EnumType>(canType);
    if (enumTy->getDecl() == ctx.getOptionalDecl())
      return ConversionBehavior::Optional;

    return ConversionBehavior::None;
  }

  case TypeKind::PrimaryArchetype:
  case TypeKind::PackArchetype:
  case TypeKind::OpaqueTypeArchetype:
  case TypeKind::ExistentialArchetype:
  case TypeKind::ElementArchetype:
    return ConversionBehavior::None;

  case TypeKind::Metatype:
    return ConversionBehavior::Metatype;

  case TypeKind::ExistentialMetatype:
    return ConversionBehavior::ExistentialMetatype;

  case TypeKind::InOut:
    return ConversionBehavior::InOut;

  case TypeKind::LValue:
    return ConversionBehavior::LValue;

  case TypeKind::Tuple: {
    auto tupleTy = cast<TupleType>(canType);
    if (tupleTy->getNumElements() == 0)
      return ConversionBehavior::None;
    if (containsParameterPacks())
      return ConversionBehavior::Unknown;
    return ConversionBehavior::Tuple;
  }

  case TypeKind::Function: {
    if (containsParameterPacks())
      return ConversionBehavior::Unknown;
    return ConversionBehavior::Function;
  }

  case TypeKind::Existential:
    return ConversionBehavior::Existential;

  case TypeKind::Protocol:
  case TypeKind::ProtocolComposition:
  case TypeKind::ParameterizedProtocol:
    // FIXME: Arrange it so that these are always wrapped in an
    // ExistentialType.
    return ConversionBehavior::Existential;

  case TypeKind::Error:
  case TypeKind::Placeholder:
  case TypeKind::Hole:
  case TypeKind::UnboundGeneric:
  case TypeKind::Pack:
  case TypeKind::PackExpansion:
  case TypeKind::PackElement:
  case TypeKind::TypeVariable:
  case TypeKind::GenericTypeParam:
  case TypeKind::DependentMember:
  case TypeKind::Module:
  case TypeKind::Join:
  case TypeKind::Meet:
    return ConversionBehavior::Unknown;

  case TypeKind::WeakStorage:
  case TypeKind::UnownedStorage:
  case TypeKind::UnmanagedStorage:
  case TypeKind::BuiltinTuple:
  case TypeKind::GenericFunction:
  case TypeKind::SILFunction:
  case TypeKind::SILBlockStorage:
  case TypeKind::SILBox:
  case TypeKind::SILMoveOnlyWrapped:
  case TypeKind::SILPack:
  case TypeKind::SILToken:
  case TypeKind::ErrorUnion:
  case TypeKind::Integer:
  case TypeKind::Hidden:
    ABORT([&](llvm::raw_ostream &out) {
      out << "Unusual type spotted in constraint system:\n";
      canType->dump(out);
    });
  }
  llvm_unreachable("covered switch");
}

bool swift::constraints::hasProperSubtypes(Type type) {
  switch (getConversionBehavior(type)) {
  case ConversionBehavior::None:
  case ConversionBehavior::String:
    return false;
  case ConversionBehavior::Array:
    return hasProperSubtypes(type->getArrayElementType());
  case ConversionBehavior::Dictionary: {
    auto pair = ConstraintSystem::isDictionaryType(type);
    return hasProperSubtypes(pair->first) || hasProperSubtypes(pair->second);
  }
  case ConversionBehavior::Set:
    return hasProperSubtypes(*ConstraintSystem::isSetType(type));
  case ConversionBehavior::LValue:
  case ConversionBehavior::InOut:
    // LValueType and InOutType are invariant.
    return false;
  case ConversionBehavior::Class:
  case ConversionBehavior::AnyHashable:
  case ConversionBehavior::Double:
  case ConversionBehavior::Pointer:
  case ConversionBehavior::Optional:
  case ConversionBehavior::Function:
  case ConversionBehavior::Metatype:
  case ConversionBehavior::Tuple:
  case ConversionBehavior::Existential:
  case ConversionBehavior::ExistentialMetatype:
  case ConversionBehavior::Unknown:
    return true;
  }
  llvm_unreachable("covered switch");
}

bool swift::constraints::hasProperSupertypes(Type type) {
  switch (getConversionBehavior(type)) {
  case ConversionBehavior::None:
    if (auto *archetypeType = type->getAs<ArchetypeType>()) {
      // An archetype is a subtype of its superclass.
      if (archetypeType->getSuperclass())
        return true;
    }

    return false;
  case ConversionBehavior::String:
    // Strings convert to pointers.
    return true;
  case ConversionBehavior::Class: {
    if (type->is<DynamicSelfType>())
      return true;

    auto *classDecl = type->getClassDecl();
    return classDecl->getSuperclassDecl();
  }
  case ConversionBehavior::AnyHashable:
    return false;
  case ConversionBehavior::LValue:
    // Every lvalue type is a subtype of its object type.
    return true;
  case ConversionBehavior::InOut:
    // InOutType is a subtype of various pointer types.
    return true;
  case ConversionBehavior::Array:
  case ConversionBehavior::Dictionary:
  case ConversionBehavior::Set:
  case ConversionBehavior::Double:
  case ConversionBehavior::Pointer:
  case ConversionBehavior::Optional:
  case ConversionBehavior::Function:
  case ConversionBehavior::Metatype:
  case ConversionBehavior::Tuple:
  case ConversionBehavior::Existential:
  case ConversionBehavior::ExistentialMetatype:
  case ConversionBehavior::Unknown:
    return true;
  }
  llvm_unreachable("covered switch");
}

static ClassDecl *getBridgedObjCClass(ClassDecl *classDecl) {
  if (auto *attr = classDecl->getAttrs().getAttribute<ObjCBridgedAttr>())
    return attr->getObjCClass();
  return nullptr;
}

static void unwrapTollFreeBridging(Type &lhs, Type &rhs) {
  auto *lhsDecl = lhs->getClassDecl();
  auto *rhsDecl = rhs->getClassDecl();

  if (lhsDecl == nullptr || rhsDecl == nullptr)
    return;

  // Toll-free bridging CF -> ObjC.
  if (lhsDecl->getForeignClassKind() == ClassDecl::ForeignKind::CFType &&
      rhsDecl->getForeignClassKind() != ClassDecl::ForeignKind::CFType) {
    if (auto *lhsBridged = getBridgedObjCClass(lhsDecl)) {
      lhs = lhsBridged->getDeclaredInterfaceType();
      ASSERT(!lhs->hasTypeParameter());
    }

  // Toll-free bridging ObjC -> CF.
  } else if (lhsDecl->getForeignClassKind() != ClassDecl::ForeignKind::CFType &&
             rhsDecl->getForeignClassKind() == ClassDecl::ForeignKind::CFType) {
    if (auto *rhsBridged = getBridgedObjCClass(rhsDecl)) {
      rhs = rhsBridged->getDeclaredInterfaceType();
      ASSERT(!rhs->hasTypeParameter());
    }
  }
}

static bool isCovariantInstanceType(Type t) {
  return t->getClassDecl() ||
         t->is<ArchetypeType>();
}

/// More meaningful overload for when you want a boolean result.
bool swift::constraints::canConvertTo(ConformanceCache &cache,
                                      Type lhs, Type rhs,
                                      GenericSignature sig) {
  return !checkConversion(cache, lhs, rhs, sig);
}

static ConflictReason
checkExtInfoConversion(ConformanceCache &cache,
                       FunctionType *lhsFunc,
                       FunctionType *rhsFunc,
                       AnyFunctionType::ExtInfo lhsInfo,
                       AnyFunctionType::ExtInfo rhsInfo,
                       GenericSignature sig) {
  if (lhsInfo.isNoEscape() && !rhsInfo.isNoEscape())
    return ConflictFlag::FunctionNoEscape;

  if (lhsInfo.isAsync() && !rhsInfo.isAsync())
    return ConflictFlag::FunctionAsync;

  auto lhsThrows = lhsFunc->getEffectiveThrownErrorType();
  auto rhsThrows = rhsFunc->getEffectiveThrownErrorType();
  if (lhsThrows.has_value() && !rhsThrows.has_value()) {
    auto result = isLikelyExactMatch(*lhsThrows,
                                     lhsFunc->getASTContext().getNeverType());
    if (result.has_value() && *result)
      return ConflictFlag::FunctionThrows;
  }

  if (lhsThrows.has_value() && rhsThrows.has_value()) {
    auto reason = checkConversion(cache, *lhsThrows, *rhsThrows, sig);
    if (reason)
      return reason | ConflictFlag::FunctionThrows;
  }

  // FIXME: We can't usefully handle isolation (too complex) or Sendable
  // (depends on preconcurrency context) here.
  return std::nullopt;
}

ConflictReason swift::constraints::checkConversion(ConformanceCache &cache,
                                                   Type lhs, Type rhs,
                                                   GenericSignature sig) {
  if (lhs->isEqual(rhs))
    return std::nullopt;

  auto lhsKind = getConversionBehavior(lhs);
  auto rhsKind = getConversionBehavior(rhs);

  // Conversion between two types with the same conversion behavior.
  if (lhsKind == rhsKind) {
    switch (lhsKind) {
    case ConversionBehavior::None: {
      auto result = isLikelyExactMatch(lhs, rhs);
      if (result.has_value() && !*result)
        return ConflictFlag::Exact;

      break;
    }

    case ConversionBehavior::Class: {
      unwrapTollFreeBridging(lhs, rhs);

      // Unwrap DynamicSelfType.
      Type lhsSelf;
      if (auto *dynamicSelf = lhs->getAs<DynamicSelfType>()) {
        lhsSelf = dynamicSelf->getSelfType();
      }

      Type rhsSelf;
      if (auto *dynamicSelf = rhs->getAs<DynamicSelfType>()) {
        rhsSelf = dynamicSelf->getSelfType();
      }

      // DynamicSelfType-to-DynamicSelfType conversions are exact.
      if (lhsSelf && rhsSelf) {
        auto result = isLikelyExactMatch(lhsSelf, rhsSelf);
        if (result.has_value() && !*result)
          return ConflictFlag::Class;
      }

      // Check for a subclassing relationship.
      if (!isSubclassOf(lhs, rhs))
        return ConflictFlag::Class;

      break;
    }

    case ConversionBehavior::Double:
      // There are only two types with this behavior, and they convert
      // to each other.
      break;

    case ConversionBehavior::String:
      // String converts to String.
      break;

    case ConversionBehavior::AnyHashable:
      // AnyHashable converts to AnyHashable.
      break;

    case ConversionBehavior::Pointer:
      // Too many Pointer-to-Pointer conversions to care about.
      //
      // FIXME: Eventually, the encoding here will be complete though, and this
      // will be used by matchTypes().
      break;

    case ConversionBehavior::Array: {
      // Array-to-Array conversions.
      auto result = checkConversion(cache,
                                    lhs->getArrayElementType(),
                                    rhs->getArrayElementType(), sig);
      if (result)
        return result | ConflictFlag::Array;

      break;
    }
    case ConversionBehavior::Dictionary: {
      // Dictionary-to-Dictionary conversions.
      auto lhsPair = *ConstraintSystem::isDictionaryType(lhs);
      auto rhsPair = *ConstraintSystem::isDictionaryType(rhs);
      auto keyResult = checkConversion(cache,
                                       lhsPair.first,
                                       rhsPair.first, sig);
      if (keyResult)
        return keyResult | ConflictFlag::DictionaryKey;
      auto valueResult = checkConversion(cache,
                                         lhsPair.second,
                                         rhsPair.second, sig);
      if (valueResult)
        return valueResult | ConflictFlag::DictionaryKey;
      break;
    }
    case ConversionBehavior::Set: {
      // Set-to-Set conversions.
      auto lhsElt = *ConstraintSystem::isSetType(lhs);
      auto rhsElt = *ConstraintSystem::isSetType(rhs);

      auto result = checkConversion(cache, lhsElt, rhsElt, sig);
      if (result)
        return result | ConflictFlag::Set;
      break;
    }
    case ConversionBehavior::Optional: {
      // Optional-to-optional conversion.
      auto argObjectType = lhs->getOptionalObjectType();
      auto objectType = rhs->getOptionalObjectType();

      auto result = checkConversion(cache, argObjectType, objectType, sig);
      if (result)
        return result | ConflictFlag::Optional;
      break;
    }
    case ConversionBehavior::Metatype: {
      auto argInstanceType = lhs->getMetatypeInstanceType();
      auto instanceType = rhs->getMetatypeInstanceType();

      if (!isCovariantInstanceType(argInstanceType) ||
          !isCovariantInstanceType(instanceType)) {
        auto result = isLikelyExactMatch(argInstanceType, instanceType);
        if (result.has_value() && !*result)
          return ConflictReason(ConflictFlag::Metatype) | ConflictFlag::Exact;
        break;
      }

      auto result = checkConversion(cache, argInstanceType, instanceType, sig);
      if (result)
        return result | ConflictFlag::Metatype;
      break;
    }
    case ConversionBehavior::Function: {
      auto *lhsFunc = lhs->castTo<FunctionType>();
      auto *rhsFunc = rhs->castTo<FunctionType>();

      auto lhsInfo = lhsFunc->getExtInfo();
      auto rhsInfo = rhsFunc->getExtInfo();
      auto reason = checkExtInfoConversion(cache,
                                           lhsFunc, rhsFunc,
                                           lhsInfo, rhsInfo, sig);
      if (reason)
        return reason;

      // Results are covariant.
      auto result = checkConversion(cache,
                                    lhsFunc->getResult(),
                                    rhsFunc->getResult(),
                                    sig);
      if (result)
        return result | ConflictFlag::FunctionResult;

      auto lhsParams = lhsFunc->getParams();
      auto rhsParams = rhsFunc->getParams();

      // Note: getConversionBehavior() guarantees the function types don't
      // contain any parameter packs, so we may assume their lengths are
      // known.
      if (lhsFunc->getNumParams() != rhsFunc->getNumParams()) {
        auto &ctx = lhsFunc->getASTContext();

        // Handle the "tuple splat" special case.
        if (isSingleTupleParam(rhsParams) &&
            AnyFunctionType::canComposeTuple(lhsParams)) {
          // Implode the left-hand side arguments into a tuple and compare
          // against the right-hand side parameter type.
          auto lhsType = AnyFunctionType::composeTuple(
              ctx,
              lhsParams,
              ParameterFlagHandling::IgnoreNonEmpty);
          auto rhsType = rhsParams[0].getPlainType();

          // Parameters are contravariant.
          auto result = checkConversion(cache, rhsType, lhsType, sig);
          if (result)
            return result | ConflictFlag::FunctionTupleSplat;

          // Success.
          break;

        // In Swift 4 mode, we also accepted a "tuple unsplat" in some
        // cases; see ConstraintSystem::matchFunctionTypes().
        } else if (!ctx.isLanguageModeAtLeast(LanguageMode::v5) &&
                   isSingleTupleParam(lhsParams) &&
                   AnyFunctionType::canComposeTuple(rhsParams)) {
          // Implode the right-hand side parameters into a tuple and
          // compare against the left-hand side argument type.
          auto lhsType = lhsParams[0].getPlainType();
          auto rhsType = AnyFunctionType::composeTuple(
              ctx,
              lhsParams,
              ParameterFlagHandling::IgnoreNonEmpty);

          // Parameters are contravariant.
          auto result = checkConversion(cache, rhsType, lhsType, sig);
          if (result)
            return result | ConflictFlag::FunctionTupleSplat;

          // Success.
          break;
        }

        // Otherwise, it's a conflict.
        return ConflictReason(ConflictFlag::FunctionParamCount);
      }

      // Check each parameter against each argument.
      for (unsigned i : indices(lhsParams)) {
        auto lhsParam = lhsParams[i];
        auto rhsParam = rhsParams[i];

        if (lhsParam.isInOut() != rhsParam.isInOut()) {
          // Only allow inout mismatch if the argument is a type variable
          // that can bind to an inout.
          auto *typeVar = lhsParam.getPlainType()->getAs<TypeVariableType>();
          if (!typeVar || !typeVar->getImpl().canBindToInOut()) {
            return ConflictReason(ConflictFlag::FunctionParamFlags);
          }
        }

        if (lhsParam.isVariadic() != rhsParam.isVariadic())
          return ConflictReason(ConflictFlag::FunctionParamFlags);

        Type paramType;
        if (lhsParam.isInOut() || lhsParam.isVariadic()) {
          auto result = isLikelyExactMatch(lhsParam.getPlainType(),
                                           rhsParam.getPlainType());
          if (result.has_value() && !*result)
            return ConflictReason(ConflictFlag::FunctionParamType);
        } else {
          // Parameters are contravariant.
          auto result = checkConversion(cache,
                                        rhsParam.getPlainType(),
                                        lhsParam.getPlainType(),
                                        sig);
          if (result)
            return result | ConflictFlag::FunctionParamType;
        }
      }

      break;
    }

    case ConversionBehavior::InOut:
    case ConversionBehavior::LValue: {
      // InOut-to-InOut and LValue-to-LValue conversions are invariant.
      auto result = isLikelyExactMatch(
          lhs->getWithoutSpecifierType(),
          rhs->getWithoutSpecifierType());
      if (result.has_value() && !*result)
        return ConflictFlag::Exact;

      break;
    }
    case ConversionBehavior::Tuple: {
      auto *lhsTuple = lhs->castTo<TupleType>();
      auto *rhsTuple = rhs->castTo<TupleType>();

      if (lhsTuple->getNumElements() != rhsTuple->getNumElements())
        return ConflictFlag::TupleArity;

      for (unsigned i : indices(lhsTuple->getElements())) {
        auto lhsElt = lhsTuple->getElementType(i);
        auto rhsElt = rhsTuple->getElementType(i);
        auto result = checkConversion(cache, lhsElt, rhsElt, sig);
        if (result)
          return result | ConflictFlag::TupleElement;
      }

      break;
    }
    case ConversionBehavior::Existential:
      // Existential-to-existential conversions.
      if (!isSubtypeOfExistentialType(lhs, rhs))
        return ConflictFlag::Existential;

      break;
    case ConversionBehavior::ExistentialMetatype:
      // Existential metatype-to-existential metatype conversions.
      if (!isSubtypeOfExistentialType(lhs->getMetatypeInstanceType(),
                                      rhs->getMetatypeInstanceType())) {
        return ConflictFlag::Existential;
      }

      break;
    case ConversionBehavior::Unknown:
      break;
    }

  // Every lvalue type is a subtype of its object type.
  } else if (lhsKind == ConversionBehavior::LValue) {
    if (rhsKind == ConversionBehavior::InOut) {
      // LValue-to-InOut conversions are invariant.
      auto result = isLikelyExactMatch(
          lhs->getWithoutSpecifierType(),
          rhs->getWithoutSpecifierType());
      if (result.has_value() && !*result)
        return ConflictFlag::Exact;

    } else {
      // Attempt LValue-to-RValue conversion.
      return checkConversion(cache, lhs->getWithoutSpecifierType(), rhs, sig);
    }

  // Handle case where the kinds don't match, and we're not converting
  // from an unknown type.
  } else if (lhsKind != ConversionBehavior::Unknown &&
             lhsKind != ConversionBehavior::InOut) {
    switch (rhsKind) {
    case ConversionBehavior::Class: {
      // Protocol metatypes can convert to instances of the Protocol class
      // on Objective-C interop platforms.
      //
      // FIXME: Make this less conservative.
      if (lhsKind == ConversionBehavior::Metatype)
        break;

      // No conversions to DynamicSelfType.
      if (rhs->is<DynamicSelfType>())
        return ConflictFlag::Category;

      // Archetypes, existentials, and dynamic Self can convert to classes.
      if (isSubclassOf(lhs, rhs))
        break;

      // Nothing else converts to a class.
      return ConflictFlag::Category;
    }

    case ConversionBehavior::AnyHashable:
      // FIXME: Check if lhs definitely not Hashable.
      break;

    case ConversionBehavior::Pointer:
      // Array, String, and InOutType convert to pointers.
      if (lhsKind != ConversionBehavior::Array &&
          lhsKind != ConversionBehavior::String &&
          lhsKind != ConversionBehavior::InOut) {
        return ConflictFlag::Category;
      }

      break;

    case ConversionBehavior::Optional: {
      // We have a non-optional on the left. Try value-to-optional.
      auto objectType = rhs->getOptionalObjectType();
      auto result = checkConversion(cache, lhs, objectType, sig);
      if (result)
        return result | ConflictFlag::Optional;

      break;
    }

    case ConversionBehavior::InOut:
    case ConversionBehavior::LValue:
    case ConversionBehavior::None:
    case ConversionBehavior::String:
    case ConversionBehavior::Double:
    case ConversionBehavior::Array:
    case ConversionBehavior::Dictionary:
    case ConversionBehavior::Set:
    case ConversionBehavior::Function:
    case ConversionBehavior::Metatype:
    case ConversionBehavior::Tuple:
      return ConflictFlag::Category;

    case ConversionBehavior::Existential:
      // Concrete-to-existential conversions.
      if (!isSubtypeOfExistentialType(lhs, rhs))
        return ConflictFlag::Existential;

      break;

    case ConversionBehavior::ExistentialMetatype:
      if (lhsKind != ConversionBehavior::Metatype) {
        return ConflictFlag::Category;
      }

      // Concrete metatype-to-existential metatype conversions.
      if (!isSubtypeOfExistentialType(lhs->getMetatypeInstanceType(),
                                      rhs->getMetatypeInstanceType())) {
        return ConflictFlag::Existential;
      }

      break;

    case ConversionBehavior::Unknown:
      break;
    }
  }

  // FIXME: Move this into isLikelyExactMatch()
  if (sig) {
    // Skip this if lhs is a type variable, because then lookupConformance()
    // always returns an abstract conformance for that type.
    if (rhs->isTypeParameter() && !lhs->isTypeVariableOrMember()) {
      bool failed = llvm::any_of(
          sig->getRequiredProtocols(rhs),
          [&](ProtocolDecl *proto) {
            return !cache.checkTransitiveSupertypeConformance(lhs, proto);
          });
      if (failed)
        return ConflictFlag::Conformance;
    }

    if (lhs->isTypeParameter() && !rhs->isTypeVariableOrMember()) {
      bool failed = llvm::any_of(
          sig->getRequiredProtocols(lhs),
          [&](ProtocolDecl *proto) {
            return !cache.checkTransitiveSubtypeConformance(rhs, proto);
          });
      if (failed)
        return ConflictFlag::Conformance;
    }
  }

  LLVM_DEBUG(llvm::dbgs() << "unknown conversion:\n";
             lhs->dump(llvm::dbgs());
             rhs->dump(llvm::dbgs()));
  return std::nullopt;
}

bool swift::constraints::isPossibleSupertypeOfFunctionType(Type type) {
  type = type->lookThroughAllOptionalTypes();

  if (type->isTypeVariableOrMember()) {
    return true;
  } else if (type->is<FunctionType>()) {
    return true;
  } else if (type->isExistentialType()) {
    auto layout = type->getExistentialLayout();

    // Revisit this if functions ever conform to arbitrary protocols!
    if (!layout.containsNonMarkerProtocols() &&
        !layout.getExplicitSuperclassOrProtocolSuperclass())
      return true;
  }

  return false;
}

namespace {
enum class Operation { Join, Meet };
}

static void decomposeConstraintType(Type t,
                                    llvm::SmallSetVector<ProtocolDecl *, 4> &protos,
                                    Type &superclass, bool &anyObject,
                                    InvertibleProtocolSet &invertible) {
  if (auto *protoTy = t->getAs<ProtocolType>()) {
    protos.insert(protoTy->getDecl());
  } else if (auto *paramTy = t->getAs<ParameterizedProtocolType>()) {
    // FIXME: Do something smart with the generic arguments here.
    protos.insert(paramTy->getBaseType()->getDecl());
  } else if (auto *compositionTy = t->getAs<ProtocolCompositionType>()) {
    for (auto memberTy : compositionTy->getMembers()) {
      decomposeConstraintType(memberTy, protos, superclass,
                              anyObject, invertible);
    }

    anyObject |= compositionTy->hasExplicitAnyObject();
    invertible |= compositionTy->getInverses();
  } else if (t->getClassDecl()) {
    superclass = t;
  } else {
    ABORT([&](auto &out) {
      out << "Unknown constraint type:\n";
      t->dump(out);
    });
  }
}

static Type existentialConstraintJoinMeetImpl(
    Operation op, Type lhs, Type rhs) {
  auto &ctx = lhs->getASTContext();

  llvm::SmallSetVector<ProtocolDecl *, 4> lhsProtos;
  Type lhsSuperclass;
  bool lhsAnyObject = false;
  InvertibleProtocolSet lhsInverses;
  decomposeConstraintType(lhs, lhsProtos, lhsSuperclass, lhsAnyObject, lhsInverses);

  llvm::SmallSetVector<ProtocolDecl *, 4> rhsProtos;
  Type rhsSuperclass;
  bool rhsAnyObject = false;
  InvertibleProtocolSet rhsInverses;
  decomposeConstraintType(rhs, rhsProtos, rhsSuperclass, rhsAnyObject, rhsInverses);

  SmallVector<Type, 4> members;
  Type superclass;
  bool anyObject = false;
  InvertibleProtocolSet inverses = lhsInverses;
  if (op == Operation::Join) {
    // Intersect all inherited protocols.
    for (unsigned i = 0, e = lhsProtos.size(); i < e; ++i) {
      for (auto *inherited : lhsProtos[i]->getAllInheritedProtocols()) {
        lhsProtos.insert(inherited);
      }
    }

    for (unsigned i = 0, e = rhsProtos.size(); i < e; ++i) {
      for (auto *inherited : rhsProtos[i]->getAllInheritedProtocols()) {
        rhsProtos.insert(inherited);
      }
    }

    for (auto *proto : lhsProtos) {
      if (proto->getInvertibleProtocolKind())
        continue;
      if (rhsProtos.count(proto))
        members.push_back(proto->getDeclaredInterfaceType());
    }

    // Join the superclass bound.
    if (lhsSuperclass && rhsSuperclass) {
      bool existentialUpperBound = false;
      superclass = subtypeJoin(lhsSuperclass, rhsSuperclass,
                               &existentialUpperBound);

      if (existentialUpperBound)
        superclass = Type();
    } else {
      // Drop the superclass bound.
    }

    anyObject = lhsAnyObject && rhsAnyObject;
    inverses.insertAll(rhsInverses);
  } else {
    // Take the union of all protocols.
    for (auto *proto : lhsProtos) {
      if (proto->getInvertibleProtocolKind())
        continue;
      members.push_back(proto->getDeclaredInterfaceType());
    }
    for (auto *proto : rhsProtos) {
      if (proto->getInvertibleProtocolKind())
        continue;
      if (lhsProtos.count(proto) == 0)
        members.push_back(proto->getDeclaredInterfaceType());
    }

    // Compute the meet of the superclass bound.
    if (lhsSuperclass && rhsSuperclass) {
      bool uninhabited = false;
      superclass = subtypeMeet(lhsSuperclass, rhsSuperclass,
                               &uninhabited);
      if (uninhabited)
        return Type();
    } else if (lhsSuperclass) {
      superclass = lhsSuperclass;
    } else {
      superclass = rhsSuperclass;
    }

    anyObject = lhsAnyObject || rhsAnyObject;
    inverses.intersect(rhsInverses);

    // FIXME: Check for conflicts
  }

  if (superclass)
    members.push_back(superclass);

  if (members.empty() && inverses.empty() && !anyObject)
    return Type();

  return ProtocolCompositionType::get(ctx, members, inverses, anyObject);
}

static Type superclassJoinMeetImpl(Operation op, Type lhs, Type rhs) {
  if (op == Operation::Join) {
    // Try to find a common superclass.
    SmallVector<Type, 2> lhsSuper;

    auto lhsClass = lhs;
    while (lhsClass) {
      lhsSuper.push_back(lhsClass);
      lhsClass = lhsClass->getSuperclass();
    }

    SmallVector<Type, 2> rhsSuper;
    auto rhsClass = rhs;
    while (rhsClass) {
      rhsSuper.push_back(rhsClass);
      rhsClass = rhsClass->getSuperclass();
    }

    std::reverse(lhsSuper.begin(), lhsSuper.end());
    std::reverse(rhsSuper.begin(), rhsSuper.end());

    unsigned i = std::min(lhsSuper.size(), rhsSuper.size());
    while (i > 0) {
      --i;
      auto result = isLikelyExactMatch(lhsSuper[i], rhsSuper[i]);
      ASSERT(result);
      if (*result)
        return lhsSuper[i];
    }
  } else {
    // Check if one is a subclass of the other.
    if (isSubclassOf(lhs, rhs))
      return lhs;
    else if (isSubclassOf(rhs, lhs))
      return rhs;
  }

  return Type();
}

/// Joins or meets the properties of \p lhsInfo and \p rhsInfo that can depend
/// on a type, along with the types they depend on, into \p result. Returns
/// std::nullopt if the result can't be represented.
///
/// Each such property has a least restrictive value, e.g. @Sendable rather than
/// non-Sendable, and a dependent type stands for whether the property has that
/// value.
static std::optional<ASTExtInfoBuilder>
joinMeetTypeDependencies(Operation op, AnyFunctionType::ExtInfo lhsInfo,
                         AnyFunctionType::ExtInfo rhsInfo,
                         ASTExtInfoBuilder result) {
  auto isLeastRestrictive = [](TypeDependenceKind kind,
                               AnyFunctionType::ExtInfo info) {
    switch (kind) {
    case TypeDependenceKind::Sendable:
      return info.isSendable();
    case TypeDependenceKind::ExecutionSemantics:
      return !info.hasCalledAtMostOnceSemantics();
    }
    llvm_unreachable("unhandled kind");
  };

  // While a property depends on a type, it keeps its default value.
  auto setTypeDependency = [&](TypeDependenceKind kind, Type type) {
    switch (kind) {
    case TypeDependenceKind::Sendable:
      result = result.withSendable(false);
      break;
    case TypeDependenceKind::ExecutionSemantics:
      result = result.withExecutionSemantics(std::nullopt);
      break;
    }
    result = result.withTypeDependency(kind, type);
  };

  auto dropTypeDependency = [&](TypeDependenceKind kind,
                                AnyFunctionType::ExtInfo from) {
    switch (kind) {
    case TypeDependenceKind::Sendable:
      result = result.withSendable(from.isSendable());
      break;
    case TypeDependenceKind::ExecutionSemantics:
      result = result.withExecutionSemantics(from.getExecutionSemantics());
      break;
    }
    result = result.withTypeDependency(kind, Type());
  };

  auto joinMeetConcrete = [&](TypeDependenceKind kind) {
    switch (kind) {
    case TypeDependenceKind::Sendable:
      result = result.withSendable(
          op == Operation::Join ? lhsInfo.isSendable() && rhsInfo.isSendable()
                                : lhsInfo.isSendable() || rhsInfo.isSendable());
      break;
    case TypeDependenceKind::ExecutionSemantics: {
      // The join suppresses the invertible protocols that either side does,
      // and the meet those that both sides do.
      auto inverses =
          getSuppressedInvertibleProtocols(lhsInfo.getExecutionSemantics());
      auto rhsInverses =
          getSuppressedInvertibleProtocols(rhsInfo.getExecutionSemantics());
      if (op == Operation::Join)
        inverses.insertAll(rhsInverses);
      else
        inverses.intersect(rhsInverses);
      result = result.withExecutionSemantics(
          getExecutionSemanticsSuppressing(inverses));
      break;
    }
    }
  };

  for (unsigned i = 0; i != NumTypeDependenceKinds; ++i) {
    auto kind = TypeDependenceKind(i);
    auto lhsDep = lhsInfo.getTypeDependencyFor(kind);
    auto rhsDep = rhsInfo.getTypeDependencyFor(kind);

    if (!lhsDep && !rhsDep) {
      joinMeetConcrete(kind);
      continue;
    }

    if (lhsDep && rhsDep) {
      // We cannot represent the meet of two dependent types.
      if (op == Operation::Meet)
        return std::nullopt;

      // A tuple conforms to a protocol iff all of its elements do, so the
      // join has the least restrictive value iff both dependent types give it.
      TupleTypeElt elts[] = {lhsDep, rhsDep};
      setTypeDependency(kind, TupleType::get(elts, lhsDep->getASTContext()));
      continue;
    }

    // The join keeps the dependence if the other side has the least
    // restrictive value, and the meet if it doesn't. Otherwise, the other
    // side's value is the result.
    auto otherInfo = lhsDep ? rhsInfo : lhsInfo;
    if (isLeastRestrictive(kind, otherInfo) == (op == Operation::Join))
      setTypeDependency(kind, lhsDep ? lhsDep : rhsDep);
    else
      dropTypeDependency(kind, otherInfo);
  }

  return result;
}

static std::optional<AnyFunctionType::ExtInfo>
extInfoJoinMeetImpl(Operation op,
                    AnyFunctionType::ExtInfo lhsInfo,
                    AnyFunctionType::ExtInfo rhsInfo) {
  bool noEscape, throwing, async;
  Type thrownError;

  // Concurrency is too hard to reason about here.
  if (lhsInfo.getIsolation() != rhsInfo.getIsolation())
    return std::nullopt;

  if (op == Operation::Join) {
    noEscape = lhsInfo.isNoEscape() || rhsInfo.isNoEscape();
    async = lhsInfo.isAsync() || rhsInfo.isAsync();

    throwing = lhsInfo.isThrowing() || rhsInfo.isThrowing();
    if (throwing) {
      // Join is only typed-throws if both functions are typed throws.
      auto lhsThrownError = lhsInfo.getThrownError();
      auto rhsThrownError = rhsInfo.getThrownError();
      if (lhsThrownError && rhsThrownError) {
        auto result = isLikelyExactMatch(lhsThrownError, rhsThrownError);
        if (result && *result)
          thrownError = lhsThrownError;
      }
    }
  } else {
    noEscape = lhsInfo.isNoEscape() && rhsInfo.isNoEscape();
    async = lhsInfo.isAsync() && rhsInfo.isAsync();

    throwing = lhsInfo.isThrowing() && rhsInfo.isThrowing();
    if (throwing) {
      auto lhsThrownError = lhsInfo.getThrownError();
      auto rhsThrownError = rhsInfo.getThrownError();

      // Meet is typed-throws if at least one is typed throws.
      if (!lhsThrownError) {
        thrownError = rhsThrownError;
      } else if (!rhsThrownError) {
        thrownError = lhsThrownError;
      } else {
        bool uninhabited = false;
        thrownError = subtypeMeet(lhsThrownError, rhsThrownError,
                                  &uninhabited);
        if (uninhabited) {
          throwing = false;
          thrownError = Type();
        }
      }
    }
  }

  // FIXME: Implement everything else!
  auto result = lhsInfo.intoBuilder()
                    .withNoEscape(noEscape)
                    .withThrows(throwing, thrownError)
                    .withAsync(async);

  auto combined = joinMeetTypeDependencies(op, lhsInfo, rhsInfo, result);
  if (!combined)
    return std::nullopt;
  return combined->build();
}

static Type subtypeJoinMeetImpl(Operation op, Type lhs, Type rhs,
                                bool *failed) {
  if (lhs->isEqual(rhs))
    return lhs;

  auto fail = [&]() -> Type {
    *failed = true;
    auto &ctx = lhs->getASTContext();
    if (op == Operation::Join)
      return ctx.getAnyExistentialType();
    return ctx.getNeverType();
  };

  auto unknown = [&]() -> Type {
    auto &ctx = lhs->getASTContext();
    if (op == Operation::Join)
      return ctx.TheJoinType;
    return ctx.TheMeetType;
  };

  auto rec = [&](Type lhs, Type rhs) -> Type {
    return subtypeJoinMeetImpl(op, lhs, rhs, failed);
  };

  auto lhsKind = getConversionBehavior(lhs);
  auto rhsKind = getConversionBehavior(rhs);

  if (lhsKind == ConversionBehavior::Unknown ||
      rhsKind == ConversionBehavior::Unknown)
    return unknown();

  if (lhsKind == rhsKind) {
    switch (lhsKind) {
    case ConversionBehavior::String:
    case ConversionBehavior::AnyHashable:
      ASSERT(false && "Already handled above");
      break;

    case ConversionBehavior::None: {
      // These are either singleton types, or they're invariant.
      auto result = isLikelyExactMatch(lhs, rhs);
      if (result && !*result)
        return fail();
      if (!lhs->hasTypeVariable())
        return lhs;
      return rhs;
    }

    case ConversionBehavior::LValue:
    case ConversionBehavior::InOut: {
      // These are invariant.
      auto result = isLikelyExactMatch(lhs->getWithoutSpecifierType(),
                                       rhs->getWithoutSpecifierType());
      if (result && !*result)
        return fail();
      if (!lhs->hasTypeVariable())
        return lhs;
      return rhs;
    }

    case ConversionBehavior::Class: {
      unwrapTollFreeBridging(lhs, rhs);

      auto result = superclassJoinMeetImpl(op, lhs, rhs);
      if (result)
        return result;

      return fail();
    }

    case ConversionBehavior::Array: {
      auto result = rec(lhs->getArrayElementType(),
                        rhs->getArrayElementType());
      return ArraySliceType::get(result);
    }

    case ConversionBehavior::Dictionary: {
      auto lhsPair = ConstraintSystem::isDictionaryType(lhs);
      auto rhsPair = ConstraintSystem::isDictionaryType(rhs);

      auto keyResult = rec(lhsPair->first, rhsPair->first);
      auto valueResult = rec(lhsPair->second, rhsPair->second);

      // Dictionary requires 'Key: Hashable'. For example, if B and C are
      // Hashable subclasses of a class A that is not Hashable, then
      // [B: V] join [C: V] is not [A: V].
      if (op == Operation::Join && isKnownNonHashable(keyResult))
        return fail();

      return DictionaryType::get(keyResult, valueResult);
    }

    case ConversionBehavior::Set: {
      auto lhsElt = *ConstraintSystem::isSetType(lhs);
      auto rhsElt = *ConstraintSystem::isSetType(rhs);

      auto result = rec(lhsElt, rhsElt);

      // Set requires 'Element: Hashable'. For example, Int join String is
      // Any, and Set<Any> is not a valid type.
      if (op == Operation::Join && isKnownNonHashable(result))
        return fail();

      auto &ctx = lhs->getASTContext();
      return NominalType::get(ctx.getSetDecl(), Type(), result, ctx);
    }

    case ConversionBehavior::Double:
      // Double join CGFloat = Double
      // Double meet CGFloat = Double
      if (lhs->isDouble())
        return lhs;
      ASSERT(lhs->isCGFloat() && rhs->isDouble());
      return rhs;

    case ConversionBehavior::Pointer:
      // FIXME
      return fail();

    case ConversionBehavior::Optional: {
      auto result = rec(lhs->getOptionalObjectType(),
                        rhs->getOptionalObjectType());
      return OptionalType::get(result);
    }

    case ConversionBehavior::Function: {
      auto *lhsFunc = lhs->castTo<FunctionType>();
      auto *rhsFunc = rhs->castTo<FunctionType>();

      // Note: getConversionBehavior() guarantees the function types don't
      // contain any parameter packs, so we may assume their lengths are
      // known.
      if (lhsFunc->getNumParams() != rhsFunc->getNumParams())
        return fail();

      auto result = rec(lhsFunc->getResult(), rhsFunc->getResult());

      SmallVector<AnyFunctionType::Param, 4> params;

      for (unsigned i : indices(lhsFunc->getParams())) {
        auto lhsParam = lhsFunc->getParams()[i];
        auto rhsParam = rhsFunc->getParams()[i];

        if (lhsParam.getParameterFlags() != rhsParam.getParameterFlags() ||
            lhsParam.getAccessScope() != rhsParam.getAccessScope())
          return fail();

        Type paramType;
        if (lhsParam.isInOut() || lhsParam.isVariadic()) {
          auto result = isLikelyExactMatch(lhsParam.getPlainType(),
                                           rhsParam.getPlainType());
          if (!result)
            return fail();
          if (!*result)
            return fail();

          paramType = lhsParam.getPlainType();
        } else if (op == Operation::Join) {
          bool uninhabited = false;
          paramType = subtypeMeet(lhsParam.getPlainType(),
                                  rhsParam.getPlainType(),
                                  &uninhabited);
          if (uninhabited)
            return fail();
        } else {
          bool existentialUpperBound = false;
          paramType = subtypeJoin(lhsParam.getPlainType(),
                                  rhsParam.getPlainType(),
                                  &existentialUpperBound);
          if (existentialUpperBound)
            return fail();
        }

        params.push_back(lhsParam.withType(paramType));
      }

      if (lhsFunc->getNumYields() != rhsFunc->getNumYields())
        return fail();

      SmallVector<AnyFunctionType::Yield, 4> yields;
      for (unsigned i : indices(lhsFunc->getYields())) {
        auto lhsYield = lhsFunc->getYields()[i];
        auto rhsYield = rhsFunc->getYields()[i];

        if (lhsYield.getFlags() != rhsYield.getFlags())
          return fail();
        
        Type yieldType;
        if (lhsYield.isInOut()) {
          ASSERT(rhsYield.isInOut());
          auto result = isLikelyExactMatch(lhsYield.getType(),
                                           rhsYield.getType());
          if (!result)
            return fail();
          if (!*result)
            return fail();

          yieldType = lhsYield.getType();
        } else if (op == Operation::Join) {
          bool uninhabited = false;
          yieldType = subtypeMeet(lhsYield.getType(),
                                  rhsYield.getType(),
                                  &uninhabited);
          if (uninhabited)
            return fail();
        } else {
          bool existentialUpperBound = false;
          yieldType = subtypeJoin(lhsYield.getType(),
                                  rhsYield.getType(),
                                  &existentialUpperBound);
          if (existentialUpperBound)
            return fail();
        }

        yields.push_back(lhsYield.withType(yieldType));
      }
      
      auto extInfo = extInfoJoinMeetImpl(op,
                                         lhsFunc->getExtInfo(),
                                         rhsFunc->getExtInfo());
      if (!extInfo.has_value())
        return fail();

      return FunctionType::get(params, yields, result, *extInfo);
    }

    case ConversionBehavior::Metatype: {
      auto lhsInstance = lhs->getMetatypeInstanceType();
      auto rhsInstance = rhs->getMetatypeInstanceType();

      Type result;
      if (!isCovariantInstanceType(lhsInstance) ||
          !isCovariantInstanceType(rhsInstance)) {
        result = fail();
      } else {
        result = rec(lhsInstance, rhsInstance);
      }

      if (auto *existentialTy = result->getAs<ExistentialType>())
        return ExistentialMetatypeType::get(existentialTy->getConstraintType());
      return MetatypeType::get(result);
    }

    case ConversionBehavior::Tuple: {
      auto *lhsTuple = lhs->castTo<TupleType>();
      auto *rhsTuple = rhs->castTo<TupleType>();

      // Note: getConversionBehavior() guarantees the tuples don't contain
      // any parameter packs, so we may assume their lengths are known.
      if (lhsTuple->getNumElements() != rhsTuple->getNumElements())
        return fail();

      bool lhsLabels = llvm::any_of(lhsTuple->getElements(),
                                    [&](TupleTypeElt elt) -> bool {
                                      return elt.hasName();
                                    });
      bool rhsLabels = llvm::any_of(rhsTuple->getElements(),
                                    [&](TupleTypeElt elt) -> bool {
                                      return elt.hasName();
                                    });

      SmallVector<TupleTypeElt, 2> elts;
      for (unsigned i : indices(lhsTuple->getElements())) {
        auto &lhsElt = lhsTuple->getElement(i);
        auto &rhsElt = rhsTuple->getElement(i);
        auto result = rec(lhsElt.getType(), rhsElt.getType());
        if (lhsLabels && rhsLabels)
          elts.emplace_back(result, lhsElt.getName());
        else
          elts.emplace_back(result);
      }

      return TupleType::get(elts, lhs->getASTContext());
    }

    case ConversionBehavior::Existential: {
      // FIXME: Arrange it so that we don't see bare constraint types here.
      if (auto *lhsExistential = lhs->getAs<ExistentialType>())
        lhs = lhsExistential->getConstraintType();
      if (auto *rhsExistential = rhs->getAs<ExistentialType>())
        rhs = rhsExistential->getConstraintType();

      auto result = existentialConstraintJoinMeetImpl(op, lhs, rhs);
      if (!result)
        return fail();
      if (result->getClassDecl())
        return result;
      ASSERT(!result->is<ExistentialType>());
      return ExistentialType::get(result);
    }

    case ConversionBehavior::ExistentialMetatype: {
      Type lhsConstraint = lhs->castTo<ExistentialMetatypeType>()->getInstanceType();
      Type rhsConstraint = rhs->castTo<ExistentialMetatypeType>()->getInstanceType();
      auto result = existentialConstraintJoinMeetImpl(
          op, lhsConstraint, rhsConstraint);
      if (!result)
        return fail();
      if (result->getClassDecl())
        return MetatypeType::get(result);
      ASSERT(!result->is<ExistentialType>());
      return ExistentialMetatypeType::get(result);
    }

    case ConversionBehavior::Unknown:
      ASSERT(false && "Handled above");
    }
  }

  // The join and meet operations are symmetric.
  auto either = [&](ConversionBehavior kind) {
    if (lhsKind == kind) {
      return true;
    } else if (rhsKind == kind) {
      std::swap(lhs, rhs);
      std::swap(lhsKind, rhsKind);
      return true;
    } else {
      return false;
    }
  };

  if (either(ConversionBehavior::LValue)) {
    // @lvalue X join Y = X join Y
    // @lvalue X meet Y = @lvalue X if X is a subtype of Y, otherwise uninhabited
    if (op == Operation::Join) {
      return rec(lhs->getWithoutSpecifierType(), rhs);
    } else {
      auto rvalueTy = rec(lhs->getWithoutSpecifierType(), rhs);
      auto result = isLikelyExactMatch(lhs->getWithoutSpecifierType(), rvalueTy);
      if (result && !*result)
        return fail();
      return lhs;
    }
  }

  if (either(ConversionBehavior::Class)) {
    if (rhsKind == ConversionBehavior::None &&
        rhs->is<ArchetypeType>()) {
      // If T has a superclass bound D:
      //
      // C join T = C join D
      // C meet T = T if C is a superclass of D, otherwise uninhabited
      if (op == Operation::Join) {
        auto superclassTy = rhs->getSuperclass();
        if (!superclassTy)
          return fail();
        return rec(lhs, superclassTy);
      } else {
        if (!isSubclassOf(rhs, lhs))
          return fail();
        return rhs;
      }
    }
  }

  if (either(ConversionBehavior::AnyHashable)) {
    if (rhsKind == ConversionBehavior::Optional &&
        rhs->getOptionalObjectType()->isAnyHashable()) {
      // Special case.
      //
      // AnyHashable join AnyHashable? = AnyHashable?
      // AnyHashable meet AnyHashable? = AnyHashable
      if (op == Operation::Join)
        return rhs;
      return lhs;
    }

    // If T conforms to Hashable:
    //
    // AnyHashable join T = AnyHashable
    // AnyHashable meet T = T
    auto &ctx = rhs->getASTContext();
    auto *hashableProto = ctx.getProtocol(KnownProtocolKind::Hashable);
    if (!hashableProto)
      return fail();
    if (!lookupConformance(rhs, hashableProto))
      return fail();
    if (op == Operation::Join)
      return lhs;
    else
      return rhs;
  }

  if (either(ConversionBehavior::Existential)) {
    if (op == Operation::Join) {
      // Incomplete implementation.
      //
      // FIXME: Delete requirements concrete type doesn't satisfy, and form new
      // existential.
      if (isSubtypeOfExistentialType(rhs, lhs))
        return lhs;

      if (auto superclassTy = lhs->getSuperclass())
        return rec(superclassTy, rhs);
    } else {
      if (isSubtypeOfExistentialType(rhs, lhs))
        return rhs;
    }
  }

  if (either(ConversionBehavior::ExistentialMetatype)) {
    if (rhs->is<MetatypeType>()) {
      auto lhsInstance = lhs->getMetatypeInstanceType();
      auto rhsInstance = rhs->getMetatypeInstanceType();

      if (op == Operation::Join) {
        // Incomplete implementation.
        //
        // FIXME: Delete requirements concrete type doesn't satisfy, and form new
        // existential.
        if (isSubtypeOfExistentialType(rhsInstance, lhsInstance))
          return lhs;

        if (auto superclassTy = lhsInstance->getSuperclass()) {
          return rec(MetatypeType::get(superclassTy), rhs);
        }
      } else {
        if (isSubtypeOfExistentialType(rhsInstance, lhsInstance))
          return rhs;
      }
    }
  }

  if (either(ConversionBehavior::Optional)) {
    // U join Optional<T> = Optional<T join U>
    // U meet Optional<T> = T meet U
    auto joined = rec(lhs->getOptionalObjectType(), rhs);
    if (op == Operation::Join)
      return OptionalType::get(joined);
    else
      return joined;
  }

  return fail();
}

bool swift::constraints::isKnownNonHashable(Type type) {
  if (type->hasTypeVariable() || type->hasTypeParameter() ||
      type->hasJoinOrMeet() || type->hasError())
    return false;

  return !TypeChecker::conformsToKnownProtocol(
      type, KnownProtocolKind::Hashable, /*allowMissing=*/false);
}

Type swift::constraints::subtypeJoin(Type lhs, Type rhs,
                                     bool *existentialUpperBound) {
  return subtypeJoinMeetImpl(Operation::Join, lhs, rhs,
                             existentialUpperBound);
}

Type swift::constraints::subtypeMeet(Type lhs, Type rhs,
                                     bool *uninhabited) {
  return subtypeJoinMeetImpl(Operation::Meet, lhs, rhs,
                             uninhabited);
}

/// This could almost use Type::transformWithPosition(), however that would give
/// us no way to construct the correct locator.
static Type openTypeJoinsAndMeetsRec(ConstraintSystem &cs, Type type,
                                     ConstraintLocatorBuilder locator,
                                     bool allowNoEscape) {
  auto rec = [&](Type type, LocatorPathElt elt,
                 bool allowNoEscape = false,
                 std::optional<LocatorPathElt> secondElt = std::nullopt) -> Type {
    if (!type->hasJoinOrMeet())
      return type;

    auto subLocator = locator.withPathElement(elt);
    return openTypeJoinsAndMeetsRec(cs, type,
                                    (secondElt.has_value()
                                     ? subLocator.withPathElement(*secondElt)
                                     : subLocator),
                                    allowNoEscape);
  };

  if (type->is<MeetType>() || type->is<JoinType>()) {
    unsigned options = TVO_PrefersSubtypeBinding | TVO_CanBindToHole;
    if (allowNoEscape)
      options |= TVO_CanBindToNoEscape;
    return cs.createTypeVariable(cs.getConstraintLocator(locator), options);
  }

  switch (getConversionBehavior(type)) {
  case ConversionBehavior::Optional: {
    auto result = rec(type->getOptionalObjectType(),
                      ConstraintLocator::OptionalPayload);
    return OptionalType::get(result);
  }

  case ConversionBehavior::Array: {
    auto *boundTy = type->castTo<StructType>();
    auto result = rec(boundTy->getGenericArgs()[0],
                      LocatorPathElt::GenericArgument(0));
    return ArraySliceType::get(result);
  }

  case ConversionBehavior::Dictionary: {
    auto *boundTy = type->castTo<StructType>();
    auto keyTy = rec(boundTy->getGenericArgs()[0],
                     LocatorPathElt::GenericArgument(0));
    auto valueTy = rec(boundTy->getGenericArgs()[1],
                       LocatorPathElt::GenericArgument(1));
    return DictionaryType::get(keyTy, valueTy);
  }

  case ConversionBehavior::Set: {
    auto *boundTy = type->castTo<StructType>();
    auto eltTy = rec(boundTy->getGenericArgs()[0],
                     LocatorPathElt::GenericArgument(0));

    auto &ctx = cs.getASTContext();
    return NominalType::get(ctx.getSetDecl(), Type(), eltTy, ctx);
  }

  case ConversionBehavior::Function: {
    auto *funcTy = type->castTo<FunctionType>();

    auto result = rec(funcTy->getResult(),
                      ConstraintLocator::FunctionResult);

    SmallVector<AnyFunctionType::Param, 4> params;
    for (unsigned i : indices(funcTy->getParams())) {
      // Note: This is the only spot where allowNoEscape is true.
      const auto &param = funcTy->getParams()[i];
      auto paramType = rec(param.getPlainType(),
                           LocatorPathElt::FunctionArgument(),
                           /*allowNoEscape=*/true,
                           LocatorPathElt::TupleElement(i));
      params.push_back(param.withType(paramType));
    }

    SmallVector<AnyFunctionType::Yield, 1> yields;
    for (unsigned i : indices(funcTy->getYields())) {
      const auto &yield = funcTy->getYields()[i];
      auto yieldType = rec(yield.getType(),
                           LocatorPathElt::FunctionYield(),
                           /*allowNoEscape=*/false,
                           LocatorPathElt::TupleElement(i));
      yields.push_back(yield.withType(yieldType));
    }

    return FunctionType::get(params, yields, result, funcTy->getExtInfo());
  }

  case ConversionBehavior::Metatype: {
    auto instanceTy = rec(type->getMetatypeInstanceType(),
                          ConstraintLocator::InstanceType);
    return MetatypeType::get(instanceTy);
  }

  case ConversionBehavior::Tuple: {
    auto *tupleTy = type->castTo<TupleType>();

    SmallVector<TupleTypeElt, 2> elts;
    for (unsigned i : indices(tupleTy->getElements())) {
      const auto &elt = tupleTy->getElement(i);
      auto eltTy = rec(elt.getType(),
                       LocatorPathElt::TupleElement(i));
      elts.emplace_back(eltTy, elt.getName());
    }

    return TupleType::get(elts, cs.getASTContext());
  }

  default:
    ASSERT(!type->hasJoinOrMeet() && "Don't expect to see variance here");
    return type;
  }
}

/// Replace JoinType and MeetType with fresh type variables.
Type swift::constraints::openTypeJoinsAndMeets(ConstraintSystem &cs, Type type,
                                               ConstraintLocator *locator) {
  if (!type->hasJoinOrMeet())
    return type;

  // These should never appear at the top level, or we'll enter an infinite loop.
  ASSERT(!type->is<JoinType>() && !type->is<MeetType>());

  return openTypeJoinsAndMeetsRec(cs, type, locator, /*allowNoEscape=*/false);
}

bool swift::constraints::isPackExpansionType(Type type) {
  if (type->is<PackExpansionType>())
    return true;

  if (auto *typeVar = type->getAs<TypeVariableType>())
    return typeVar->getImpl().isPackExpansion();

  return false;
}

/// Check whether given parameter list represents a single tuple
/// or type variable which could be later resolved to tuple.
/// This is useful for SE-0110 related fixes in `matchFunctionTypes`.
bool swift::constraints::isSingleTupleParam(ArrayRef<AnyFunctionType::Param> params) {
  if (params.size() != 1)
    return false;

  const auto &param = params.front();
  if ((param.isVariadic() || isPackExpansionType(param.getPlainType())) ||
      param.isInOut() || param.hasLabel() || param.isIsolated())
    return false;

  auto paramType = param.getPlainType();

  // Support following case which was allowed until 5:
  //
  // func bar(_: (Int, Int) -> Void) {}
  // let foo: ((Int, Int)?) -> Void = { _ in }
  //
  // bar(foo) // Ok
  if (!paramType->getASTContext().isLanguageModeAtLeast(LanguageMode::v5))
    paramType = paramType->lookThroughAllOptionalTypes();

  // Parameter type should either a tuple or something that can become a
  // tuple later on. Note that type parameters can appear here when we're
  // called from disjunction selection to compare a function argument
  // type against an unopened overload's parameter type.
  return (paramType->is<TupleType>() ||
          paramType->isTypeVariableOrMember() ||
          paramType->isTypeParameter());
}

void swift::constraints::simple_display(llvm::raw_ostream &out,
                                        ConflictReason reason) {
  if (!reason)
    return;

  out << "conflict:";

  if (reason.contains(ConflictFlag::Category))
    out << " category";
  if (reason.contains(ConflictFlag::Exact))
    out << " exact";
  if (reason.contains(ConflictFlag::Class))
    out << " class";
  if (reason.contains(ConflictFlag::Metatype))
    out << " metatype";
  if (reason.contains(ConflictFlag::Array))
    out << " array";
  if (reason.contains(ConflictFlag::DictionaryKey))
    out << " dictionary_key";
  if (reason.contains(ConflictFlag::DictionaryValue))
    out << " dictionary_value";
  if (reason.contains(ConflictFlag::Set))
    out << " set";
  if (reason.contains(ConflictFlag::Optional))
    out << " optional";
  if (reason.contains(ConflictFlag::Conformance))
    out << " conformance";
  if (reason.contains(ConflictFlag::TupleArity))
    out << " tuple_arity";
  if (reason.contains(ConflictFlag::TupleElement))
    out << " tuple_element";
  if (reason.contains(ConflictFlag::Existential))
    out << " existential";
  if (reason.contains(ConflictFlag::FunctionResult))
    out << " function_result";
  if (reason.contains(ConflictFlag::FunctionParamCount))
    out << " function_param_count";
  if (reason.contains(ConflictFlag::FunctionParamFlags))
    out << " function_param_flags";
  if (reason.contains(ConflictFlag::FunctionParamType))
    out << " function_param_type";
  if (reason.contains(ConflictFlag::FunctionNoEscape))
    out << " function_no_escape";
  if (reason.contains(ConflictFlag::FunctionAsync))
    out << " function_async";
  if (reason.contains(ConflictFlag::FunctionThrows))
    out << " function_throws";
  if (reason.contains(ConflictFlag::FunctionSendable))
    out << " function_sendable";
  if (reason.contains(ConflictFlag::FunctionTupleSplat))
    out << " function_tuple_splat";
}
