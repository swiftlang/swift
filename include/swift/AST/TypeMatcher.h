//===--- TypeMatcher.h - Recursive Type Matcher -----------------*- C++ -*-===//
//
// This source file is part of the Swift.org open source project
//
// Copyright (c) 2014 - 2026 Apple Inc. and the Swift project authors
// Licensed under Apache License v2.0 with Runtime Library Exception
//
// See https://swift.org/LICENSE.txt for license information
// See https://swift.org/CONTRIBUTORS.txt for the list of Swift project authors
//
//===----------------------------------------------------------------------===//
//
// This file defines TypeMatcher, which performs a structural match between
// two types, calling out differences for subclasses to process specifically.
//
//===----------------------------------------------------------------------===//

#ifndef SWIFT_AST_TYPE_MATCHER_H
#define SWIFT_AST_TYPE_MATCHER_H

#include "swift/AST/CanTypeVisitor.h"
#include "swift/AST/SILLayout.h"
#include "swift/AST/Types.h"

namespace swift {

/// Recursively match the structure of two types, calling out those places
/// where the types are not structurally identical and allowing the
/// implementing subclass to take specific actions in response to such
/// mismatches.
///
/// Subclasses must implement the 'mismatch' method, which will be called when
/// a mismatch between the two given types is detected:
///
/// \code
/// bool mismatch(TypeBase *firstType, TypeBase *secondType,
///               Type sugaredFirstType);
/// /\endcode
///
/// The 'mismatch' function should return true to indicate that matching
/// should continue, or false to indicate that matching should exit early.
template<typename ImplClass>
class TypeMatcher {
public:
  enum class Position : uint8_t {
    Type,
    Shape
  };

  bool mismatch(TypeBase *firstType, TypeBase *secondType,
                Type sugaredFirstType) {
    return true;
  }

private:
  class MatchVisitor : public CanTypeVisitor<MatchVisitor, bool, Type, Type> {
    using Base = CanTypeVisitor<MatchVisitor, bool, Type, Type>;
    TypeMatcher &Matcher;

  public:
    MatchVisitor(TypeMatcher &matcher) : Matcher(matcher) { }

    /// Dispatch to the derived class.
    bool mismatch(Type firstType, Type secondType,
                  Type sugaredFirstType) {
      return Matcher.asDerived().mismatch(firstType.getPointer(),
                                          secondType.getPointer(),
                                          sugaredFirstType);
    }

    bool visit(CanType firstType, Type secondType, Type sugaredFirstType) {
      if (firstType->getKind() != secondType->getDesugaredType()->getKind())
        return mismatch(firstType, secondType, sugaredFirstType);

      return Base::visit(firstType, secondType, sugaredFirstType);
    }

#define TRIVIAL_CASE(TheType)                                              \
      bool visit##TheType(Can##TheType firstType, Type secondType,         \
                          Type sugaredFirstType) {                         \
        /* If the types match, continue. */                                \
        if (firstType->isEqual(secondType))                                \
          return true;                                                     \
                                                                           \
        /* Otherwise, let the derived class deal with the mismatch. */     \
        return mismatch(firstType, secondType, sugaredFirstType);          \
      }

    TRIVIAL_CASE(ErrorType)
    TRIVIAL_CASE(BuiltinIntegerType)
    TRIVIAL_CASE(BuiltinFloatType)
    TRIVIAL_CASE(BuiltinVectorType)
    TRIVIAL_CASE(BuiltinUnboundGenericType)
    TRIVIAL_CASE(BuiltinGenericType)
    TRIVIAL_CASE(IntegerType)
    TRIVIAL_CASE(HiddenType)
    TRIVIAL_CASE(ModuleType)
#define SINGLETON_TYPE(SHORT_ID, ID) TRIVIAL_CASE(ID##Type)
#include "swift/AST/TypeNodes.def"

#undef TRIVIAL_CASE

    bool visitTupleType(CanTupleType firstTuple, Type secondType,
                        Type sugaredFirstType) {
      auto secondTuple = secondType->castTo<TupleType>();
      auto sugaredFirstTuple = sugaredFirstType->getAs<TupleType>();
      if (firstTuple->getNumElements() != secondTuple->getNumElements())
        return mismatch(firstTuple, secondTuple, sugaredFirstType);

      for (unsigned i = 0, n = firstTuple->getNumElements(); i != n; ++i) {
        const auto &firstElt = firstTuple->getElements()[i];
        const auto &secondElt = secondTuple->getElements()[i];

        if (firstElt.getName() != secondElt.getName()) {
          return mismatch(firstTuple, secondTuple, sugaredFirstType);
        }

        // Recurse on the tuple elements.
        if (!this->visit(firstTuple.getElementType(i), secondElt.getType(),
                         sugaredFirstTuple->getElementType(i)))
          return false;
      }

      return true;
    }

    bool visitSILPackType(CanSILPackType firstPack, Type secondType,
                          Type sugaredFirstType) {
      auto secondPack = secondType->castTo<SILPackType>();
      if (firstPack->getNumElements() != secondPack->getNumElements())
        return mismatch(firstPack, secondPack, sugaredFirstType);

      for (auto [firstElt, secondElt] : llvm::zip(firstPack->getElementTypes(),
                                                  secondPack->getElementTypes())) {
        // Recurse on the pack elements.  There's no need to preserve
        // sugar for SIL types.
        if (!this->visit(firstElt, secondElt, firstElt))
          return false;
      }

      return true;
    }

    bool visitPackType(CanPackType firstPack, Type secondType,
                       Type sugaredFirstType) {
      auto secondPack = secondType->castTo<PackType>();
      auto sugaredFirstPack = sugaredFirstType->getAs<PackType>();
      if (firstPack->getNumElements() != secondPack->getNumElements())
        return mismatch(firstPack, secondPack, sugaredFirstType);

      for (unsigned i = 0, n = firstPack->getNumElements(); i != n; ++i) {
        Type secondElt = secondPack->getElementType(i);

        // Recurse on the pack elements.
        if (!this->visit(firstPack.getElementType(i), secondElt,
                         sugaredFirstPack->getElementType(i)))
          return false;
      }

      return true;
    }

    bool visitPackExpansionType(CanPackExpansionType firstPE, Type secondType,
                                Type sugaredFirstType) {
      auto secondExpansion = secondType->castTo<PackExpansionType>();
      if (!this->visit(firstPE.getPatternType(),
                       secondExpansion->getPatternType(),
                       sugaredFirstType->castTo<PackExpansionType>()
                         ->getPatternType())) {
        return false;
      }

      Matcher.asDerived().pushPosition(Position::Shape);
      if (!this->visit(firstPE.getCountType(),
                       secondExpansion->getCountType(),
                       sugaredFirstType->castTo<PackExpansionType>()
                         ->getCountType())) {
        return false;
      }
      Matcher.asDerived().popPosition(Position::Shape);

      return true;
    }

    bool visitPackElementType(CanPackElementType firstElement, Type secondType,
                              Type sugaredFirstType) {
      auto secondElement = secondType->castTo<PackElementType>();
      return this->visit(firstElement.getPackType(),
                         secondElement->getPackType(),
                         sugaredFirstType->castTo<PackElementType>()
                           ->getPackType());
    }

    bool visitReferenceStorageType(CanReferenceStorageType firstStorage,
                                   Type secondType, Type sugaredFirstType) {
      auto secondStorage = secondType->castTo<ReferenceStorageType>();
      return this->visit(firstStorage.getReferentType(),
                         secondStorage->getReferentType(),
                         sugaredFirstType->castTo<ReferenceStorageType>()
                           ->getReferentType());
    }

    bool visitNominalType(CanNominalType firstNominal,
                          Type secondType, Type sugaredFirstType) {
      auto secondNominal = secondType->castTo<NominalType>();
      if (!Matcher.asDerived().areSameNominalTypeDecl(
          firstNominal->getDecl(), secondNominal->getDecl())) {
        return mismatch(firstNominal, secondNominal, sugaredFirstType);
      }

      auto sugaredFirstNominal = sugaredFirstType->castTo<NominalType>();
      if (auto firstParent = firstNominal.getParent()) {
        if (!this->visit(firstParent,
                         secondNominal->getParent(),
                         sugaredFirstNominal->getParent()))
          return false;
      }

      if (firstNominal->getGenericArgs().size() !=
          secondNominal->getGenericArgs().size()) {
        return mismatch(firstNominal, secondNominal, sugaredFirstType);
      }

      for (unsigned i = 0, n = firstNominal->getGenericArgs().size();
           i != n; ++i) {
        if (!this->visit(firstNominal.getGenericArgs()[i],
                         secondNominal->getGenericArgs()[i],
                         sugaredFirstNominal->getGenericArgs()[i]))
          return false;
      }

      return true;
    }

    bool visitAnyMetatypeType(CanAnyMetatypeType firstMeta,
                              Type secondType, Type sugaredFirstType) {
      auto secondMeta = secondType->castTo<AnyMetatypeType>();
      return this->visit(firstMeta.getInstanceType(),
                         secondMeta->getInstanceType(),
                         sugaredFirstType->castTo<AnyMetatypeType>()
                           ->getInstanceType());
    }

    bool visitArchetypeType(CanArchetypeType firstArchetype,
                            Type secondType,
                            Type sugaredFirstType) {
      if (auto firstOpaqueArchetype = dyn_cast<OpaqueTypeArchetypeType>(firstArchetype)) {
        auto secondOpaqueArchetype = secondType->castTo<OpaqueTypeArchetypeType>();
        if (firstOpaqueArchetype->getDecl() == secondOpaqueArchetype->getDecl()) {
          if (!firstOpaqueArchetype->getInterfaceType()
                ->isEqual(secondOpaqueArchetype->getInterfaceType())) {
            return mismatch(firstArchetype, secondType, sugaredFirstType);
          }

          return visitSubstitutionMaps(firstArchetype,
                                       secondType,
                                       sugaredFirstType,
                                       firstOpaqueArchetype->getSubstitutions(),
                                       secondOpaqueArchetype->getSubstitutions());
        }
      }

      // FIXME: Once ExistentialArchetypeType stores substitutions, do something
      // similar to the above.

      if (firstArchetype->isEqual(secondType))
        return true;

      return mismatch(firstArchetype, secondType, sugaredFirstType);
    }

    bool visitDynamicSelfType(CanDynamicSelfType firstDynamicSelf,
                              Type secondType,
                              Type sugaredFirstType) {
      auto secondDynamicSelf = secondType->castTo<DynamicSelfType>();
      auto firstBase = firstDynamicSelf->getSelfType();
      auto secondBase = secondDynamicSelf->getSelfType();
      auto firstSugaredBase = sugaredFirstType->getAs<DynamicSelfType>()
          ->getSelfType();

      return this->visit(CanType(firstBase), secondBase, firstSugaredBase);
    }

    bool visitDependentMemberType(CanDependentMemberType firstType,
                                   Type secondType,
                                   Type sugaredFirstType) {
      /* If the types match, continue. */
      if (!Matcher.asDerived().alwaysMismatchTypeParameters() &&
          firstType->isEqual(secondType))
        return true;

      /* Otherwise, let the derived class deal with the mismatch. */
      return mismatch(firstType, secondType, sugaredFirstType);
    }

    bool visitGenericTypeParamType(CanGenericTypeParamType firstType,
                                   Type secondType,
                                   Type sugaredFirstType) {
      /* If the types match, continue. */
      if (!Matcher.asDerived().alwaysMismatchTypeParameters() &&
          firstType->isEqual(secondType))
        return true;

      /* Otherwise, let the derived class deal with the mismatch. */
      return mismatch(firstType, secondType, sugaredFirstType);
    }

    /// FIXME: Split this out into cases?
    bool visitAnyFunctionType(CanAnyFunctionType firstFunc, Type secondType,
                              Type sugaredFirstType) {
      auto secondFunc = secondType->castTo<AnyFunctionType>();

      // FIXME: Compare the entire ExtInfo here?
      if (firstFunc->isNoEscape() != secondFunc->isNoEscape())
        return mismatch(firstFunc, secondFunc, sugaredFirstType);

      if (!Matcher.asDerived().allowSendableFunctionMismatch() &&
          firstFunc->isSendable() != secondFunc->isSendable())
        return mismatch(firstFunc, secondFunc, sugaredFirstType);

      auto sugaredFirstFunc = sugaredFirstType->castTo<AnyFunctionType>();
      if (firstFunc->getParams().size() != secondFunc->getParams().size())
        return mismatch(firstFunc, secondFunc, sugaredFirstFunc);

      if (firstFunc->isCoroutine() != secondFunc->isCoroutine() ||
          firstFunc->getYields().size() != secondFunc->getYields().size())
        return mismatch(firstFunc, secondFunc, sugaredFirstFunc);

      for (unsigned i = 0, n = firstFunc->getParams().size(); i != n; ++i) {
        const auto &firstElt = firstFunc->getParams()[i];
        const auto &secondElt = secondFunc->getParams()[i];

        if (firstElt.getLabel() != secondElt.getLabel() ||
            firstElt.isVariadic() != secondElt.isVariadic() ||
            firstElt.isInOut() != secondElt.isInOut())
          return mismatch(firstFunc, secondType, sugaredFirstFunc);

        // Recurse on parameter components.
        if (!this->visit(firstElt.getOldType()->getCanonicalType(),
                         secondElt.getOldType(),
                         sugaredFirstFunc->getParams()[i].getOldType()))
          return false;
      }

      for (unsigned i = 0, n = firstFunc->getYields().size(); i != n; ++i) {
        const auto &firstYield = firstFunc->getYields()[i];
        const auto &secondYield = secondFunc->getYields()[i];

        if (firstYield.getFlags() != secondYield.getFlags())
          return mismatch(firstFunc, secondType, sugaredFirstFunc);

        if (!this->visit(firstYield.getType()->getCanonicalType(),
                         secondYield.getType(),
                         sugaredFirstFunc->getYields()[i].getType()))
          return false;
      }

      // Compare the thrown error types.
      Type thrownError1 = firstFunc->getEffectiveThrownErrorTypeOrNever();
      Type thrownError2 = secondFunc->getEffectiveThrownErrorTypeOrNever();
      if (!this->visit(thrownError1->getCanonicalType(),
                       thrownError2, thrownError1))
        return false;

      // Compare the global actor types.
      Type globalActor1 = firstFunc->getExtInfo().getGlobalActor();
      Type globalActor2 = secondFunc->getExtInfo().getGlobalActor();
      if (globalActor1 || globalActor2) {
        if ((bool) globalActor1 != (bool) globalActor2)
          return mismatch(firstFunc, secondType, sugaredFirstFunc);

        if (!this->visit(globalActor1->getCanonicalType(),
                         globalActor2, globalActor1))
          return false;
      }

      return this->visit(firstFunc.getResult(), secondFunc->getResult(),
                         sugaredFirstFunc->getResult());
    }

    bool visitSILBlockStorageType(CanSILBlockStorageType firstBlockStorage,
                                  Type secondType,
                                  Type sugaredFirstType) {
      auto secondBlockStorage = secondType->castTo<SILBlockStorageType>();
      return this->visit(firstBlockStorage->getCaptureType()->getCanonicalType(),
                         secondBlockStorage->getCaptureType(),
                         sugaredFirstType->castTo<SILBlockStorageType>()
                             ->getCaptureType());
    }

    bool visitSILMoveOnlyWrappedType(CanSILMoveOnlyWrappedType firstMoveOnly,
                                     Type secondType,
                                     Type sugaredFirstType) {
      auto secondMoveOnly = secondType->castTo<SILMoveOnlyWrappedType>();
      return this->visit(firstMoveOnly->getInnerType()->getCanonicalType(),
                         secondMoveOnly->getInnerType(),
                         sugaredFirstType->castTo<SILMoveOnlyWrappedType>()
                             ->getInnerType());
    }

    bool visitSILFunctionType(CanSILFunctionType firstFunc,
                              Type secondType,
                              Type sugaredFirstType) {
      auto secondFunc = secondType->castTo<SILFunctionType>();

      if (!Matcher.asDerived().areSILExtInfosEqual(firstFunc, secondFunc) ||
          firstFunc->getCoroutineKind() != secondFunc->getCoroutineKind() ||
          firstFunc->getInvocationGenericSignature() !=
            secondFunc->getInvocationGenericSignature()) {
        return mismatch(firstFunc, secondType, sugaredFirstType);
      }

      if (Matcher.asDerived().considerSILFunctionTypeSubstitutions()) {
        if (!visitSubstitutionMaps(firstFunc, secondType, sugaredFirstType,
                                   firstFunc->getPatternSubstitutions(),
                                   secondFunc->getPatternSubstitutions())) {
          return false;
        }

        if (!visitSubstitutionMaps(firstFunc, secondType, sugaredFirstType,
                                   firstFunc->getInvocationSubstitutions(),
                                   secondFunc->getInvocationSubstitutions())) {
          return false;
        }
      }

      if (firstFunc->getParameters().size() !=
              secondFunc->getParameters().size() ||
          firstFunc->getResults().size() != secondFunc->getResults().size() ||
          firstFunc->getYields().size() != secondFunc->getYields().size() ||
          firstFunc->hasErrorResult() != secondFunc->hasErrorResult()) {
        return mismatch(firstFunc, secondType, sugaredFirstType);
      }

      for (auto [param1, param2] : llvm::zip_equal(
               firstFunc->getParameters(), secondFunc->getParameters())) {
        if (param1.getConvention() != param2.getConvention() ||
            !param1.getOptions().containsOnly(param2.getOptions())) {
          return mismatch(firstFunc, secondType, sugaredFirstType);
        }

        if (!this->visit(param1.getInterfaceType(),
                         param2.getInterfaceType(),
                         param1.getInterfaceType())) {
          return false;
        }
      }

      for (auto [result1, result2] :
           llvm::zip_equal(firstFunc->getResults(), secondFunc->getResults())) {
        if (result1.getConvention() != result2.getConvention())
          return mismatch(firstFunc, secondType, sugaredFirstType);

        if (!this->visit(result1.getInterfaceType(),
                         result2.getInterfaceType(),
                         result1.getInterfaceType())) {
          return false;
        }
      }

      for (auto [yield1, yield2] :
           llvm::zip_equal(firstFunc->getYields(), secondFunc->getYields())) {
        if (yield1.getConvention() != yield2.getConvention() ||
            !yield1.getOptions().containsOnly(yield2.getOptions()))
          return mismatch(firstFunc, secondType, sugaredFirstType);

        if (!this->visit(yield1.getInterfaceType(),
                         yield2.getInterfaceType(),
                         yield1.getInterfaceType())) {
          return false;
        }
      }

      if (firstFunc->hasErrorResult()) {
        auto error1 = firstFunc->getErrorResult();
        auto error2 = secondFunc->getErrorResult();
        if (error1.getConvention() != error2.getConvention())
          return mismatch(firstFunc, secondType, sugaredFirstType);

        if (!this->visit(error1.getInterfaceType(), error2.getInterfaceType(),
                         error1.getInterfaceType()))
          return false;
      }

      return true;
    }

    bool visitSubstitutionMaps(CanType firstType,
                               Type secondType,
                               Type sugaredFirstType,
                               SubstitutionMap subs1,
                               SubstitutionMap subs2) {
      if (!subs1 || !subs2) {
        if ((bool)subs1 != (bool)subs2)
          return mismatch(firstType, secondType, sugaredFirstType);
        return true;
      }

      if (!subs1.getGenericSignature()->isEqual(subs2.getGenericSignature())) {
        return mismatch(firstType, secondType, sugaredFirstType);
      }

      auto array1 = subs1.getReplacementTypes();
      auto array2 = subs2.getReplacementTypes();
      for (unsigned i = 0, e = array1.size(); i < e; ++i) {
        if (!this->visit(array1[i]->getCanonicalType(), array2[i], array1[i]))
          return false;
      }

      return true;
    }

    bool visitSILBoxType(CanSILBoxType firstBoxType,
                         Type secondType,
                         Type sugaredFirstType) {
      auto secondBoxType = secondType->castTo<SILBoxType>();
      auto layout1 = firstBoxType->getLayout();
      auto layout2 = secondBoxType->getLayout();

      if (layout1->getGenericSignature() != layout2->getGenericSignature() ||
          layout1->isMutable() != layout2->isMutable()) {
        return mismatch(firstBoxType, secondType, sugaredFirstType);
      }

      if (layout1->getFields().size() != layout2->getFields().size()) {
        return mismatch(firstBoxType, secondType, sugaredFirstType);
      }

      for (auto [field1, field2] : llvm::zip(layout1->getFields(),
                                             layout2->getFields())) {
        if (field1.isMutable() != field2.isMutable()) {
          return mismatch(firstBoxType, secondType, sugaredFirstType);
        }

        if (!this->visit(field1.getLoweredType(), field2.getLoweredType(),
                         field1.getLoweredType())) {
          return false;
        }
      }

      return visitSubstitutionMaps(firstBoxType, secondType, sugaredFirstType,
                                   firstBoxType->getSubstitutions(),
                                   secondBoxType->getSubstitutions());
    }

    bool visitProtocolCompositionType(CanProtocolCompositionType firstProtocolComposition,
                                      Type secondType,
                                      Type sugaredFirstType) {
      auto secondProtocolComposition = secondType->castTo<ProtocolCompositionType>();
      if (firstProtocolComposition->hasExplicitAnyObject() !=
          secondProtocolComposition->hasExplicitAnyObject() || firstProtocolComposition->hasExplicitAnyReference() !=
          secondProtocolComposition->hasExplicitAnyReference()) {
        return mismatch(firstProtocolComposition, secondType,
                        sugaredFirstType);
      }

      auto firstMembers = firstProtocolComposition->getMembers();
      auto secondMembers = secondProtocolComposition->getMembers();

      if (firstMembers.size() != secondMembers.size())
        return false;

      for (auto [firstMember, secondMember] : llvm::zip(firstMembers,
                                                        secondMembers)) {
        // FIXME: We lose sugar here, because the sugared type might have a different
        // number of members, or the members might appear in a different order.
        if (!this->visit(CanType(firstMember), secondMember, firstMember)) {
          return false;
        }
      }

      return true;
    }

    bool visitParameterizedProtocolType(CanParameterizedProtocolType firstParametrizedProto,
                                        Type secondType,
                                        Type sugaredFirstType) {
      auto secondParametrizedProto = secondType->castTo<ParameterizedProtocolType>();
      if (!this->visit(firstParametrizedProto.getBaseType(),
                       secondParametrizedProto->getBaseType(),
                       sugaredFirstType->castTo<ParameterizedProtocolType>()
                           ->getBaseType())) {
        return false;
      }

      auto firstArgs = firstParametrizedProto->getArgs();
      auto secondArgs = secondParametrizedProto->getArgs();

      if (firstArgs.size() != secondArgs.size())
        return false;

      for (unsigned i : indices(firstArgs)) {
        if (!this->visit(CanType(firstArgs[i]),
                         secondArgs[i],
                         sugaredFirstType->castTo<ParameterizedProtocolType>()
                             ->getArgs()[i])) {
          return false;
        }
      }

      return true;
    }

    bool visitExistentialType(CanExistentialType firstExistential,
                              Type secondType,
                              Type sugaredFirstType) {
      auto secondExistential = secondType->castTo<ExistentialType>();
      return this->visit(firstExistential.getConstraintType(),
                         secondExistential->getConstraintType(),
                         sugaredFirstType->castTo<ExistentialType>()
                             ->getConstraintType());
    }

    bool visitLValueType(CanLValueType firstLValue, Type secondType,
                         Type sugaredFirstType) {
      auto secondLValue = secondType->castTo<LValueType>();
      return this->visit(firstLValue.getObjectType(),
                         secondLValue->getObjectType(),
                         sugaredFirstType->castTo<LValueType>()
                          ->getObjectType());
    }

    bool visitInOutType(CanInOutType firstInOut, Type secondType,
                        Type sugaredFirstType) {
      auto secondInOut = secondType->castTo<InOutType>();
      return this->visit(firstInOut.getObjectType(),
                         secondInOut->getObjectType(),
                         sugaredFirstType->castTo<InOutType>()
                           ->getObjectType());
    }
  };

  bool alwaysMismatchTypeParameters() const { return false; }

  bool allowSendableFunctionMismatch() const { return false; }

  bool considerSILFunctionTypeSubstitutions() const { return true; }

  bool areSameNominalTypeDecl(NominalTypeDecl *decl1,
                              NominalTypeDecl *decl2) const {
    return decl1 == decl2;
  }

  bool areSILExtInfosEqual(SILFunctionType *first, SILFunctionType *second) const {
    return first->getExtInfo().isEqualTo(second->getExtInfo(),
                                         useClangTypes(first));
  }

  void pushPosition(Position pos) {}
  void popPosition(Position pos) {}

  ImplClass &asDerived() { return static_cast<ImplClass &>(*this); }

  const ImplClass &asDerived() const {
    return static_cast<const ImplClass &>(*this);
  }

public:
  bool match(Type first, Type second) {
    return MatchVisitor(*this).visit(first->getCanonicalType(), second,
                                     first);
  }
};

} // end namespace swift

#endif // SWIFT_AST_TYPE_MATCHER_H
