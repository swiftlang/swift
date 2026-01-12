//===--- CSBindings.cpp - Constraint Solver -------------------------------===//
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
// This file implements selection of bindings for type variables.
//
//===----------------------------------------------------------------------===//
#include "swift/Sema/CSBindings.h"
#include "TypeChecker.h"
#include "swift/AST/ExistentialLayout.h"
#include "swift/AST/ExtInfo.h"
#include "swift/AST/GenericEnvironment.h"
#include "swift/AST/KnownProtocols.h"
#include "swift/Basic/Assertions.h"
#include "swift/Sema/ConstraintGraph.h"
#include "swift/Sema/ConstraintSystem.h"
#include "swift/Sema/Subtyping.h"
#include "swift/Sema/TypeVariableType.h"
#include "llvm/ADT/SetVector.h"
#include "llvm/Support/Debug.h"
#include "llvm/Support/raw_ostream.h"
#include <tuple>

#define DEBUG_TYPE "PotentialBindings"

STATISTIC(NumBindingSetsSkipped, "binding sets that did not need recomputation");
STATISTIC(NumBindingSetsRecomputed, "binding sets that required recomputation");

using namespace swift;
using namespace constraints;
using namespace inference;

void ConstraintGraphNode::initBindingSet() {
  ASSERT(!hasBindingSet());
  ASSERT(forRepresentativeVar());

  Set.emplace(CG.getConstraintSystem(), TypeVar, Potential);
}

static bool isDirectRequirement(ConstraintSystem &cs,
                                TypeVariableType *typeVar,
                                Constraint *constraint) {
  if (auto *other = constraint->getFirstType()->getAs<TypeVariableType>()) {
    return typeVar == cs.getRepresentative(other);
  }

  return false;
}

/// Check for a situation like this:
///
/// Array<(Int, String)> conv $T0
/// $T0.Element bind (x: Int, y: String)
///
/// Or this:
///
/// Set<Int> conv $T0
/// $T0.Element bind AnyHashable
///
/// When the element type of the collection is fixed via a bind constraint
/// in this way, we must replace the element type of the collection with a
/// fresh type variable, eg:
///
/// Array<$T1> conv $T0
///
/// Once we attempt this binding, the element type constraint can then be
/// simplified immediately:
///
/// $T1 bind (x: Int, y: String)
static Type applyElementTypeToBinding(Type containerTy, Type elementTy) {
  auto *boundTy = containerTy->getAs<StructType>();
  if (!boundTy || !boundTy->hasGenericArgs())
    return containerTy;

  // We should never form a type like Array<@noescape () -> ()>, because
  // the non-escaping-ness is not a recursive property, and such types
  // can silently leak into SILGen because there's no good way to detect
  // them. Catch one spot where we might do this on accident, but it is
  // not perfect.
  ASSERT(elementTy->mayEscape());

  auto &ctx = boundTy->getASTContext();
  auto *decl = boundTy->getDecl();
  if (decl == ctx.getArrayDecl())
    return ArraySliceType::get(elementTy);
  else if (decl == ctx.getSetDecl())
    return NominalType::get(decl, /*parent=*/Type(), {elementTy}, ctx);

  return containerTy;
}

BindingSet::BindingSet(ConstraintSystem &CS, TypeVariableType *TypeVar,
                       const PotentialBindings &info)
    : CS(CS), TypeVar(TypeVar), Info(info) {
  GenerationNumber = Info.GenerationNumber;
  Salvage = CS.shouldAttemptFixes();
  IsDirty = false;
  IsConflicting = false;
  LValueState = unsigned(KnownLValueKind::Unknown);

  computeLValueState();

  // Collect protocols first, so that addBinding() can make use of them.
  for (auto *constraint : Info.Protocols) {
    if (auto *protoTy = constraint->getSecondType()->getAs<ProtocolType>()) {
      auto *protoDecl = protoTy->getDecl();
      Protocols.insert(protoDecl);
    }
  }

  // Literal protocols next.
  for (const auto &literal : info.Literals) {
    Literals.push_back(literal);
    if (literal.IsDirectRequirement)
      Protocols.insert(literal.getProtocol());
  }

  Type elementType;
  if (Info.ElementTypes.size() == 1) {
    // We must unwrap LValueType here, because those cannot appear in
    // structural position.
    elementType = Info.ElementTypes[0].first->getRValueType();
    if (elementType->hasTypeVariable()) {
      elementType = Type();
    }
  }

  // Now, the subtype and supertype bindings.
  for (const auto &binding : info.Bindings) {
    if (elementType &&
        (binding.Kind == AllowedBindingKind::Subtypes ||
         binding.Kind == AllowedBindingKind::Supertypes)) {
      addBinding(binding.withType(
        applyElementTypeToBinding(binding.BindingType, elementType)));
      continue;
    }

    addBinding(binding);
  }

  // Finally, the defaults.
  for (auto *constraint : info.Defaults) {
    if (isDirectRequirement(CS, TypeVar, constraint))
      addDefault(constraint);
  }

  computeJoinsAndMeets();
  promoteBindings();
  if (IsConflicting)
    setConflictedBindings();

  ASSERT(!IsDirty);
}

bool BindingSet::isUpToDate() const {
  return (!IsDirty &&
          GenerationNumber == Info.GenerationNumber &&
          Salvage == CS.shouldAttemptFixes());
}

void BindingSet::computeLValueState() {
  // If this type variable is not an lvalue, there is nothing to check.
  if (!TypeVar->getImpl().canBindToLValue()) {
    setLValueState(KnownLValueKind::RValue);
    return;
  }

  // If this type variable appears on the left-hand side of an LValueObject
  // constraint, we know it has to be bound to an lvalue type.
  if (!Info.LValueOf.empty()) {
    setLValueState(KnownLValueKind::LValue);
    return;
  }

  // Assume something is an rvalue unless proven otherwise.
  setLValueState(KnownLValueKind::RValue);

  for (auto *constraint : Info.DelayedBy) {
    // If this type variable is delayed by a disjunction or member reference,
    // we won't know if its an lvalue until an overload choice is picked.
    //
    // FIXME: Consider if any active choices are actually lvalues.
    switch (constraint->getKind()) {
    case ConstraintKind::Disjunction:
    case ConstraintKind::ValueMember:
    case ConstraintKind::UnresolvedValueMember:
    case ConstraintKind::OptionalObject:
      setLValueState(KnownLValueKind::Unknown);
      return;

    // This handles subscript result types, which require one more level of
    // indirection.
    //
    // The setup is something like:
    //
    // ($T1) -> $T2 applicable fn $T1
    // $T1 is a disjunction where some of the overloads return lvalue results
    // $T1 arg conv Int
    //
    // We must consider $T1 to have unknown lvalue status, and we cannot
    // attempt the Int binding until it has been resolved.
    //
    // FIXME: Consider if any active choices are actually lvalues.
    case ConstraintKind::ApplicableFunction: {
      auto secondType = constraint->getSecondType();
      if (auto *otherTypeVar = secondType->getAs<TypeVariableType>()) {
        if (!CS.getFixedType(otherTypeVar)) {
          otherTypeVar = CS.getRepresentative(otherTypeVar);

          const auto &node = CS.getConstraintGraph()[otherTypeVar];
          const auto &info = node.getPotentialBindings();

          // Now check if the type variable representing the applied function is
          // itself delayed by a disjunction.
          for (auto *constraint : info.DelayedBy) {
            switch (constraint->getKind()) {
            case ConstraintKind::Disjunction:
            case ConstraintKind::ValueMember:
            case ConstraintKind::UnresolvedValueMember:
              setLValueState(KnownLValueKind::Unknown);
              return;
            default:
              break;
            }
          }
        }
      }
      break;
    }
    default:
      break;
    }
  }
}

namespace {

struct MergedBinding {
  SmallVector<Type, 3> types;
  PointerUnion<Constraint *, ConstraintLocator *> bindingSource;

  void add(const PotentialBinding &binding) {
    ASSERT(!binding.isTransitive());
    bindingSource = binding.BindingSource;
    types.push_back(binding.BindingType);
  }
};

}

void BindingSet::computeJoinsAndMeets() {
  // We don't allow a join of type 'Any' or 'Any?', unless we're looking at
  // an array element, dictionary value, or dictionary key. We detect this
  // by checking for a default constraint with type 'Any' (or 'AnyHashable'
  // in the dictionary key case). In this situation, we promote the default
  // constraint to a supertype binding.
  auto isAcceptableJoin = [](Type type) {
    return !type->isAny() && (!type->getOptionalObjectType() ||
                              !type->getOptionalObjectType()->isAny());
  };

  bool allowUpperBound = false;
  MergedBinding supertypes;
  MergedBinding subtypes;
  std::optional<unsigned> firstSubtype;

  auto &ctx = CS.getASTContext();

  // FIXME: Remove this.
  bool allowTypeVariableJoins = ctx.TypeCheckerOpts.SolverEnableTypeVariableJoins;
  bool enableShortConversions = ctx.TypeCheckerOpts.SolverEnableShortConversions;

  for (unsigned i : indices(Bindings)) {
    auto binding = Bindings[i];

    if (binding.Kind == AllowedBindingKind::Supertypes &&
        binding.isViableForJoinOrMeet(allowTypeVariableJoins)) {
      if (!isAcceptableJoin(binding.BindingType))
        allowUpperBound = true;

      supertypes.add(binding);
    } else if (binding.Kind == AllowedBindingKind::Subtypes &&
               binding.isViableForJoinOrMeet(allowTypeVariableJoins)) {
      subtypes.add(binding);
      firstSubtype = i;
    }
  }

  SmallVector<PotentialBinding, 4> newBindings;
  bool foundCommonSupertype = false;
  bool foundCommonSubtype = false;
  bool uninhabited = false;

  Type commonSupertype;
  if (supertypes.types.size() > 1) {
    // Put the existentials first, to work around the fact that our join
    // operation is not actually associative.
    //
    // FIXME: Perhaps subtypeJoin() should just take a list of types.
    std::stable_partition(supertypes.types.begin(), supertypes.types.end(),
                          [](Type ty) -> bool {
                            return ty->lookThroughAllOptionalTypes()->isAnyExistentialType();
                          });

    for (auto ty : supertypes.types) {
      if (!commonSupertype) {
        commonSupertype = ty;
        continue;
      }

      // FIXME: Remove isAcceptableJoin() and check existentialUpperBound
      // instead.
      bool existentialUpperBound = false;
      auto newSupertype = subtypeJoin(commonSupertype, ty,
                                      &existentialUpperBound);
      LLVM_DEBUG(llvm::dbgs() << "Join(" << commonSupertype << ", "
                              << ty << ") = " << newSupertype << "\n");
      commonSupertype = newSupertype;
    }

    if (commonSupertype->is<JoinType>()) {
      // This indicates we had parameter packs or something else the join
      // code doesn't understand yet.
      LLVM_DEBUG(llvm::dbgs() << "Dropping join type: "
                              << commonSupertype << "\n");
      return;
    }

    if (!enableShortConversions) {
      // Don't allow this for now, because it leads to infinite recursion
      // in constraint simplification. Once optional conversions are no
      // longer presented as a disjunction, this case be removed.
      if (auto objectType = commonSupertype->getOptionalObjectType()) {
        if (objectType->is<JoinType>()) {
          LLVM_DEBUG(llvm::dbgs() << "Dropping join type: "
                                  << commonSupertype << "\n");
          return;
        }
      }
    }

    // If the result was 'Any' or 'Any?' but none of the inputs were, don't
    // accept the join unless we have a default of 'Any'.
    if (!allowUpperBound && !isAcceptableJoin(commonSupertype)) {
      auto found = llvm::find_if(Defaults, [](Constraint *constraint) {
            return (constraint->getKind() == ConstraintKind::Defaultable &&
                    (constraint->getSecondType()->isAny() ||
                     constraint->getSecondType()->isAnyHashable()));
          });

      if (found == Defaults.end())
        return;

      LLVM_DEBUG(llvm::dbgs() << "Using default type "
                              << (*found)->getSecondType()
                              << " instead of join type "
                              << commonSupertype << "\n");

      // Use the default type instead of the common supertype binding.
      commonSupertype = (*found)->getSecondType();
      supertypes.bindingSource = *found;
    }

    newBindings.emplace_back(commonSupertype,
                             AllowedBindingKind::Supertypes,
                             supertypes.bindingSource,
                             /*originator=*/nullptr);
    foundCommonSupertype = true;
  }

  Type commonSubtype;
  if (subtypes.types.size() > 1) {
    for (auto ty : subtypes.types) {
      if (!commonSubtype) {
        commonSubtype = ty;
        continue;
      }

      auto newSubtype = subtypeMeet(commonSubtype, ty, &uninhabited);
      LLVM_DEBUG(llvm::dbgs() << "Meet(" << commonSubtype << ", "
                              << ty << ") = " << newSubtype << "\n");
      commonSubtype = newSubtype;
    }

    if (uninhabited) {
      // We found an unsatisfiable set of subtype constraints, eg:
      //
      // $T0 conv Int
      // $T0 conv String
      LLVM_DEBUG(llvm::dbgs() << "Uninhabited meet: "
                              << commonSubtype << "\n");

      // Drop the joined supertype binding, if we recorded one above.
      newBindings.clear();

      // Add an exact binding. It should always fail when attempted.
      newBindings.emplace_back(subtypes.types[0], AllowedBindingKind::Exact,
                               subtypes.bindingSource,
                               /*originator=*/nullptr);

      // Drop all other bindings.
      std::swap(newBindings, Bindings);

      // TODO: Make a new kind of Conflict flag
      // Mark the binding set in conflict so that it can be attempted next.
      markConflicting(ConflictReason(ConflictFlag::Exact));
      return;
    }

    if (commonSubtype->is<MeetType>()) {
      // This indicates we had parameter packs or something else the meet
      // code doesn't understand yet.
      LLVM_DEBUG(llvm::dbgs() << "Dropping meet type: "
                              << commonSubtype << "\n");
      return;
    }

    // Don't allow this for now, because it leads to infinite recursion
    // in constraint simplification. Once optional conversions are no
    // longer presented as a disjunction, this case be removed.
    if (!enableShortConversions) {
      if (auto objectType = commonSubtype->getOptionalObjectType()) {
        if (objectType->is<MeetType>()) {
          LLVM_DEBUG(llvm::dbgs() << "Dropping meet type: "
                                  << commonSubtype << "\n");
          return;
        }
      }
    }

    newBindings.emplace_back(commonSubtype,
                             AllowedBindingKind::Subtypes,
                             subtypes.bindingSource,
                             /*originator=*/nullptr);
    foundCommonSubtype = true;
  }

  // Check if we discovered anything new above.
  if (!foundCommonSupertype && !foundCommonSubtype)
    return;

  // If the joined binding is in conflict with an existing subtype binding,
  // we have a situation where we picked a more general supertype than what
  // was expected. Bail out.
  //
  // FIXME: Eventually, we should drop the supertype bindings.
  if (!uninhabited && foundCommonSubtype && foundCommonSupertype &&
      subsumeBinding(newBindings[1], newBindings[0]).kind ==
          SubsumeBindingResult::BindingResultKind::Conflict) {
    return;
  }

  if (uninhabited) {
    LLVM_DEBUG(llvm::dbgs() << "Uninhabited meet: " << commonSubtype << "\n");
    // TODO: make new conflict reason
    markConflicting(ConflictReason(ConflictFlag::Exact));
  }

  if (foundCommonSupertype) {
    LLVM_DEBUG(llvm::dbgs() << "Accepted join type: "
                            << commonSupertype << "\n");
  }

  if (foundCommonSubtype) {
    LLVM_DEBUG(llvm::dbgs() << "Accepted meet type: "
                            << commonSubtype << "\n");
  }

  // If the joined binding is in conflict with an existing subtype binding,
  // we have a situation where we picked a more general supertype than what
  // was expected. Drop the joined supertype binding. Don't clear
  // foundCommonSupertype, because we *also* want to drop all other
  // supertype bindings.
  if (foundCommonSupertype) {
    // Case 1: We did not compute a meet, but we have at least one subtype
    // binding. Check if the joined supertype is in conflict with the
    // first subtype binding.
    if (!foundCommonSubtype && firstSubtype.has_value()) {
      if (subsumeBinding(newBindings[0], Bindings[*firstSubtype]).kind ==
          SubsumeBindingResult::BindingResultKind::Conflict) {
        LLVM_DEBUG(llvm::dbgs() << "Join is too general: "
                                << commonSupertype << "\n");
        newBindings.erase(newBindings.begin());
      }

    // Case 2: We computed a meet. Check if the join type is in conflict
    // with the meet.
    } else if (foundCommonSubtype) {
      if (subsumeBinding(newBindings[0], newBindings[1]).kind ==
          SubsumeBindingResult::BindingResultKind::Conflict) {
        LLVM_DEBUG(llvm::dbgs() << "Join is too general: "
                                << commonSupertype << "\n");
        newBindings.erase(newBindings.begin());
      }
    }
  }

  // Remove bindings that participated in the join and meet.
  for (const auto &binding : Bindings) {
    if (foundCommonSupertype) {
      // Filter out supertype bindings that participated in the join.
      if (binding.Kind == AllowedBindingKind::Supertypes &&
          binding.isViableForJoinOrMeet(allowTypeVariableJoins)) {
        continue;
      }
    }

    if (foundCommonSubtype) {
      // Filter out supertype bindings that participated in the join.
      if (binding.Kind == AllowedBindingKind::Subtypes &&
          binding.isViableForJoinOrMeet(allowTypeVariableJoins)) {
        continue;
      }
    }

    // Keep all other bindings.
    newBindings.push_back(binding);
  }

  // All done.
  std::swap(Bindings, newBindings);
}

bool BindingSet::forClosureResult() const {
  return TypeVar->getImpl().isClosureResultType();
}

bool BindingSet::forGenericParameter() const {
  return bool(TypeVar->getImpl().getGenericParameter());
}

bool BindingSet::isForPatternDecl() const {
  return TypeVar->getImpl().getLocator()->isForPatternDecl();
}

bool BindingSet::canBeNil() const {
  for (const auto &literal : Literals) {
    if (literal.getProtocol()->isSpecificProtocol(
        KnownProtocolKind::ExpressibleByNilLiteral))
      return true;
  }
  return false;
}

bool BindingSet::isDirectHole() const {
  // Direct holes are only allowed in "diagnostic mode".
  if (!CS.shouldAttemptFixes())
    return false;

  return !hasViableBindings() && TypeVar->getImpl().canBindToHole();
}

static bool isGenericParameter(TypeVariableType *TypeVar) {
  auto *locator = TypeVar->getImpl().getLocator();
  return locator && locator->isLastElement<LocatorPathElt::GenericParameter>();
}

bool PotentialBinding::isViableForJoinOrMeet(bool allowTypeVariableJoins) const {
  // Temporary staging hack.
  if (!allowTypeVariableJoins && BindingType->hasTypeVariable())
    return false;

  return !BindingType->is<PackExpansionType>() &&
         /// FIXME: The old join code didn't understand existentials, so it
         /// did not join 'Any' with 'any Sendable'. The compatibility hack
         /// where 'any Sendable' can bind to 'Any' relies on this behavior.
         /// Continue to simulate it for now by skipping joins involving
         /// 'any Sendable' specifically.
         !BindingType->isSendableExistential();
}

namespace {

struct PrintableBinding {
private:
  enum class BindingKind { Exact, Subtypes, Supertypes, Fallback, Literal };
  BindingKind Kind;
  Type BindingType;
  bool Viable;
  PrintableBinding(BindingKind kind, Type bindingType, bool viable)
      : Kind(kind), BindingType(bindingType), Viable(viable) {}

public:
  static PrintableBinding supertypesOf(Type binding) {
    return PrintableBinding{BindingKind::Supertypes, binding, true};
  }

  static PrintableBinding subtypesOf(Type binding) {
    return PrintableBinding{BindingKind::Subtypes, binding, true};
  }

  static PrintableBinding exact(Type binding) {
    return PrintableBinding{BindingKind::Exact, binding, true};
  }

  static PrintableBinding fallback(Type binding) {
    return PrintableBinding{BindingKind::Fallback, binding, true};
  }

  static PrintableBinding literalDefaultType(Type binding, bool viable) {
    return PrintableBinding{BindingKind::Literal, binding, viable};
  }

  void print(llvm::raw_ostream &out, const PrintOptions &PO,
             unsigned indent = 0) const {
    switch (Kind) {
    case BindingKind::Exact:
      break;
    case BindingKind::Subtypes:
      out << "(subtypes of) ";
      break;
    case BindingKind::Supertypes:
      out << "(supertypes of) ";
      break;
    case BindingKind::Fallback:
      out << "(fallback to) ";
      break;
    case BindingKind::Literal:
      out << "(default type of literal) ";
      break;
    }
    if (BindingType)
      BindingType.print(out, PO);
    else
      out << "nil";

    if (!Viable)
      out << " [literal not viable]";
  }
};

}

void PotentialBinding::print(llvm::raw_ostream &out,
                             const PrintOptions &PO) const {
  switch (Kind) {
  case AllowedBindingKind::Exact:
    PrintableBinding::exact(BindingType).print(out, PO);
    break;
  case AllowedBindingKind::Supertypes:
    PrintableBinding::supertypesOf(BindingType).print(out, PO);
    break;
  case AllowedBindingKind::Subtypes:
    PrintableBinding::subtypesOf(BindingType).print(out, PO);
    break;
  case AllowedBindingKind::Fallback:
    PrintableBinding::fallback(BindingType).print(out, PO);
    break;
  }
}

bool BindingSet::isDelayed() const {
  if (auto *locator = TypeVar->getImpl().getLocator()) {
    if (locator->isLastElement<LocatorPathElt::MemberRefBase>()) {
      // If first binding is a "fallback" to a protocol type,
      // it means that this type variable should be delayed
      // until it either gains more contextual information, or
      // there are no other type variables to attempt to make
      // forward progress.
      if (Bindings.empty())
        return true;

      if (Bindings[0].BindingType->isConstraintType()) {
        auto *bindingLoc = Bindings[0].getLocator();
        // This set shouldn't be delayed because there won't be any
        // other inference sources when the protocol binding got
        // inferred from a contextual type and the leading-dot chain
        // this type variable is a base of, is connected directly to it.

        if (!bindingLoc->findLast<LocatorPathElt::ContextualType>())
          return true;

        auto *chainResult =
            getAsExpr<UnresolvedMemberChainResultExpr>(bindingLoc->getAnchor());
        if (!chainResult || CS.getParentExpr(chainResult) ||
            chainResult->getChainBase() != getAsExpr(locator->getAnchor()))
          return true;
      }
    }

    // Since force unwrap preserves l-valueness, resulting
    // type variable has to be delayed until either l-value
    // binding becomes available or there are no other
    // variables to attempt.
    if (locator->directlyAt<ForceValueExpr>() &&
        TypeVar->getImpl().canBindToLValue()) {
      return llvm::none_of(Bindings, [](const PotentialBinding &binding) {
        return binding.BindingType->is<LValueType>();
      });
    }
  }

  // Delay key path literal type binding until there is at least
  // one contextual binding (or default is promoted into a binding).
  if (TypeVar->getImpl().isKeyPathType() && !Defaults.empty())
    return true;

  if (isHole()) {
    auto *locator = TypeVar->getImpl().getLocator();
    assert(locator && "a hole without locator?");

    // Delay resolution of the code completion expression until
    // the very end to give it a chance to be bound to some
    // contextual type even if it's a hole.
    if (locator->directlyAt<CodeCompletionExpr>())
      return true;

    // Delay resolution of the `nil` literal to a hole until
    // the very end to give it a change to be bound to some
    // other type, just like code completion expression which
    // relies solely on contextual information.
    if (locator->directlyAt<NilLiteralExpr>())
      return true;

    // When inferring the type of a variable in a pattern, delay its resolution
    // so that we resolve type variables inside the expression as holes
    // instead of marking the type of the variable itself as a hole. This
    // allows us to produce more specific errors because the type variable in
    // the expression that introduced the hole might be diagnosable using
    // fixForHole.
    if (locator->isLastElement<LocatorPathElt::PatternDecl>()) {
      return true;
    }

    // It's possible that type of member couldn't be determined,
    // and if so it would be beneficial to bind member to a hole
    // early to propagate that information down to arguments,
    // result type of a call that references such a member.
    //
    // Note: This is done here instead of during binding inference,
    // because it's possible that variable is marked as a "hole"
    // (or that status is propagated to it) after constraints
    // mentioned below are recorded.
    return llvm::any_of(Info.DelayedBy, [&](Constraint *constraint) {
      switch (constraint->getKind()) {
      case ConstraintKind::ApplicableFunction:
      case ConstraintKind::DynamicCallableApplicableFunction:
      case ConstraintKind::BindOverload: {
        return !ConstraintSystem::typeVarOccursInType(
            TypeVar, CS.simplifyType(constraint->getSecondType()));
      }

      default:
        return true;
      }
    });
  }

  return !Info.DelayedBy.empty();
}

bool BindingSet::involvesTypeVariables() const {
  // This type variable always depends on a pack expansion variable
  // which should be inferred first if possible.
  if (TypeVar->getImpl().getGenericParameter() &&
      TypeVar->getImpl().canBindToPack())
    return true;

  if (!Info.AdjacentVars.empty() ||
      !Info.SubtypeOf.empty() ||
      !Info.SubtypeDelay.empty() ||
      !Info.SupertypeOf.empty() ||
      !Info.SupertypeDelay.empty())
    return true;

  // This is effectively a no-op right now since bindings are re-computed
  // on each step of the solver and fixed types won't appear in AdjancentVars,
  // but once bindings are computed incrementally it becomes important
  // to double-check that any adjacent type variables found previously are
  // still unresolved.
  return llvm::any_of(ReferencedVars, [](TypeVariableType *typeVar) {
    return !typeVar->getImpl().getFixedType(/*record=*/nullptr);
  });
}

bool BindingSet::isPotentiallyIncomplete() const {
  // Generic parameters are always potentially incomplete.
  if (isGenericParameter(TypeVar))
    return true;

  // Key path literal type is incomplete until there is a
  // contextual type or key path is resolved enough to infer
  // capability and promote default into a binding.
  if (TypeVar->getImpl().isKeyPathType())
    return !Defaults.empty();

  // If current type variable is associated with a code completion token
  // it's possible that it doesn't have enough contextual information
  // to be resolved to anything so let's delay considering it until everything
  // else is resolved.
  if (Info.AssociatedCodeCompletionToken)
    return true;

  auto *locator = TypeVar->getImpl().getLocator();
  if (!locator)
    return false;

  if (locator->isLastElement<LocatorPathElt::MemberRefBase>() &&
      !Bindings.empty()) {
    // If the base of the unresolved member reference like `.foo`
    // couldn't be resolved we'd want to bind it to a hole at the
    // very last moment possible, just like generic parameters.
    if (isHole())
      return true;

    auto &binding = Bindings.front();
    // If base type of a member chain is inferred to be a protocol type,
    // let's consider this binding set to be potentially incomplete since
    // that's done as a last resort effort at resolving first member.
    if (auto *constraint = binding.getSource()) {
      if (binding.BindingType->is<ProtocolType, ProtocolCompositionType>() &&
          (constraint->getKind() == ConstraintKind::ConformsTo ||
           constraint->getKind() == ConstraintKind::NonisolatedConformsTo))
        return true;
    }
  }

  if (locator->isLastElement<LocatorPathElt::UnresolvedMemberChainResult>()) {
    // If subtyping is allowed and this is a result of an implicit member chain,
    // let's delay binding it to an optional until its object type resolved too or
    // it has been determined that there is no possibility to resolve it. Otherwise
    // we might end up missing solutions since it's allowed to implicitly unwrap
    // base type of the chain but it can't be done early - type variable
    // representing chain's result type has a different l-valueness comparing
    // to generic parameter of the optional.
    if (llvm::any_of(Bindings, [&](const PotentialBinding &binding) {
          if (binding.Kind != AllowedBindingKind::Subtypes)
            return false;

          auto objectType = binding.BindingType->getOptionalObjectType();
          return objectType && objectType->isTypeVariableOrMember();
        }))
      return true;
  }

  if (isHole()) {
    // Delay resolution of the code completion expression until
    // the very end to give it a chance to be bound to some
    // contextual type even if it's a hole.
    if (locator->directlyAt<CodeCompletionExpr>())
      return true;

    // Delay resolution of the `nil` literal to a hole until
    // the very end to give it a change to be bound to some
    // other type, just like code completion expression which
    // relies solely on contextual information.
    if (locator->directlyAt<NilLiteralExpr>())
      return true;
  }

  // If there is a `bind param` constraint associated with
  // current type variable, result should be aware of that
  // fact. Binding set might be incomplete until
  // this constraint is resolved, because we currently don't
  // look-through constraints expect to `subtype` to try and
  // find related bindings.
  // This only affects type variable that appears one the
  // right-hand side of the `bind param` constraint and
  // represents result type of the closure body, because
  // left-hand side gets types from overload choices.
  if (llvm::any_of(
          Info.EquivalentTo,
          [&](const std::pair<TypeVariableType *, Constraint *> &equivalence) {
            auto *constraint = equivalence.second;
            return constraint->getKind() == ConstraintKind::BindParam &&
                   constraint->getSecondType()->isEqual(TypeVar);
          }))
    return true;

  return false;
}

void BindingSet::inferTransitiveProtocolRequirements() {
  if (TransitiveProtocols)
    return;

  llvm::SmallVector<std::pair<TypeVariableType *, TypeVariableType *>, 4>
      workList;
  llvm::SmallPtrSet<TypeVariableType *, 4> visitedRelations;

  llvm::SmallDenseMap<TypeVariableType *, SmallPtrSet<Constraint *, 4>, 4>
      protocols;

  auto addToWorkList = [&](TypeVariableType *parent,
                           TypeVariableType *typeVar) {
    if (visitedRelations.insert(typeVar).second)
      workList.push_back({parent, typeVar});
  };

  auto propagateProtocolsTo =
      [&protocols](TypeVariableType *dstVar,
                   ArrayRef<Constraint *> direct,
                   SmallPtrSet<Constraint *, 4> transitive) {
        auto &destination = protocols[dstVar];

        if (direct.size() > 0)
          destination.insert(direct.begin(), direct.end());

        if (transitive.size() > 0)
          destination.insert(transitive.begin(), transitive.end());
      };

  addToWorkList(nullptr, TypeVar);

  do {
    auto *currentVar = workList.back().second;

    auto &node = CS.getConstraintGraph()[currentVar];
    if (!node.hasBindingSet()) {
      workList.pop_back();
      continue;
    }

    auto &bindings = node.getBindingSet();
    auto conformanceReqs =
        node.getPotentialBindings().getConformanceRequirements();

    // If current variable already has transitive protocol
    // conformances inferred, there is no need to look deeper
    // into subtype/equivalence chain.
    if (bindings.TransitiveProtocols) {
      TypeVariableType *parent = nullptr;
      std::tie(parent, currentVar) = workList.pop_back_val();
      assert(parent);
      propagateProtocolsTo(parent, conformanceReqs,
                            *bindings.TransitiveProtocols);
      continue;
    }

    for (const auto &entry : bindings.Info.SubtypeOf)
      addToWorkList(currentVar, entry.first);

    // If current type variable is part of an equivalence
    // class, make it a "representative" and let it infer
    // supertypes and direct protocol requirements from
    // other members and their equivalence classes.
    llvm::SmallSetVector<TypeVariableType *, 4> equivalenceClass;
    {
      SmallVector<TypeVariableType *, 4> workList;
      workList.push_back(currentVar);

      do {
        auto *typeVar = workList.pop_back_val();

        if (!equivalenceClass.insert(typeVar))
          continue;

        auto &node = CS.getConstraintGraph()[typeVar];
        if (!node.hasBindingSet())
          continue;

        auto &equivalences = node.getBindingSet().Info.EquivalentTo;
        for (const auto &eqVar : equivalences) {
          workList.push_back(eqVar.first);
        }
      } while (!workList.empty());
    }

    for (const auto &memberVar : equivalenceClass) {
      if (memberVar == currentVar)
        continue;

      auto &node = CS.getConstraintGraph()[memberVar];
      if (!node.hasBindingSet())
        continue;

      auto conformanceReqs =
          node.getPotentialBindings().getConformanceRequirements();

      llvm::SmallPtrSet<Constraint *, 4> placeholder;
      // Add any direct protocols from members of the
      // equivalence class, so they could be propagated
      // to all of the members.
      propagateProtocolsTo(currentVar, conformanceReqs, placeholder);

      const auto &bindings = node.getBindingSet();

      // Since type variables are equal, current type variable
      // becomes a subtype to any supertype found in the current
      // equivalence  class.
      for (const auto &eqEntry : bindings.Info.SubtypeOf)
        addToWorkList(currentVar, eqEntry.first);
    }

    // More subtype/equivalences relations have been added.
    if (workList.back().second != currentVar)
      continue;

    TypeVariableType *parent = nullptr;
    std::tie(parent, currentVar) = workList.pop_back_val();

    // At all of the protocols associated with current type variable
    // are transitive to its parent, propagate them down the subtype/equivalence
    // chain.
    if (parent) {
      propagateProtocolsTo(parent, conformanceReqs, protocols[currentVar]);
    }

    auto &inferredProtocols = protocols[currentVar];

    llvm::SmallPtrSet<Constraint *, 4> protocolsForEquivalence;

    // Equivalence class should contain both:
    // - direct protocol requirements of the current type
    //   variable;
    // - all of the transitive protocols inferred through
    //   the members of the equivalence class.
    {
      protocolsForEquivalence.insert(conformanceReqs.begin(),
                                     conformanceReqs.end());

      protocolsForEquivalence.insert(inferredProtocols.begin(),
                                     inferredProtocols.end());
    }

    // Propagate inferred protocols to all of the members of the
    // equivalence class.
    for (const auto &equivalence : bindings.Info.EquivalentTo) {
      auto &node = CS.getConstraintGraph()[equivalence.first];
      if (node.hasBindingSet()) {
        auto &bindings = node.getBindingSet();
        bindings.TransitiveProtocols.emplace(protocolsForEquivalence.begin(),
                                             protocolsForEquivalence.end());
      }
    }

    // Update the bindings associated with current type variable,
    // to avoid repeating this inference process.
    bindings.TransitiveProtocols.emplace(inferredProtocols.begin(),
                                         inferredProtocols.end());
  } while (!workList.empty());
}

static AllowedBindingKind flipBindingKind(AllowedBindingKind kind) {
  switch (kind) {
  case AllowedBindingKind::Exact:
    return AllowedBindingKind::Exact;
  case AllowedBindingKind::Supertypes:
    return AllowedBindingKind::Subtypes;
  case AllowedBindingKind::Subtypes:
    return AllowedBindingKind::Supertypes;
  case AllowedBindingKind::Fallback:
    return AllowedBindingKind::Fallback;
  }
  llvm_unreachable("covered switch");
}

void BindingSet::inferTransitiveKeyPathBindingFrom(
    const PotentialBinding &binding, TypeVariableType *keyPathTy) {
  auto bindingTy = binding.BindingType->lookThroughAllOptionalTypes();

  auto inferredRootKind = AllowedBindingKind::Exact;
  Type inferredRootTy;
  if (bindingTy->isKnownKeyPathType()) {
    // AnyKeyPath doesn't have a root type.
    if (bindingTy->isAnyKeyPath())
      return;

    auto *BGT = bindingTy->castTo<NominalType>();
    inferredRootTy = BGT->getGenericArgs()[0];

    // The generic argument of a keypath type is invariant.
    inferredRootKind = AllowedBindingKind::Exact;
  } else if (auto *fnType = bindingTy->getAs<FunctionType>()) {
    // If we're going to perform a key path to function conversion, infer the
    // root type from the function type.
    if (fnType->getNumParams() != 1) {
      // Looks like an invalid function conversion, will be diagnosed later.
      return;
    }

    inferredRootTy = fnType->getParams()[0].getParameterType();

    // The parameter of a function type is contravariant.
    inferredRootKind = flipBindingKind(binding.Kind);
  } else {
    // Something else is going on, perhaps the code is invalid, bail out.
    return;
  }

  // If contextual root is not yet resolved, let's try to see if
  // there are any bindings in its set.
  if (auto *contextualRootVar = inferredRootTy->getAs<TypeVariableType>()) {
    auto &contextualRootNode = CS.getConstraintGraph()[contextualRootVar];
    if (!contextualRootNode.hasBindingSet())
      return;

    const auto &contextualRootBindings = contextualRootNode.getBindingSet();

    // Don't infer if root is not yet fully resolved.
    if (contextualRootBindings.isDelayed())
      return;

    // Look at all of the inferred root type's bindings, and copy
    // them over to our binding set.
    for (const auto &binding : contextualRootBindings.Bindings) {
      AllowedBindingKind newKind;

      // Only consider bindings with the correct variance.

      // If we're looking at an exact binding, add a new binding with the
      // variance of the binding we're using to look through.
      if (binding.Kind == AllowedBindingKind::Exact)
        newKind = inferredRootKind;
      // If the binding we're using to look through is exact, preserve the
      // variance.
      else if (inferredRootKind == AllowedBindingKind::Exact)
        newKind = binding.Kind;
      // If the binding we're using to look through has the same variance as
      // the binding we're looking at, add it and preserve its variance.
      else if (inferredRootKind == binding.Kind)
        newKind = inferredRootKind;
      // Skip the binding if it has the opposite variance of the one we're
      // looking through.
      else
        continue;

      auto newBinding = binding.withSameSource(binding.BindingType, newKind);
      addBinding(newBinding.asTransitiveFrom(contextualRootVar));
    }

    // Make a note that the key path root is transitively adjacent
    // to contextual root type variable and all of its variables.
    // This is important for ranking.
    ReferencedVars.insert(contextualRootVar);
    ReferencedVars.insert(contextualRootBindings.ReferencedVars.begin(),
                          contextualRootBindings.ReferencedVars.end());
  } else {
    // We have a concrete root type. Add a binding for it to our binding set.
    auto newBinding = binding.withSameSource(inferredRootTy, inferredRootKind);
    addBinding(newBinding.asTransitiveFrom(keyPathTy));
  }

  // Note the fact that we modified the binding set.
  markDirty();
}

/// Infers bindings for a key path root type from the bindings of
/// the key path type.
///
/// The setup is this. Suppose we have:
///
///   $T0 keypath $T1 -> $T2
///   KeyPath<X, Y> conv $T0
///
/// where $T0 is the keypath type, $T1 is the root type and $T2 is
/// the value type, and further suppose we're currently computing
/// bindings for $T1.
///
/// In this situation, we can infer a potential binding of $T1 to X.
///
/// A generalization is when the root type X is actually another
/// type variable $T3:
///
///   $T0 keypath $T1 -> $T2
///   KeyPath<$T3, Y> conv $T0
///
/// In this case, we copy bindings from $T3 to $T1.
void BindingSet::inferTransitiveKeyPathBindings() {
  if (!TypeVar->getImpl().isKeyPathRoot())
    return;

  auto *locator = TypeVar->getImpl().getLocator();
  auto *keyPathTy =
      CS.getType(locator->getAnchor())->getAs<TypeVariableType>();
  if (!keyPathTy)
    return;

  const auto &keyPathNode = CS.getConstraintGraph()[keyPathTy];

  // If it doesn't have a binding set, it was fixed to a concrete type, and
  // we're about to solve the relevant constraints anyway, so don't attempt
  // anything below.
  if (!keyPathNode.hasBindingSet())
    return;

  const auto &keyPathBindings = keyPathNode.getBindingSet();

  // Check if the key path type has bindings at all.
  if (!keyPathBindings.Bindings.empty()) {
    // If so, look through all of the keypath type's bindings.
    for (auto &binding : keyPathBindings.Bindings)
      inferTransitiveKeyPathBindingFrom(binding, keyPathTy);

    return;
  }

  // If not, attempt a more advanced analysis to cope with
  // cases such as [\A.foo, \.bar]. Here, the setup is this:
  //
  // KeyPath<A, Foo> conv $T0
  // $T1 conv $T0
  //
  // Where $T0 is the type of the array, and $T1 is the key
  // path type of \.bar. To infer the root type of \.bar,
  // we check if it is a subtype of another type variable.
  // If so, we repeat the above with this type variable
  // instead.
  const auto &keyPathPotentialBindings = keyPathNode.getPotentialBindings();

  // We can only reason about the case of just one adjacent conversion
  // constraint.
  if (keyPathPotentialBindings.SubtypeOf.size() != 1)
    return;

  auto pair = keyPathPotentialBindings.SubtypeOf[0];
  auto *superKeyPathTy = pair.first;

  const auto &superKeyPathNode = CS.getConstraintGraph()[superKeyPathTy];
  if (!superKeyPathNode.hasBindingSet())
    return;

  const auto &superKeyPathBindings = superKeyPathNode.getBindingSet();
  for (auto &binding : superKeyPathBindings.Bindings) {
    // FIXME: Remove the check.
    //
    // The 'if' statement makes this analysis a bit more conservative to
    // work around the issue with duplicate solutions, that will persist
    // until more bindings are promoted properly.
    if (binding.Kind == AllowedBindingKind::Exact ||
        binding.Kind == AllowedBindingKind::Supertypes) {
      inferTransitiveKeyPathBindingFrom(binding, superKeyPathTy);
    }
  }
}

void BindingSet::inferTransitiveSupertypeBindings() {
  llvm::SmallDenseSet<ProtocolDecl *> seenLiterals;
  for (const auto &literal : Literals) {
    bool inserted = seenLiterals.insert(literal.getProtocol()).second;
    ASSERT(inserted);
  }

  for (const auto &entry : Info.SupertypeOf) {
    auto &node = CS.getConstraintGraph()[entry.first];
    if (!node.hasBindingSet())
      continue;

    const auto &bindings = node.getBindingSet();

    // FIXME: This is a workaround necessary because solver doesn't filter
    // bindings based on protocol requirements placed on a type variable.
    //
    // Forward propagate (subtype -> supertype) only literal conformance
    // requirements since that helps solver to infer more types at
    // parameter positions.
    //
    // \code
    // func foo<T: ExpressibleByStringLiteral>(_: String, _: T) -> T {
    //   fatalError()
    // }
    //
    // func bar(_: Any?) {}
    //
    // func test() {
    //   bar(foo("", ""))
    // }
    // \endcode
    //
    // If one of the literal arguments doesn't propagate its
    // `ExpressibleByStringLiteral` conformance, we'd end up picking
    // `T` with only one type `Any?` which is incorrect.
    for (auto literal : bindings.Literals) {
      auto *protocol = literal.getProtocol();

      if (!seenLiterals.insert(protocol).second)
        continue;

      literal.setDirectRequirement(false);
      Literals.push_back(literal);

      // Note the fact that we modified the binding set.
      markDirty();
    }

    // TODO: We shouldn't need this in the future.
    if (entry.second->getKind() != ConstraintKind::Subtype)
      continue;

    for (auto &binding : bindings.Bindings) {
      // We need the binding kind for the potential binding to
      // either be Exact or Supertypes in order for it to make sense
      // to add Supertype bindings based on the relationship between
      // our type variables.
      if (binding.Kind != AllowedBindingKind::Exact &&
          binding.Kind != AllowedBindingKind::Supertypes)
        continue;

      auto type = binding.BindingType;

      if (type->is<HoleType>())
        continue;

      if (ConstraintSystem::typeVarOccursInType(TypeVar, type))
        continue;

      auto newBinding =
          binding.withSameSource(type, AllowedBindingKind::Supertypes);
      addBinding(newBinding.asTransitiveFrom(entry.first));

      // Note the fact that we modified the binding set.
      markDirty();
    }
  }
}

void BindingSet::inferTransitiveUnresolvedMemberRefBindings() {
  if (!hasViableBindings()) {
    if (auto *locator = TypeVar->getImpl().getLocator()) {
      if (locator->isLastElement<LocatorPathElt::MemberRefBase>()) {
        // If this is a base of an unresolved member chain, as a last
        // resort effort let's infer base to be a protocol type based
        // on contextual conformance requirements.
        //
        // This allows us to find solutions in cases like this:
        //
        // \code
        // func foo<T: P>(_: T) {}
        // foo(.bar) <- `.bar` should be a static member of `P`.
        // \endcode
        inferTransitiveProtocolRequirements();

        SmallVector<Type, 4> protocols;
        std::optional<Constraint*> constraintSource;
        if (TransitiveProtocols.has_value()) {
          for (auto *constraint : *TransitiveProtocols) {
            Type protocolTy = constraint->getSecondType();
            assert(protocolTy->is<ProtocolType>());

            // Compiler-known marker protocols cannot be extended with members,
            // so do not consider them.
            if (auto p = protocolTy->getAs<ProtocolType>()) {
              ProtocolDecl *decl = p->getDecl();
              if (decl->getKnownProtocolKind() && decl->isMarkerProtocol())
                continue;

              // During normal type-checking filter inferred protocols based on
              // whether they have the member or not. There is no reason to
              // attempt unrelated protocols and adding them as bindings affects
              // type variable selection as well. They can be attempted during
              // diagnostics mode in case the member is misspelled or
              // inaccessible.
              if (!CS.shouldAttemptFixes()) {
                auto memberRef =
                    castToExpr<UnresolvedMemberExpr>(locator->getAnchor());

                auto &results = CS.lookupMember(
                    protocolTy, memberRef->getName(), memberRef->getLoc());
                if (results.empty())
                  continue;
              }
            }
            protocols.push_back(protocolTy);
            if (!constraintSource.has_value())
              constraintSource = constraint;
          }
          if (protocols.size() > 0) {
            assert(constraintSource.has_value());
            auto ty = ProtocolCompositionType::get(CS.getASTContext(),
                                                   protocols,
                                                   InvertibleProtocolSet(),
                                                   false /*anyObject*/);
            addBinding({ty, AllowedBindingKind::Fallback, constraintSource.value()});
            // Note the fact that we modified the binding set.
            markDirty();
          }
        }
      }
    }
  }
}

static Type getKeyPathType(ASTContext &ctx, KeyPathCapability capability,
                           Type rootType, Type valueType) {
  KeyPathMutability mutability;
  bool isSendable;

  std::tie(mutability, isSendable) = capability;

  Type keyPathTy;
  switch (mutability) {
  case KeyPathMutability::ReadOnly:
    keyPathTy = NominalType::get(ctx.getKeyPathDecl(),
                                 /*parent=*/Type(),
                                 {rootType, valueType}, ctx);
    break;

  case KeyPathMutability::Writable:
    keyPathTy = NominalType::get(ctx.getWritableKeyPathDecl(),
                                 /*parent=*/Type(),
                                 {rootType, valueType}, ctx);
    break;

  case KeyPathMutability::ReferenceWritable:
    keyPathTy = NominalType::get(ctx.getReferenceWritableKeyPathDecl(),
                                 /*parent=*/Type(),
                                 {rootType, valueType}, ctx);
    break;
  }

  if (isSendable &&
      ctx.LangOpts.hasFeature(Feature::InferSendableFromCaptures)) {
    auto *sendable = ctx.getProtocol(KnownProtocolKind::Sendable);
    keyPathTy = ProtocolCompositionType::get(
        ctx, {keyPathTy, sendable->getDeclaredInterfaceType()},
        /*inverses=*/{}, /*hasExplicitAnyObject=*/false);
    return ExistentialType::get(keyPathTy);
  }

  return keyPathTy;
}

bool BindingSet::finalizeKeyPathBindings() {
  if (auto *locator = TypeVar->getImpl().getLocator()) {
    if (TypeVar->getImpl().isKeyPathType()) {
      auto &ctx = CS.getASTContext();
      auto *keyPath = castToExpr<KeyPathExpr>(locator->getAnchor());

      bool isValid;
      std::optional<KeyPathCapability> capability;

      std::tie(isValid, capability) = CS.inferKeyPathLiteralCapability(TypeVar);

      // Key path literal is not yet sufficiently resolved, this binding
      // set is not viable.
      if (isValid && !capability)
        return false;

      bool isContextualTypeReadOnly = false;
      // If the key path is sufficiently resolved we can add inferred binding
      // to the set.
      SmallVector<PotentialBinding, 4> updatedBindings;
      for (const auto &binding : Bindings) {
        auto bindingTy = binding.BindingType->lookThroughAllOptionalTypes();

        // Functions don't have capability so we can simply add them.
        if (auto *fnType = bindingTy->getAs<FunctionType>()) {
          auto extInfo = fnType->getExtInfo();

          bool isKeyPathSendable = capability && capability->second;
          if (!isKeyPathSendable && extInfo.isSendable()) {
            fnType = FunctionType::get(fnType->getParams(), fnType->getYields(),
                                       fnType->getResult(),
                                       extInfo.withSendable(false));
          }

          updatedBindings.push_back(binding.withType(fnType));
          isContextualTypeReadOnly = true;
        } else if (bindingTy->isKnownKeyPathType()) {
          if (!bindingTy->isWritableKeyPath() &&
              !bindingTy->isReferenceWritableKeyPath()) {
            isContextualTypeReadOnly = true;
          }
        }
      }

      // Note that even though key path literal maybe be invalid it's
      // still the best course of action to use contextual function type
      // bindings because they allow to propagate type information from
      // the key path into the context, so key path bindings are added
      // only if there is absolutely no other choice.
      if (updatedBindings.empty()) {
        auto rootTy = CS.getKeyPathRootType(keyPath);

        // A valid key path literal.
        if (capability) {
          // Capability inference always results in a maximum mutability
          // but if context is read-only it can be downgraded to avoid
          // conversions.
          if (isContextualTypeReadOnly)
            capability =
                std::make_pair(KeyPathMutability::ReadOnly, capability->second);

          // Note that the binding is formed using root & value
          // type variables produced during constraint generation
          // because at this point root is already known (otherwise
          // inference wouldn't been able to determine key path's
          // capability) and we always want to infer value from
          // the key path and match it to a contextual type to produce
          // better diagnostics.
          auto keyPathTy = getKeyPathType(ctx, *capability, rootTy,
                                          CS.getKeyPathValueType(keyPath));
          updatedBindings.push_back({keyPathTy, AllowedBindingKind::Fallback, locator,
                                    /*originator=*/nullptr});
        } else if (CS.shouldAttemptFixes()) {
          auto fixedRootTy = CS.getFixedType(rootTy);
          // If key path is structurally correct and has a resolved root
          // type, let's promote the fallback type into a binding because
          // root would have been inferred from explicit type already and
          // it's benefitial for diagnostics to assign a non-hole
          // type to key path literal to propagate root/value to the context.
          if (!keyPath->hasSingleInvalidComponent() &&
              (keyPath->getParsedRoot() ||
               (fixedRootTy && !fixedRootTy->isTypeVariableOrMember()))) {
            auto fallback = llvm::find_if(Defaults, [](const auto &entry) {
              return entry->getKind() == ConstraintKind::FallbackType;
            });
            assert(fallback != Defaults.end());
            updatedBindings.push_back(
                {(*fallback)->getSecondType(),
                 AllowedBindingKind::Fallback,
                 *fallback});
          } else {
            updatedBindings.push_back(PotentialBinding::forHole(
                TypeVar, CS.getConstraintLocator(
                             keyPath, ConstraintLocator::FallbackType)));
          }
        }
      }

      Bindings.clear();
      for (const auto &binding : updatedBindings)
        addBinding(binding);
      Defaults.clear();

      // Note the fact that we modified the binding set.
      markDirty();
    }
  }

  return true;
}

void BindingSet::finalizeUnresolvedMemberChainResult() {
  if (auto *locator = TypeVar->getImpl().getLocator()) {
    if (CS.shouldAttemptFixes() &&
        locator->isLastElement<LocatorPathElt::UnresolvedMemberChainResult>()) {
      // Let's see whether this chain is valid, if it isn't then to avoid
      // diagnosing the same issue multiple different ways, let's infer
      // result of the chain to be a hole.
      auto *resultExpr =
          castToExpr<UnresolvedMemberChainResultExpr>(locator->getAnchor());
      auto *baseLocator = CS.getConstraintLocator(
          resultExpr->getChainBase(), ConstraintLocator::UnresolvedMember);

      if (CS.hasFixFor(
              baseLocator,
              FixKind::AllowInvalidStaticMemberRefOnProtocolMetatype)) {
        CS.recordPotentialHole(TypeVar);
        // Clear all of the previously collected bindings which are inferred
        // from inside of a member chain.
        Bindings.erase(
          llvm::remove_if(Bindings,
                          [](const PotentialBinding &binding) {
                            return binding.Kind == AllowedBindingKind::Supertypes;
                          }),
          Bindings.end());

        // Note the fact that we modified the binding set.
        markDirty();
      }
    }
  }
}

void BindingSet::markConflicting(ConflictReason reason) {
  // TEMP DEBUG: remove before committing.
  //if (!IsConflicting)
  //   llvm::errs() << "DBG markConflicting: tv=T" << TypeVar->getImpl().getID()
  //  << " inSalvageMode=" << CS.inSalvageMode() << "\n";
  //this->dump(llvm::errs(), 0);
  //                << " Info.Bindings=" << Info.Bindings.size() << "\n";
  IsConflicting = true;
  ReasonForConflict = reason;
}

/// Which side of a conversion \p binding of \p typeVar is on.
static ConflictRole getConflictRole(ConstraintSystem &cs,
                                    TypeVariableType *typeVar,
                                    const PotentialBinding &binding) {
  switch (binding.Kind) {
  case AllowedBindingKind::Supertypes:
    return ConflictRole::From;
  case AllowedBindingKind::Subtypes:
    return ConflictRole::To;
  case AllowedBindingKind::Fallback:
    return ConflictRole::Unknown;
  case AllowedBindingKind::Exact:
    break;
  }

  // A binding promoted to exact keeps the direction of its source constraint.
  if (auto *constraint = dyn_cast<Constraint *>(binding.BindingSource)) {
    switch (constraint->getKind()) {
    case ConstraintKind::Subtype:
    case ConstraintKind::Conversion:
    case ConstraintKind::ArgumentConversion:
    case ConstraintKind::OperatorArgumentConversion: {
      auto *self = cs.getRepresentative(binding.Originator ? binding.Originator
                                                           : typeVar);
      auto isSelf = [&](Type type) {
        auto *other = type->getAs<TypeVariableType>();
        return other && cs.getRepresentative(other) == self;
      };
      if (isSelf(constraint->getFirstType()))
        return ConflictRole::To;
      if (isSelf(constraint->getSecondType()))
        return ConflictRole::From;
      break;
    }
    default:
      break;
    }
  }

  return getConflictRoleForLocator(binding.getLocator());
}

// Will only be called when BindingSet is conflicted
void BindingSet::setConflictedBindings() {
  ASSERT(IsConflicting);
  if (CS.inSalvageMode())
    for (const auto &binding : Bindings) {
      // The hole from an earlier call is not a conflicted type.
      if (binding.BindingType->is<HoleType>())
        continue;
      auto *locator = binding.getLocator();
      CS.recordConflictedType(
          TypeVar, binding.BindingType, locator, ReasonForConflict,
          binding.Kind, getConflictRole(CS, TypeVar, binding),
          getAsExpr<LiteralExpr>(simplifyLocatorToAnchor(locator)));
    }

  Bindings.clear();
  Bindings.emplace_back(
      PotentialBinding::forHole(TypeVar, TypeVar->getImpl().getLocator()));

}

/// Decide if the new binding subsumes the existing binding, or vice versa.
SubsumeBindingResult
BindingSet::subsumeBinding(const PotentialBinding &binding,
                           const PotentialBinding &existing) {
  // FIXME: Hack to avoid finding duplicate solutions that only differ
  // in CGFloat vs Double.
  //
  // This will be going away shortly. Once we're always promoting
  // supertype bindings when they're ready, the subtype binding is not
  // attempted unless its the only one, so we will not end up with
  // duplicate solutions.
  auto dedupCGFloatDoubleHack = [&]() -> std::optional<SubsumeBindingResult> {
    if (!TypeVar->getImpl().isClosureParameterType()) {
      auto lhs = existing.BindingType;
      auto rhs = binding.BindingType;

      auto lhsUnwrap = lhs;
      auto rhsUnwrap = rhs;
      if (lhs->isOptional() && rhs->isOptional()) {
        lhsUnwrap = lhs->getOptionalObjectType();
        rhsUnwrap = rhs->getOptionalObjectType();
      }

      if (lhsUnwrap->isDouble() && rhsUnwrap->isCGFloat())
        return SubsumeBindingResult::ExistingIsBetter();
      else if (lhsUnwrap->isCGFloat() && rhsUnwrap->isDouble())
        return SubsumeBindingResult::NewIsBetter();
    }
    return std::nullopt;
  };

#define SUBSUME_DEBUG(str)                                                     \
  LLVM_DEBUG(llvm::dbgs() << str << ": "                                       \
                              << existing.BindingType.getString() << " vs "    \
                              << binding.BindingType.getString() << "\n");

  //Consider whether this is true outside of salvage
  if (CS.inSalvageMode()) {
    // (hole, no hole)
    if (existing.BindingType->hasHole() &&
        !binding.BindingType->hasHole()) {
      // Existing hole signals an error
      // Todo: add binding to something for diagnostics?
      return SubsumeBindingResult::ExistingIsBetter();
    }
    // (no hole, hole)
    if (!existing.BindingType->hasHole() &&
        binding.BindingType->hasHole()) {
      // A new hole signals an error
      return SubsumeBindingResult::NewIsBetter();
    }
  }

  // (Exact, Exact)
  if (existing.Kind == AllowedBindingKind::Exact &&
      binding.Kind == AllowedBindingKind::Exact) {
    std::optional<bool> result =
        isLikelyExactMatch(binding.BindingType, existing.BindingType);

    // FIXME: Do this in diagnostic mode also
    // if (!CS.shouldAttemptFixes()) {
    // If we have two incompatible Exact bindings, our partial solution so far
    // is unsatisfiable. Mark this binding set as conflicting, so that we
    // attempt it next and fail as soon as possible.
    if (result.has_value() && !*result) {
      SUBSUME_DEBUG("Exact vs exact conflict");
      ConflictReason reason(ConflictFlag::Exact);
      markConflicting(reason);
      return SubsumeBindingResult(
          SubsumeBindingResult::BindingResultKind::Conflict, reason);
    }

      // In any case, drop all Exact bindings but the first one, because it
      // doesn't matter which one we attempt.
    return SubsumeBindingResult::ExistingIsBetter();
    //}

    // FIXME: Remove this.
    // if (result.has_value() && *result) {
    //  if (binding.BindingType->hasTypeVariable())
    //   return SubsumeBindingResult::ExistingIsBetter();

    // return SubsumeBindingResult::NewIsBetter();
  }

  // (Exact, Supertypes)
  if (existing.Kind == AllowedBindingKind::Exact &&
      binding.Kind == AllowedBindingKind::Supertypes) {
    if (binding.BindingType->isEqual(existing.BindingType))
      return SubsumeBindingResult::ExistingIsBetter();
    // FIXME: Do this in diagnostic mode also
    // if (!CS.shouldAttemptFixes()) {
    // Existing exact binding must be a supertype of the new lower bound.
    auto conversionFailure =
        checkConversion(CS.CC, binding.BindingType, existing.BindingType);
    if (conversionFailure) {
      SUBSUME_DEBUG("Exact vs supertype conflict");
      return SubsumeBindingResult(
          SubsumeBindingResult::BindingResultKind::Conflict, conversionFailure);
    }
    return SubsumeBindingResult::ExistingIsBetter();
  }

  // (Exact, Subtypes)
  if (existing.Kind == AllowedBindingKind::Exact &&
      binding.Kind == AllowedBindingKind::Subtypes) {
    // FIXME: Do this in diagnostic mode also
    // if (!CS.shouldAttemptFixes()) {
    // Existing exact binding must be a subtype of the new upper bound.
    auto conversionFailure =
        checkConversion(CS.CC, existing.BindingType, binding.BindingType);
    if (conversionFailure) {
      SUBSUME_DEBUG("Exact vs subtype conflict");
      return SubsumeBindingResult(
          SubsumeBindingResult::BindingResultKind::Conflict, conversionFailure);
    }
    // Once we have an Exact binding, we don't need anything else.
    return SubsumeBindingResult::ExistingIsBetter();

    // FIXME: Remove this.
    // if (binding.BindingType->isEqual(existing.BindingType))
    // return SubsumeBindingResult::ExistingIsBetter();
  }

  // (Exact, Fallback)
  if (existing.Kind == AllowedBindingKind::Exact &&
      binding.Kind == AllowedBindingKind::Fallback) {
    if (binding.BindingType->isEqual(existing.BindingType))
      return SubsumeBindingResult::ExistingIsBetter();
  }

  // (Supertypes, Exact)
  if (existing.Kind == AllowedBindingKind::Supertypes &&
      binding.Kind == AllowedBindingKind::Exact) {
    // FIXME: Do this in diagnostic mode also
    // if (!CS.shouldAttemptFixes()) {
    // Exact binding must be a supertype of the existing lower bound.
    auto conversionFailure =
        checkConversion(CS.CC, existing.BindingType, binding.BindingType);
    if (conversionFailure) {
      SUBSUME_DEBUG("Supertype vs exact conflict");
      return SubsumeBindingResult(
          SubsumeBindingResult::BindingResultKind::Conflict, conversionFailure);
    }
    // Exact bindings replace Supertype bindings.
    return SubsumeBindingResult::NewIsBetter();

    // FIXME: Remove the rest.
    // if (binding.BindingType->isEqual(existing.BindingType))
    //  return SubsumeBindingResult::NewIsBetter();
    // auto result = isLikelyExactMatch(binding.BindingType,
    // existing.BindingType); if (result.has_value() && *result) {
    //   if (binding.BindingType->hasTypeVariable())
    //  return SubsumeBindingResult::ExistingIsBetter();
    //}
    }

  // (Supertypes, Supertypes)
  if (existing.Kind == AllowedBindingKind::Supertypes &&
      binding.Kind == AllowedBindingKind::Supertypes) {
    // Drop duplicate supertype bindings.
    if (binding.BindingType->isEqual(existing.BindingType))
      return SubsumeBindingResult::ExistingIsBetter();

    // Joins are handled in computeJoinsAndMeets().

    // FIXME: Remove this.
    bool allowTypeVariableJoins =
        CS.getASTContext().TypeCheckerOpts.SolverEnableTypeVariableJoins;
    if (!allowTypeVariableJoins) {
      auto result = isLikelyExactMatch(binding.BindingType, existing.BindingType);
      if (result.has_value() && *result) {
        if (binding.BindingType->hasTypeVariable())
          return SubsumeBindingResult::ExistingIsBetter();

        if (existing.BindingType->hasTypeVariable())
          return SubsumeBindingResult::NewIsBetter();

        // If neither one has a type variable, we have the 'Any' vs
        // 'any Sendable' situation. We leave both bindings in place
        // for now.
      }
    }
  }

  // (Supertypes, Subtypes)
  if (existing.Kind == AllowedBindingKind::Supertypes &&
      binding.Kind == AllowedBindingKind::Subtypes) {

    // FIXME: We are doing this for cases where Subtypes and SuperType are the
    // same but meta existentials are not equal
    if (binding.BindingType->isEqual(existing.BindingType))
      return SubsumeBindingResult(
          SubsumeBindingResult::BindingResultKind::NewIsBetter);
    // FIXME: Do this in diagnostic mode also
    // if (!CS.shouldAttemptFixes()) {
    // The existing lower bound should be a subtype of the new upper bound.
    auto conversionFailure =
        checkConversion(CS.CC, existing.BindingType, binding.BindingType);
    if (conversionFailure) {
      SUBSUME_DEBUG("Supertype vs subtype conflict");
      return SubsumeBindingResult(
          SubsumeBindingResult::BindingResultKind::Conflict, conversionFailure);
    }

    // FIXME: Remove the rest.
    // Consider putting the should attempt fixes out of the if
    if (!CS.getASTContext().TypeCheckerOpts.SolverEnablePromoteSupertypes ||
        CS.inSalvageMode()) {
      if (binding.BindingType->isEqual(existing.BindingType))
        return SubsumeBindingResult::NewIsBetter();

      auto result =
          isLikelyExactMatch(binding.BindingType, existing.BindingType);
      if (result.has_value() && *result) {
        if (binding.BindingType->hasTypeVariable())
          return SubsumeBindingResult::ExistingIsBetter();

        if (existing.BindingType->hasTypeVariable())
          return SubsumeBindingResult::NewIsBetter();
      }

      if (auto result = dedupCGFloatDoubleHack())
        return *result;
    }
  }

  // (Supertypes, Fallback)
  if (existing.Kind == AllowedBindingKind::Supertypes &&
      binding.Kind == AllowedBindingKind::Fallback) {
    // If both have the same type, prefer the supertype binding.
    if (binding.BindingType->isEqual(existing.BindingType))
      return SubsumeBindingResult::ExistingIsBetter();

    auto result = isLikelyExactMatch(binding.BindingType, existing.BindingType);
    if (result.has_value() && *result) {
      if (binding.BindingType->hasTypeVariable())
        return SubsumeBindingResult::ExistingIsBetter();

      ASSERT(existing.BindingType->hasTypeVariable());
      return SubsumeBindingResult::NewIsBetter();
    }
  }

  // (Subtypes, Exact)
  if (existing.Kind == AllowedBindingKind::Subtypes &&
      binding.Kind == AllowedBindingKind::Exact) {
    if (binding.BindingType->isEqual(existing.BindingType))
      return SubsumeBindingResult::NewIsBetter();
    // FIXME: Do this in diagnostic mode also
    // if (!CS.shouldAttemptFixes()) {
    // The new exact binding should be a subtype of the existing upper bound.
    auto conversionFailure =
        checkConversion(CS.CC, binding.BindingType, existing.BindingType);
    if (conversionFailure) {
      SUBSUME_DEBUG("Subtype vs Exact conflict");
      return SubsumeBindingResult(
          SubsumeBindingResult::BindingResultKind::Conflict, conversionFailure);
    }
    return SubsumeBindingResult::NewIsBetter();
  }

  // FIXME: Remove the rest.
  //       if (binding.BindingType->isEqual(existing.BindingType))
  //        return SubsumeBindingResult::NewIsBetter();

  //       auto result =
  //           isLikelyExactMatch(binding.BindingType, existing.BindingType);
  //       if (result.has_value() && *result) {
  //         if (binding.BindingType->hasTypeVariable())
  //          return SubsumeBindingResult::ExistingIsBetter();

  //        return SubsumeBindingResult::NewIsBetter();

  // (Subtypes, Supertypes)
  if (existing.Kind == AllowedBindingKind::Subtypes &&
      binding.Kind == AllowedBindingKind::Supertypes) {
    if (binding.BindingType->isEqual(existing.BindingType))
      return SubsumeBindingResult::ExistingIsBetter();

    // FIXME: Do this in diagnostic mode also
    // if (!CS.shouldAttemptFixes()) {
    // The new lower bound should be a subtype of the existing upper bound.
    auto conversionFailure =
        checkConversion(CS.CC, binding.BindingType, existing.BindingType);
    if (conversionFailure) {
      SUBSUME_DEBUG("Subtype vs supertype conflict");
      return SubsumeBindingResult(
          SubsumeBindingResult::BindingResultKind::Conflict, conversionFailure);
    }

    // FIXME: Remove the rest.
    if (!CS.getASTContext().TypeCheckerOpts.SolverEnablePromoteSupertypes ||
        CS.shouldAttemptFixes()) {
      if (binding.BindingType->isEqual(existing.BindingType))
        return SubsumeBindingResult::ExistingIsBetter();
      if (auto result = dedupCGFloatDoubleHack())
        return *result;
    }
    if (auto result = dedupCGFloatDoubleHack())
      return *result;
  }

  // (Subtypes, Subtypes)
  if (existing.Kind == AllowedBindingKind::Subtypes &&
      binding.Kind == AllowedBindingKind::Subtypes) {
    // Drop duplicate subtype bindings.
    if (binding.BindingType->isEqual(existing.BindingType))
      return SubsumeBindingResult::ExistingIsBetter();
  }

  // (Subtypes, Fallback)
  if (existing.Kind == AllowedBindingKind::Subtypes &&
      binding.Kind == AllowedBindingKind::Fallback) {
    // If both have the same type, prefer the subtype binding.
    if (binding.BindingType->isEqual(existing.BindingType))
      return SubsumeBindingResult::ExistingIsBetter();
  }

  // (Fallback, Exact)
  if (existing.Kind == AllowedBindingKind::Fallback &&
      binding.Kind == AllowedBindingKind::Exact) {
    // If both have the same type, prefer the exact binding.
    if (binding.BindingType->isEqual(existing.BindingType))
      return SubsumeBindingResult::NewIsBetter();

    auto result = isLikelyExactMatch(binding.BindingType, existing.BindingType);
    if (result.has_value() && *result) {
      if (binding.BindingType->hasTypeVariable())
        return SubsumeBindingResult::ExistingIsBetter();

      return SubsumeBindingResult::NewIsBetter();
    }
  }

  // (Fallback, Supertypes)
  if (existing.Kind == AllowedBindingKind::Fallback &&
      binding.Kind == AllowedBindingKind::Supertypes) {
    // If both have the same type, prefer the supertype binding.
    if (binding.BindingType->isEqual(existing.BindingType))
      return SubsumeBindingResult::NewIsBetter();
  }

  // (Fallback, Subtypes)
  if (existing.Kind == AllowedBindingKind::Fallback &&
      binding.Kind == AllowedBindingKind::Subtypes) {
    // If both have the same type, prefer the subtype binding.
    if (binding.BindingType->isEqual(existing.BindingType))
      return SubsumeBindingResult::NewIsBetter();
  }

  // (Fallback, Fallback)
  if (existing.Kind == AllowedBindingKind::Fallback &&
      binding.Kind == AllowedBindingKind::Fallback) {
    // Drop duplicate Fallback bindings.
    if (binding.BindingType->isEqual(existing.BindingType))
      return SubsumeBindingResult::NewIsBetter();
  }

  return SubsumeBindingResult::KeepBoth();

#undef SUBSUME_DEBUG
}

/// If a single binding in isolation, together with any conformance
/// constraints imposed upon this type variable, is sufficient to
/// reduce the domain of the type variable to a single type, upgrade
/// the binding to an exact binding before it enters the binding set.
void BindingSet::reduceBinding(PotentialBinding &binding) {
  bool checkConformanceConstraints =
      !CS.shouldAttemptFixes() &&
      !Protocols.empty() &&
      !canBeNil();

  switch (binding.Kind) {
  case AllowedBindingKind::Exact: {
    // If an exact binding type doesn't conform to a protocol, our type
    // variable's adjacent constraints are mutually unsatisfiable, and
    // our partial solution so far is contradictory.
    auto type = binding.BindingType->getWithoutSpecifierType();
    bool conforms = llvm::all_of(Protocols,
        [&](ProtocolDecl *proto) -> bool {
          return CS.CC.checkProtocolOrLiteralConformance(type, proto);
        });
    if (!conforms) {
      // Our partial solution so far is contradictory. Promote this
      // binding to attempt immediately.
      LLVM_DEBUG(llvm::dbgs() << "Exact binding doesn't conform: "
                              << type.getString() << "\n");
      markConflicting(ConflictReason(ConflictFlag::Exact));

      // Preserve the binding kind, which is Exact.
      break;
    }
    break;
  }

  case AllowedBindingKind::Subtypes: {
    // Binding something that is not a function type to a type variable
    // that represents a closure is always invalid, but this is not
    // directly encoded in the constraint system. Handle this case
    // specially.
    if (TypeVar->getImpl().isClosureType()) {
      if (!isPossibleSupertypeOfFunctionType(binding.BindingType)) {
        // Our partial solution so far is contradictory. Promote this
        // binding to attempt immediately.
        LLVM_DEBUG(llvm::dbgs() << "Conflict from bad closure subtype: "
                                << binding.BindingType.getString() << "\n");
        markConflicting(ConflictReason(ConflictFlag::Conformance));
        binding.Kind = AllowedBindingKind::Exact;
        break;
      }
    }

    if (checkConformanceConstraints) {
      // If we have $T0 conv X?, $T0 conv P, and X? does not conform to P
      // but X does, reduce the binding type to X.
      if (auto objectType = binding.BindingType->getOptionalObjectType()) {
        bool objectConforms = llvm::any_of(Protocols,
            [&](ProtocolDecl *proto) -> bool {
              return (!CS.lookupConformance(objectType, proto).isInvalid() &&
                      CS.lookupConformance(binding.BindingType, proto).isInvalid());
            });
        if (objectConforms) {
          binding.BindingType = objectType;
          // Preserve the binding kind of Subtypes. However, we might
          // upgrade it to Exact below if the object type has no
          // proper subtypes.
        }
      }
    }

    // Optimization. If the type has no proper subtypes, and the lvalue
    // state of the type variable is known, we can rewrite a subtype
    // binding into an exact binding. If the lvalue state isn't known,
    // then every type T still has @lvalue T as a subtype, so this
    // isn't sound in that case.
    if (!hasProperSubtypes(binding.BindingType)) {
      switch (getLValueState()) {
      case KnownLValueKind::Unknown:
        // Can't do anything.
        break;

      case KnownLValueKind::LValue:
        if (!binding.BindingType->is<LValueType>())
          binding.BindingType = LValueType::get(binding.BindingType);
        LLVM_FALLTHROUGH;

      case KnownLValueKind::RValue:
        LLVM_DEBUG(llvm::dbgs() << "Reduce subtype to exact: "
                                << binding.BindingType.getString() << "\n");
        binding.Kind = AllowedBindingKind::Exact;
        break;
      }
    }

    // If we have $T0 conv X, $T0 conforms P, we can check if X itself
    // or any of its proper subtypes conform to P, by performing the
    // subtype transitive conformance check. If the answer is negative,
    // then this type variable's adjacent constraints are mutually
    // unsatisfiable.
    if (checkConformanceConstraints) {
      bool conforms = llvm::all_of(Protocols,
          [&](ProtocolDecl *proto) -> bool {
            return CS.CC.checkTransitiveSubtypeConformance(
                  binding.BindingType, proto);
          });

      if (!conforms) {
        // Our partial solution so far is contradictory. Promote this
        // binding to attempt immediately.
        LLVM_DEBUG(llvm::dbgs() << "Subtype binding doesn't conform: "
                                << binding.BindingType.getString() << "\n");
        markConflicting(ConflictReason(ConflictFlag::Conformance));
        binding.Kind = AllowedBindingKind::Exact;
        break;
      }
    }

    break;
  }
  case AllowedBindingKind::Supertypes: {
    // If we have 'any C & P conv $T0' and '$T0 conforms Q', and C conforms to Q,
    // we can relax our binding type from `any C & P` to `C`.
    SmallVector<Type, 2> optionals;
    auto unwrappedType = binding.BindingType
        ->lookThroughAllOptionalTypes(optionals);
    if (unwrappedType->is<ExistentialType>()) {
      auto layout = unwrappedType->getExistentialLayout();
      if (layout.containsNonMarkerProtocols()) {
        if (auto superclassTy = layout.getExplicitSuperclassOrProtocolSuperclass()) {
          // Presence of a type parameter means we have something like this,
          // which we cannot support here:
          //
          //   protocol P: G<Self.A> { ... }
          //
          if (!superclassTy->hasTypeParameter()) {
            bool condition = llvm::any_of(Protocols,
                [&](ProtocolDecl *proto) {
              return (!proto->existentialConformsToSelf() &&
                      CS.lookupConformance(superclassTy, proto));
            });

            if (condition) {
              for (unsigned i = 0; i < optionals.size(); ++i)
                superclassTy = OptionalType::get(superclassTy);
              binding.BindingType = superclassTy;

              LLVM_DEBUG(llvm::dbgs() << "Reduce supertype of existential to superclass: "
                                      << binding.BindingType.getString() << "\n");
            }
          }
        }
      }
    }

    // If we have X conv $T0, $T0 conforms P, we can check if X itself
    // or any of its proper supertypes conform to P, by performing the
    // supertype transitive conformance check. If the answer is negative,
    // then this type variable's adjacent constraints are mutually
    // unsatisfiable.
    if (checkConformanceConstraints) {
      bool conforms = llvm::all_of(Protocols,
          [&](ProtocolDecl *proto) -> bool {
            return CS.CC.checkTransitiveSupertypeConformance(
                  binding.BindingType, proto);
          });

      if (!conforms) {
        // Our partial solution so far is contradictory. Promote this
        // binding to attempt immediately.
        LLVM_DEBUG(llvm::dbgs() << "Supertype doesn't conform: "
                                << binding.BindingType.getString() << "\n");
        markConflicting(ConflictReason(ConflictFlag::Conformance));
        binding.Kind = AllowedBindingKind::Exact;
        break;
      }
    }
    
    // If we again have X conv $T0, $T0 conforms P, except now X conforms to P,
    // and X has no proper supertypes that conform to P, we can promote the
    // binding to an exact binding.
    if (!hasProperSupertypes(binding.BindingType)) {
      bool condition = llvm::any_of(Protocols,
          [&](ProtocolDecl *proto) {
        return (!proto->existentialConformsToSelf() &&
                CS.CC.isConformanceTransitiveForSupertype(
                  ConversionBehavior::None, proto));
      });

      if (condition) {
        LLVM_DEBUG(llvm::dbgs() << "Reduce superclass to exact: "
                                << binding.BindingType.getString() << "\n");
        binding.Kind = AllowedBindingKind::Exact;
        break;
      }
    }
    break;
  }
  case AllowedBindingKind::Fallback:
    // FIXME: Figure out what to do here.
    break;
  }
}

void BindingSet::addBinding(PotentialBinding binding) {
  // Perform the occurs check. For non-transitive bindings, this happens in
  // inferFromRelational().
  if (binding.isTransitive() &&
      !checkTypeOfBinding(TypeVar, binding.BindingType))
    return;

  SmallPtrSetVector<TypeVariableType *, 4> referencedTypeVars;
  binding.BindingType->getTypeVariables(referencedTypeVars);

  // If type variable is not allowed to bind to `lvalue`,
  // let's check if type of potential binding has any
  // type variables, which are allowed to bind to `lvalue`,
  // and postpone such type from consideration.
  //
  // This check is done here and not in `checkTypeOfBinding`
  // because the l-valueness of the variable might change during
  // solving and that would not be reflected in the graph.
  if (!TypeVar->getImpl().canBindToLValue()) {
    for (auto *typeVar : referencedTypeVars) {
      if (typeVar->getImpl().canBindToLValue())
        return;
    }
  }

  // No binding can make a conflicting set less conflicted.
  if (IsConflicting && !CS.inSalvageMode())
    return;

  reduceBinding(binding);

  auto existing = Bindings.begin();
  while (existing != Bindings.end()) {
    auto result = subsumeBinding(binding, *existing);
    switch (result.kind) {
    case SubsumeBindingResult::BindingResultKind::Conflict:
      markConflicting(result.reason);
      if (!CS.inSalvageMode())
        return;
      // Keep both bindings to record the full conflict.
      ++existing;
      break;
    case SubsumeBindingResult::BindingResultKind::ExistingIsBetter:
      // Drop the new binding.
      return;
    case SubsumeBindingResult::BindingResultKind::NewIsBetter:
      // First, remove all of the adjacent type variables associated
      // with the existing binding.
      //
      // FIXME: This is wrong, because we don't maintain a "reference
      // count" for each adjacent variable, so we might remove one
      // prematurely.
      {
        SmallPtrSetVector<TypeVariableType *, 4> referencedVars;
        existing->BindingType->getTypeVariables(referencedVars);
        for (auto *var : referencedVars)
          ReferencedVars.erase(var);
      }

      // Remove the existing binding.
      existing = Bindings.erase(existing);
      break;
    case SubsumeBindingResult::BindingResultKind::KeepBoth:
      // Nothing to do so far, keep the existing binding and move on.
      ++existing;
      break;
    }
  }

  // The new binding was not in conflict with or subsumed by anything else, so
  // record it.
  for (auto *var : referencedTypeVars)
    ReferencedVars.insert(var);

  DEBUG_ASSERT(std::find(Bindings.begin(), Bindings.end(), binding)
               == Bindings.end());
  Bindings.push_back(std::move(binding));
}

void BindingSet::determineLiteralCoverage() {
  if (Literals.empty())
    return;

  bool allowsNil = canBeNil();

  for (auto &literal : Literals) {
    if (!literal.viableAsBinding())
      continue;

    for (auto binding = Bindings.begin(); binding != Bindings.end();
         ++binding) {
      bool isCovered = false;
      Type adjustedTy;

      std::tie(isCovered, adjustedTy) =
          literal.isCoveredBy(*binding, allowsNil, CS);

      if (!isCovered)
        continue;

      literal.setCoveredBy(binding->getSource());

      if (adjustedTy) {
        auto newBinding = binding->withType(adjustedTy);
        (void)Bindings.erase(binding);

        addBinding(newBinding);

        // Note the fact that we modified the binding set.
        markDirty();
      }

      break;
    }
  }
}

static int rankConversionKind(Constraint *constraint, ConstraintSystem &cs) {
  switch (constraint->getKind()) {
  case ConstraintKind::Bind:
  case ConstraintKind::Equal:
    return 0;
  case ConstraintKind::OptionalObject:
  case ConstraintKind::SubclassOf:
    return 10;
  case ConstraintKind::Subtype:
  case ConstraintKind::Conversion:
    return 20;
  case ConstraintKind::ArgumentConversion:
  case ConstraintKind::OperatorArgumentConversion:
    return 30;
  case ConstraintKind::Defaultable:
    return 40;
  default:
    ABORT([&](llvm::raw_ostream &out) {
      out << "Unexpected constraint: ";
      constraint->print(out, &cs.getASTContext().SourceMgr);
      out << "\n";
    });
  }
}

/// Without the DisableEnumerateSupertypes upcoming feature enabled, we cannot
/// promote certain supertype bindings to exact, because then
/// enumerateDirectSupertypes() won't run.
static bool isSupertypeEligibleForPromotionWhenHacksAreOn(Type t) {
  if (t->is<DynamicSelfType>())
    return false;

  if (auto *archetypeTy = t->getAs<ArchetypeType>())
    if (archetypeTy->getSuperclass())
      return false;

  auto *classDecl = t->getClassDecl();
  if (classDecl && classDecl->getSuperclassDecl())
    return false;

  return true;
}

void BindingSet::promoteBindings() {
  const auto &opts = CS.getASTContext().TypeCheckerOpts;
  if (!opts.SolverEnablePromoteSupertypes)
    return;

  // Narrow hack until we can remove enumerateDirectSupertypes().
  bool beConservativeWithSuperclassBindings =
      opts.SolverEnableEnumerateSupertypes;

  // FIXME: Get this working in diagnostic mode too.
  if (CS.shouldAttemptFixes())
    return;

  // Can't do anything if this type variable appears in invariant position
  // within some other unsolved constraint.
  if (isDelayed() || !Info.AdjacentVars.empty())
    return;

  unsigned supertypeCount = 0;
  std::optional<PotentialBinding> promotedSupertype;

  unsigned subtypeCount = 0;
  std::optional<PotentialBinding> promotedSubtype;

  bool considerSupertypes =
      Info.SupertypeOf.empty() &&
      Info.SupertypeDelay.empty();

  bool considerSubtypes =
      Info.SubtypeOf.empty() &&
      Info.SubtypeDelay.empty();

  if (!considerSupertypes && !considerSubtypes)
    return;

  auto conformsToAll = [&](const PotentialBinding &binding) {
    return llvm::all_of(Protocols, [&](ProtocolDecl *proto) -> bool {
      // The function type could be not yet fully resolved to determine
      // whether it conforms to the given protocol or not.
      if (auto *fnType = binding.BindingType->getAs<FunctionType>()) {
        if (fnType->hasTypeDependencyFor(proto))
          return false;
      }

      return !CS.lookupConformance(binding.BindingType, proto).isInvalid();
    });
  };

  for (const auto binding : Bindings) {
    switch (binding.Kind) {
    case AllowedBindingKind::Supertypes:
      if (considerSupertypes) {
        // FIXME: Also check if Optional<T> conforms to all protocols
        // and satisfies the subtype binding
        if (conformsToAll(binding)) {
          if (beConservativeWithSuperclassBindings &&
              !isSupertypeEligibleForPromotionWhenHacksAreOn(binding.BindingType)) {
            LLVM_DEBUG(llvm::dbgs() << "Binding not eligible for promotion "
                                    << "because we might have to enumerate supertypes");
            return;
          }

          ++supertypeCount;
          promotedSupertype = binding;
        }
      }
      break;

    case AllowedBindingKind::Subtypes:
      if (considerSubtypes) {
        // FIXME: If T = Optional<U>, check if U conforms to all protocols
        // and satisfies the supertype binding
        if (conformsToAll(binding)) {
          ++subtypeCount;
          promotedSubtype = binding;
        }
      }

      break;

    case AllowedBindingKind::Exact:
    case AllowedBindingKind::Fallback:
      break;
    }
  }

  auto promoteBinding = [&](PotentialBinding &&binding) {
    // This binding will subsume all existing non-fallback bindings.
    binding.Kind = AllowedBindingKind::Exact;
    addBinding(binding);

    // If this is a type variable representing closure result,
    // which is on the right-side of some relational constraint
    // let's have it try `Void` as well because there is an
    // implicit conversion `() -> T` to `() -> Void` and this
    // helps to avoid creating a thunk to support it.
    // Avoid doing this is we already have a hole binding since
    // introducing Void will just cause local solution ambiguities.
    auto *locator = TypeVar->getImpl().getLocator();
    if (locator->isLastElement<LocatorPathElt::ClosureResult>() &&
        !binding.BindingType->is<HoleType>()) {
      auto voidType = CS.getASTContext().TheEmptyTupleType;
      addBinding(binding.withSameSource(
          voidType, AllowedBindingKind::Fallback));
    }
  };

  auto promoteSupertypeBinding = [&](const char *reason) {
    LLVM_DEBUG(llvm::dbgs() << "Promote supertype to exact, " << reason << "\n";
               dump(llvm::dbgs(), 0);
               llvm::dbgs() << "\n");
    promoteBinding(*std::move(promotedSupertype));
  };

  auto promoteSubtypeBinding = [&](const char *reason) {
    LLVM_DEBUG(llvm::dbgs() << "Promote subtype to exact, " << reason << "\n";
               dump(llvm::dbgs(), 0);
               llvm::dbgs() << "\n");
    promoteBinding(*std::move(promotedSubtype));
  };

  // This is in service of a hack, see below.
  auto labelsMismatch = [&](TupleType *lhsTuple, TupleType *rhsTuple) -> bool {
    if (lhsTuple->getNumElements() != rhsTuple->getNumElements())
      return false;

    for (unsigned i : indices(lhsTuple->getElements())) {
      auto &lhsElt = lhsTuple->getElement(i);
      auto &rhsElt = rhsTuple->getElement(i);
      if (lhsElt.hasName() &&
          rhsElt.hasName() &&
          lhsElt.getName() != rhsElt.getName())
        return true;
    }

    return false;
  };

  if (subtypeCount == 1) {
    // First, handle the case where we have both a subtype and a supertype binding.
    if (supertypeCount == 1) {
      // If we have something like this:
      //
      //  (x: Int, y: Int) conv $T0
      //  $T0 subtype (xx: Int, yy: Int)
      //
      // Due to source compatibility, subtype constraints in some cases allow
      // mismatched tuple labels, whereas conversion constraints do not. So
      // in this case, we continue to prefer the supertype binding, despite
      // anything else below.
      //
      // FIXME: If we can remove the AllowTupleLabelMismatch hack, we can remove this
      // special case.
      if (auto *tupleSubtype = promotedSubtype->BindingType->getAs<TupleType>()) {
        if (auto *tupleSupertype = promotedSupertype->BindingType->getAs<TupleType>()) {
          if (labelsMismatch(tupleSubtype, tupleSupertype)) {
            promoteSupertypeBinding("tuple");
            return;
          }
        }
      }

      // Three cases where we prefer the subtype binding:
      //
      // 1) If the subtype binding is for a @convention(c) type, we prefer it always
      // because conversion *to* @convention(c) only works with a closure literal
      // known to have no captures; conversion *from* @convention(c) to an ordinary
      // function type always succeeds.
      auto isCFunctionType = [](Type t) -> bool {
        if (auto *funcTy = t->getAs<FunctionType>()) {
          return funcTy->getExtInfo().getRepresentation()
            == FunctionType::Representation::CFunctionPointer;
        }

        return false;
      };

      bool isConversionToCFunction =
          isCFunctionType(promotedSubtype->BindingType
              ->lookThroughAllOptionalTypes());

      if (isConversionToCFunction) {
        promoteSubtypeBinding("@convention(c) conversion");
        return;
      }

      // 2) If the subtype binding comes from a weaker form of conversion constraint,
      // and we have a pointer conversion, for example:
      //
      //   Array<T> arg conv $T1
      //   $T1 conv UnsafePointer<T>
      //
      // We have to bind $T1 to UnsafePointer<T> and not Array<T>, because
      // conv constraints do not allow array-to-pointer conversions.
      auto *first = promotedSupertype->getSource();
      auto *second = promotedSubtype->getSource();
      if (rankConversionKind(second, CS) < rankConversionKind(first, CS)) {
        bool isConversionToPointer = !!promotedSubtype->BindingType
                ->lookThroughAllOptionalTypes()->getAnyPointerElementType();

        // Case 1
        if (isConversionToPointer) {
          promoteSubtypeBinding("pointer conversion");
          return;
        }
      }

      // 3) If we have something like this:
      //
      //  S conv $T0
      //  $T0 bind any Sendable
      //
      // There is some backward compatibility logic for @preconcurrency which delays
      // the bind constraint, and it shows up for us as a Subtype binding. Since in
      // fact this binding must be exact, we prefer it over the supertype binding.
      //
      // Note that for the other direction, any Sendable bind $T0, we already get a
      // supertype binding, and that will be what's preferred anyway.
      if (second->getKind() == ConstraintKind::Bind) {
        promoteSubtypeBinding("bind");
        return;
      }
    }

    // One final case where we prefer the subtype binding. If this type variable
    // represents a closure result, this allows us to push the conversion into
    // the closure body. This avoids wrapping the closure in a function conversion
    // thunk.
    if (TypeVar->getImpl().isClosureResultType()) {
      promoteSubtypeBinding("closure result");
      return;
    }
  }

  // Otherwise, prefer to promote the supertype binding.
  if (supertypeCount == 1) {
    promoteSupertypeBinding("preferred");
    return;
  }

  // There was no supertype binding to promote, so take another look at the
  // subtype binding.
  if (subtypeCount == 1) {
    // For now, only do this for ternary results.
    //
    // FIXME: Figure out when it is safe to do it in general.
    if (TypeVar->getImpl().isTernary()) {
      promoteSubtypeBinding("ternary");
      return;
    }
  }
}

void BindingSet::coalesceIntegerAndFloatLiteralRequirements() {
  decltype(Literals)::iterator intLiteral = Literals.end();
  decltype(Literals)::iterator floatLiteral = Literals.end();

  for (auto iter = Literals.begin(); iter != Literals.end(); ++iter) {
    auto *protocol = iter->getProtocol();

    if (protocol->isSpecificProtocol(
            KnownProtocolKind::ExpressibleByIntegerLiteral)) {
      intLiteral = iter;
    }

    if (protocol->isSpecificProtocol(
            KnownProtocolKind::ExpressibleByFloatLiteral)) {
      floatLiteral = iter;
    }
  }

  if (intLiteral != Literals.end() &&
      floatLiteral != Literals.end()) {
    Literals.erase(intLiteral);
  }
}

void BindingSet::possiblyDropDefaults() {
  if (Defaults.empty())
    return;

  if (!Literals.empty())
    return;

  // FIXME: Remove this.
  bool allowTypeVariableJoins =
      CS.getASTContext().TypeCheckerOpts.SolverEnableTypeVariableJoins;

  bool anySupertypeBindings = false;
  bool anyNonJoinableSupertypeBindings = false;
  for (const auto &binding : Bindings) {
    if (binding.Kind == AllowedBindingKind::Supertypes) {
      anySupertypeBindings = true;
      if (!binding.isViableForJoinOrMeet(allowTypeVariableJoins))
        anyNonJoinableSupertypeBindings = true;
    }
  }

  if (!anySupertypeBindings || anyNonJoinableSupertypeBindings)
    return;

  auto found = llvm::find_if(Defaults, [](Constraint *constraint) {
        return (constraint->getKind() == ConstraintKind::Defaultable &&
                (constraint->getSecondType()->isAny() ||
                 constraint->getSecondType()->isAnyHashable()));
      });
  if (found != Defaults.end()) {
    LLVM_DEBUG(
      llvm::dbgs() << "Dropping default constraint: ";
      (*found)->print(llvm::dbgs(), &TypeVar->getASTContext().SourceMgr, 0));
    Defaults.erase(found);
  }
}

void PotentialBindings::inferFromLiteral(Constraint *constraint,
                                         bool recordChange) {
  ASSERT(TypeVar);
  ASSERT(isDirectRequirement(CS, TypeVar, constraint));

  auto *protocol = constraint->getProtocol();

  for (const auto &literal : Literals) {
    if (literal.getProtocol() == protocol)
      return;
  }
  
  Type defaultType;
  // `ExpressibleByNilLiteral` doesn't have a default type.
  if (!protocol->isSpecificProtocol(
          KnownProtocolKind::ExpressibleByNilLiteral)) {
    defaultType = TypeChecker::getDefaultType(protocol, CS.DC);
  }

  // "recordChange" flag is necessary here because this method is also called
  // from Change::undo().
  if (CS.solverState && recordChange)
    CS.recordChange(SolverTrail::Change::AddedLiteral(TypeVar, constraint));

  Literals.emplace_back(protocol, constraint, defaultType, /*isDirect=*/true);
}

bool BindingSet::operator==(const BindingSet &other) const {
  if (ReferencedVars != other.ReferencedVars)
    return false;

  if (Bindings.size() != other.Bindings.size())
    return false;

  for (unsigned i : indices(Bindings)) {
    const auto &x = Bindings[i];
    const auto &y = other.Bindings[i];

    if (x.BindingType.getPointer() != y.BindingType.getPointer() ||
        x.Kind != y.Kind)
      return false;
  }

  if (Literals.size() != other.Literals.size())
    return false;

  for (unsigned i : indices(Literals)) {
    auto &x = Literals[i];
    auto &y = other.Literals[i];

    if (x.Source != y.Source ||
        x.DefaultType.getPointer() != y.DefaultType.getPointer() ||
        x.IsDirectRequirement != y.IsDirectRequirement) {
      return false;
    }
  }

  if (Defaults.size() != other.Defaults.size())
    return false;

  for (auto i : indices(Defaults)) {
    auto *x = Defaults[i];
    auto *y = other.Defaults[i];
    if (x != y)
      return false;
  }

  return true;
}

BindingSet::BindingScore BindingSet::formBindingScore(const BindingSet &b) {
  // If there are no bindings available but this type
  // variable represents a closure - let's consider it
  // as having a single non-default binding - that would
  // be a type inferred based on context.
  // It's considered to be non-default for purposes of
  // ranking because we'd like to prioritize resolving
  // closures to gain more information from their bodies.
  unsigned numBindings = b.Bindings.size() + b.getNumViableLiteralBindings();
  auto numNonDefaultableBindings = numBindings > 0 ? numBindings
                                   : b.TypeVar->getImpl().isClosureType() ? 1
                                                                          : 0;

  return std::make_tuple(b.isHole(), numNonDefaultableBindings == 0,
                         b.isDelayed(), b.isSubtypeOfExistentialType(),
                         b.involvesTypeVariables(),
                         static_cast<unsigned char>(b.getLiteralForScore()),
                         -numNonDefaultableBindings);
}

bool BindingSet::operator<(const BindingSet &other) {
  if (!CS.shouldAttemptFixes()) {
    if (isConflicting() != other.isConflicting())
      return isConflicting();

    unsigned xExactBindings = getNumExactBindings();
    unsigned yExactBindings = other.getNumExactBindings();

    // Always prefer a binding set with one exact binding over anything else.
    if (xExactBindings == 1 && yExactBindings != 1)
      return true;

    // Anything else is worse than a binding set with one exact binding.
    if (xExactBindings != 1 && yExactBindings == 1)
      return false;

    // If both have one exact binding, it shouldn't matter which one we pick,
    // so intentionally skip the rest of the ranking logic.
    if (xExactBindings == 1 && yExactBindings == 1)
      return false;

    // For any other combination, do the old ranking.
  }

  auto xScore = formBindingScore(*this);
  auto yScore = formBindingScore(other);

  if (xScore < yScore)
    return true;

  if (yScore < xScore)
    return false;

  auto xDefaults = getNumViableDefaultableBindings();
  auto yDefaults = other.getNumViableDefaultableBindings();

  // If there is a difference in number of default types,
  // prioritize bindings with fewer of them.
  if (xDefaults != yDefaults)
    return xDefaults < yDefaults;

  // If neither type variable is a "hole" let's check whether
  // there is a subtype relationship between them and prefer
  // type variable which represents superclass first in order
  // for "subtype" type variable to attempt more bindings later.
  // This is required because algorithm can't currently infer
  // bindings for subtype transitively through superclass ones.
  if (!(std::get<0>(xScore) && std::get<0>(yScore))) {
    if (Info.isSubtypeOf(other.getTypeVariable()))
      return false;

    if (other.Info.isSubtypeOf(getTypeVariable()))
      return true;
  }

  // As a last resort, let's check if the bindings are
  // potentially incomplete, and if so, let's de-prioritize them.
  return isPotentiallyIncomplete() < other.isPotentiallyIncomplete();
}

#define BINDING_CONSTRAINT_ADDITION(PropertyName, Storage)            \
  void PotentialBindings::record##PropertyName(Constraint *constraint) {       \
    if (CS.solverState)                                                        \
      CS.recordChange(                                                         \
          SolverTrail::Change::Added##PropertyName(TypeVar, constraint));      \
    Storage.push_back(constraint);                                             \
  }
#define BINDING_VAR_RELATION_ADDITION(RelationName, Storage)                   \
  void PotentialBindings::record##RelationName(TypeVariableType *typeVar,      \
                                               Constraint *originator) {       \
    if (CS.solverState)                                                        \
      CS.recordChange(SolverTrail::Change::Added##RelationName(                \
          TypeVar, typeVar, originator));                                      \
    Storage.emplace_back(typeVar, originator);                                 \
  }
#define BINDING_TYPE_RELATION_ADDITION(RelationName, Storage)                  \
  void PotentialBindings::record##RelationName(Type type,                      \
                                               Constraint *originator) {       \
    if (CS.solverState)                                                        \
      CS.recordChange(SolverTrail::Change::Added##RelationName(                \
          TypeVar, type, originator));                                         \
    Storage.emplace_back(type, originator);                                    \
  }
#include "swift/Sema/CSTrail.def"

const BindingSet *ConstraintSystem::determineBestBindings() {
  // Look for potential type variable bindings.
  BindingSet *bestBindings = nullptr;

  // First, let's construct a BindingSet for each type variable,
  // from its PotentialBindings.
  for (auto *typeVar : getTypeVariables()) {
    auto &node = CG[typeVar];

    // If the type variable has been bound to a fixed type, we won't
    // be considering it any further. Clear its binding set if it
    // has one and move on.
    if (typeVar->getImpl().hasRepresentativeOrFixed()) {
      node.resetBindingSet();
      continue;
    }

    // If we don't have a binding set yet, compute one.
    if (!node.hasBindingSet()) {
      node.initBindingSet();
      continue;
    }

    // If the node has a binding set already, check if it needs to
    // be recomputed. This is the case if the PotentialBindings
    // changed since last time, or if any of the "transitive inference"
    // steps below changed the BindingSet for any reason.
    if (!node.getBindingSet().isUpToDate()) {
      ++NumBindingSetsRecomputed;
      node.resetBindingSet();
      node.initBindingSet();
    } else {
      ++NumBindingSetsSkipped;
      node.getBindingSet().resetTransitiveProtocols();
    }
  }

  // Now let's perform transitive inference and ranking.
  for (auto *typeVar : getTypeVariables()) {
    auto &node = CG[typeVar];
    if (!node.hasBindingSet())
      continue;

    auto &bindings = node.getBindingSet();

    // ****
    // If any of the below change the binding set, they must also call
    // markDirty().
    // ****

#define EXPENSIVE_CHECK 0
#if EXPENSIVE_CHECK
    BindingSet saved(*this, typeVar, node.getPotentialBindings());
    ASSERT(bindings.getGenerationNumber() == saved.getGenerationNumber());
    if (bindings != saved) {
      ABORT([&](auto &out) {
        out << "Binding set differs from freshly-recomputed one\n";
        out << "\nold: ";
        bindings.dump(out, 0);
        out << "\nnew: ";
        saved.dump(out, 0);
      });
    }
#endif

    // Special handling for key paths.
    bindings.inferTransitiveKeyPathBindings();
    if (!bindings.finalizeKeyPathBindings())
      continue;

    // Special handling for "leading-dot" unresolved member references,
    // like .foo.
    bindings.inferTransitiveUnresolvedMemberRefBindings();
    bindings.finalizeUnresolvedMemberChainResult();

    // Before attempting to infer transitive bindings let's check
    // whether there are any viable "direct" bindings associated with
    // current type variable, if there are none - it means that this type
    // variable could only be used to transitively infer bindings for
    // other type variables and can't participate in ranking.
    //
    // Viable bindings include - any types inferred from constraints
    // associated with given type variable, any default constraints,
    // or any conformance requirements to literal protocols with can
    // produce a default type.
    bool isViable = bindings.isViable();

    bindings.inferTransitiveSupertypeBindings();
    bindings.determineLiteralCoverage();

    // The passes above can find a conflict after construction.
    // TODO: Revisit when the transitive passes change.
    if (bindings.isConflicting() && bindings.isDirty())
      bindings.setConflictedBindings();

#if EXPENSIVE_CHECK
    if (!bindings.isDirty() && saved != bindings) {
      ABORT([&](auto &out) {
        out << "Binding set changed but wasn't dirty\n";
        out << "\nold: ";
        saved.dump(out, 0);
        out << "\nnew: ";
        bindings.dump(out, 0);
      });
    }
#endif

    if (!isViable)
      continue;

    // If these are the first bindings, or they are better than what
    // we saw before, use them instead.
    if (!bestBindings || bindings < *bestBindings)
      bestBindings = &bindings;
  }

  if (isDebugMode()) {
    bool first = true;

    for (auto *typeVar : getTypeVariables()) {
      auto &node = CG[typeVar];
      if (!node.hasBindingSet())
        continue;

      const auto &bindings = node.getBindingSet();

      if (bindings.hasViableBindings()) {
        if (first) {
          llvm::errs().indent(solverState->getCurrentIndent())
              << "(Potential Binding(s)\n";
          first = false;
        }
        auto &log = llvm::errs().indent(solverState->getCurrentIndent() + 2);
        bindings.dump(log, solverState->getCurrentIndent() + 2);
        log << "\n";
      }
    }

    if (!first) {
      auto &log = llvm::errs().indent(solverState->getCurrentIndent());
      log << ")\n";
    }
  }

  if (bestBindings) {
    bestBindings->coalesceIntegerAndFloatLiteralRequirements();
    bestBindings->possiblyDropDefaults();
  }

  return bestBindings;
}

void BindingSet::addDefault(Constraint *constraint) {
  if (CONDITIONAL_ASSERT_enabled()) {
    for (auto *other : Defaults) {
      ASSERT(other != constraint);
    }
  }
  Defaults.push_back(constraint);
}

bool LiteralRequirement::isCoveredBy(AllowedBindingKind kind, Type type,
                                     ConstraintSystem &CS) const {
  if (CS.lookupConformance(type, getProtocol()))
    return true;

  if (!hasDefaultType())
    return false;

  auto defaultType = getDefaultType();
  if (defaultType->hasUnboundGenericType()) {
    // For generic literal types, check whether we already have a
    // specialization of this generic within our list.
    // FIXME: This assumes that, e.g., the default literal
    // int/float/char/string types are never generic.
    auto nominal = defaultType->getAnyNominal();
    return nominal && nominal == type->getAnyNominal();
  } else {
    switch (kind) {
    case AllowedBindingKind::Exact:
    case AllowedBindingKind::Fallback:
      return type->isEqual(defaultType);

    case AllowedBindingKind::Supertypes:
      if (!type->getAnyNominal() && !type->isExistentialType())
        return false;
      return canConvertTo(CS.CC, defaultType, type);

    case AllowedBindingKind::Subtypes:
      if (!type->getAnyNominal() && !type->isExistentialType())
        return false;
      return canConvertTo(CS.CC, type, defaultType);
    }
    llvm_unreachable("covered switch");
  }
}

std::pair<bool, Type>
LiteralRequirement::isCoveredBy(const PotentialBinding &binding, bool canBeNil,
                                ConstraintSystem &CS) const {
  auto type = binding.BindingType;
  switch (binding.Kind) {
  case AllowedBindingKind::Fallback:
    return std::make_pair(false, Type());

  case AllowedBindingKind::Exact:
    type = binding.BindingType;
    break;

  case AllowedBindingKind::Subtypes:
  case AllowedBindingKind::Supertypes:
    type = binding.BindingType->getRValueType();
    break;
  }

  bool requiresUnwrap = false;
  do {
    // Conformance check on type variable would always return true,
    // but type variable can't cover anything until it's bound.
    if (type->isTypeVariableOrMember() || type->is<HoleType>())
      return std::make_pair(false, Type());

    if (isCoveredBy(binding.Kind, type, CS)) {
      return std::make_pair(true, requiresUnwrap ? type : Type());
    }

    // Can't unwrap optionals if there is `ExpressibleByNilLiteral`
    // conformance requirement placed on the type variable.
    if (canBeNil)
      return std::make_pair(false, Type());

    // If this literal protocol is not a direct requirement it
    // would not be possible to change optionality while inferring
    // bindings for a supertype, so this hack doesn't apply.
    if (!isDirectRequirement())
      return std::make_pair(false, Type());

    // If we're allowed to bind to subtypes, look through optionals.
    // FIXME: This is really crappy special case of computing a reasonable
    // result based on the given constraints.
    if (binding.Kind == AllowedBindingKind::Subtypes) {
      if (auto objTy = type->getOptionalObjectType()) {
        requiresUnwrap = true;
        type = objTy;
        continue;
      }
    }

    return std::make_pair(false, Type());
  } while (true);
}

void PotentialBindings::addPotentialBinding(PotentialBinding binding) {
  ASSERT(TypeVar);
  assert(!binding.BindingType->is<ErrorType>());

  // If the type variable can't bind to an lvalue, make sure the
  // type we pick isn't an lvalue.
  if (!TypeVar->getImpl().canBindToLValue() &&
      binding.BindingType->hasLValueType()) {
    binding = binding.withType(binding.BindingType->getRValueType());
  }

  LLVM_DEBUG(
    PrintOptions PO = PrintOptions::forDebugging();
    llvm::dbgs() << "Recording ";
    TypeVar->print(llvm::dbgs(), PO);
    llvm::dbgs() << " ";
    binding.print(llvm::dbgs(), PO);
    llvm::dbgs() << " from ";
    if (auto *constraint = dyn_cast<Constraint *>(binding.BindingSource)) {
      constraint->print(llvm::dbgs(), &TypeVar->getASTContext().SourceMgr, 0);
    } else {
      auto *locator = cast<ConstraintLocator *>(binding.BindingSource);
      locator->dump(&TypeVar->getASTContext().SourceMgr, llvm::dbgs());
    }
    llvm::dbgs() << "\n");

  if (CS.solverState)
    CS.recordChange(SolverTrail::Change::AddedBinding(TypeVar, binding));

  Bindings.push_back(std::move(binding));
}

/// Check whether the given type can be used as a binding for the given
/// type variable.
///
/// \returns true if the binding is okay.
bool swift::constraints::inference::checkTypeOfBinding(
    TypeVariableType *typeVar, Type type) {
  // If the type references the type variable, don't permit the binding.
  if (type->hasTypeVariable()) {
    SmallPtrSetVector<TypeVariableType *, 4> referencedTypeVars;
    type->getTypeVariables(referencedTypeVars);
    if (referencedTypeVars.count(typeVar))
      return false;
  }

  {
    auto objectTy = type->getWithoutSpecifierType();

    // We don't allow binding type variables to other type variables, or
    // to type variables wrapped in lvalue types.
    if (objectTy->is<TypeVariableType>())
      return false;

    // If the type is a one-element tuple containing a type variable,
    // don't try binding it, instead wait until the pack is expanded.
    if (auto *tupleTy = objectTy->getAs<TupleType>()) {
      if (tupleTy->getNumElements() == 1 &&
          tupleTy->getElementType(0)->isTypeVariableOrMember()) {
        return false;
      }
    }

    // Don't bind to a dependent member type, even if it's currently
    // wrapped in any number of optionals, because binding producer
    // might unwrap and try to attempt it directly later.
    if (objectTy->lookThroughAllOptionalTypes()->is<DependentMemberType>())
      return false;
  }

  // Okay, allow the binding.
  return true;
}

bool BindingSet::favoredOverDisjunction(Constraint *disjunction) const {
  if (isHole())
    return false;

  if (!CS.shouldAttemptFixes()) {
    if (getNumExactBindings() == 1)
      return true;
  }

  if (isDelayed())
    return false;

  // If this bindings are for a closure and there are no holes,
  // it shouldn't matter whether it there are any type variables
  // or not because e.g. parameter type can have type variables,
  // but we still want to resolve closure body early (instead of
  // attempting any disjunction) to gain additional contextual
  // information.
  if (TypeVar->getImpl().isClosureType()) {
    auto boundType = disjunction->getNestedConstraints()[0]->getFirstType();
    // If disjunction is attempting to bind a type variable, let's
    // favor closure because it would add additional context, otherwise
    // if it's something like a collection (where it has to pick
    // between a conversion and bridging conversion) or concrete
    // type let's prefer the disjunction.
    //
    // We are looking through optionals here because it could be
    // a situation where disjunction is formed to match optionals
    // either as deep equality or optional-to-optional conversion.
    // Such type variables might be connected to closure as well
    // e.g. when result type is optional, so it makes sense to
    // open closure before attempting such disjunction.
    return boundType->lookThroughAllOptionalTypes()->is<TypeVariableType>();
  }

  // If this is a collection literal type, it's preferrable to bind it
  // early (unless it's delayed) to connect all of its elements even
  // if it doesn't have any bindings.
  if (TypeVar->getImpl().isCollectionLiteralType())
    return !involvesTypeVariables();

  // Don't prioritize type variables that don't have any direct bindings.
  if (Bindings.empty())
    return false;

  // Always prefer key path type if it has bindings and is not delayed
  // because that means that it was possible to infer its capability.
  if (TypeVar->getImpl().isKeyPathType())
    return true;

  return !involvesTypeVariables();
}

bool BindingSet::favoredOverConjunction(Constraint *conjunction) const {
  if (CS.shouldAttemptFixes() && isHole()) {
    if (forClosureResult() || forGenericParameter() || isForPatternDecl())
      return false;
  }

  if (!CS.shouldAttemptFixes()) {
    if (getNumExactBindings() == 1)
      return true;
  }

  auto *locator = conjunction->getLocator();
  if (locator->directlyAt<ClosureExpr>()) {
    auto *closure = castToExpr<ClosureExpr>(locator->getAnchor());

    if (auto transform = CS.getAppliedResultBuilderTransform(closure)) {
      // Conjunctions that represent closures with result builder transformed
      // bodies could be attempted right after their resolution if they meet
      // all of the following criteria:
      //
      // - Builder type doesn't have any unresolved generic parameters;
      // - Closure doesn't have any parameters;
      // - The contextual result type is either concrete or opaque type.
      auto contextualType = transform->contextualType;
      if (!(contextualType && contextualType->is<FunctionType>()))
        return true;

      auto *contextualFnType =
          CS.simplifyType(contextualType)->castTo<FunctionType>();
      {
        auto resultType = contextualFnType->getResult();
        if (resultType->hasTypeVariable()) {
          auto *typeVar = resultType->getAs<TypeVariableType>();
          // If contextual result type is represented by an opaque type,
          // it's a strong indication that body is self-contained, otherwise
          // closure might rely on external types flowing into the body for
          // disambiguation of `build{Partial}Block` or `buildFinalResult`
          // calls.
          if (!(typeVar && typeVar->getImpl().isOpaqueType()))
            return true;
        }
      }

      // If some of the closure parameters are unresolved, the conjunction
      // has to be delayed to give them a chance to be inferred.
      if (llvm::any_of(contextualFnType->getParams(), [](const auto &param) {
            return param.getPlainType()->hasTypeVariable();
          }))
        return true;

      // Check whether conjunction has any unresolved type variables
      // besides the variable that represents the closure.
      //
      // Conjunction could refer to declarations from outer context
      // (i.e. a variable declared in the outer closure) or generic
      // parameters of the builder type), if any of such references
      // are not yet inferred the conjunction has to be delayed.
      auto *closureType = CS.getType(closure)->castTo<TypeVariableType>();
      return llvm::any_of(
          conjunction->getTypeVariables(), [&](TypeVariableType *typeVar) {
            return (typeVar != closureType &&
                    CS.simplifyType(typeVar)->hasTypeVariable());
          });
    }
  }

  // If key path capability is not yet determined it cannot be favored
  // over a conjunction because:
  // 1. There could be no other bindings and that would mean that
  //    key path would be selected even though it's not yet ready.
  // 2. A conjunction could be the source of type context for the key path.
  if (TypeVar->getImpl().isKeyPathType() && isDelayed())
    return false;

  return true;
}

BindingSet ConstraintSystem::getBindingsFor(TypeVariableType *typeVar) {
  assert(typeVar->getImpl().getRepresentative(nullptr) == typeVar &&
         "not a representative");
  assert(!typeVar->getImpl().getFixedType(nullptr) && "has a fixed type");

  BindingSet bindings(*this, typeVar, CG[typeVar].getPotentialBindings());

  (void) bindings.finalizeKeyPathBindings();
  bindings.finalizeUnresolvedMemberChainResult();
  bindings.determineLiteralCoverage();
  bindings.coalesceIntegerAndFloatLiteralRequirements();

  // The passes above can find a conflict after construction.
  // TODO: Revisit when the transitive passes change.
  if (bindings.isConflicting() && bindings.isDirty())
    bindings.setConflictedBindings();

  return bindings;
}

/// Check whether this is a dependent member type T.[P]Element where P is some
/// protocol inheriting from Sequence, or T.[P]ArrayLiteralElement where P is
/// some protocol inheriting from ExpressibleByArrayLiteral.
static bool isInterestingElementType(ConstraintKind forKind, Type type,
                                     TypeVariableType *forBase) {
  if (forKind != ConstraintKind::Bind && forKind != ConstraintKind::Equal)
    return false;

  auto *memberTy = type->getAs<DependentMemberType>();
  if (!memberTy)
    return false;

  if (memberTy->getBase()->getAs<TypeVariableType>() != forBase)
    return false;

  auto *assocTypeDecl = memberTy->getAssocType();
  if (!assocTypeDecl)
    return false;

  auto &ctx = memberTy->getASTContext();
  KnownProtocolKind kind;
  if (assocTypeDecl->getName() == ctx.Id_Element) {
    kind = KnownProtocolKind::Sequence;
  } else if (assocTypeDecl->getName() == ctx.Id_ArrayLiteralElement) {
    kind = KnownProtocolKind::ExpressibleByArrayLiteral;
  } else {
    return false;
  }

  auto *proto = assocTypeDecl->getAssociatedTypeAnchor()->getProtocol();
  return proto->isSpecificProtocol(kind);
}

std::optional<PotentialBinding>
PotentialBindings::inferFromRelational(Constraint *constraint) {
  ASSERT(TypeVar);
  assert(constraint->getClassification() ==
             ConstraintClassification::Relational &&
         "only relational constraints handled here");

  LLVM_DEBUG(
      llvm::dbgs() << "inferFromRelational(";
      TypeVar->print(llvm::dbgs(), PrintOptions::forDebugging());
      llvm::dbgs() << ", ";
      constraint->print(llvm::dbgs(), &CS.getASTContext().SourceMgr, 0);
      llvm::dbgs() << ")\n");

  auto first = CS.simplifyType(constraint->getFirstType());
  auto second = CS.simplifyType(constraint->getSecondType());

#define DEBUG_BAILOUT(msg)                                              \
  LLVM_DEBUG(                                                           \
      PrintOptions PO = PrintOptions::forDebugging();                   \
      llvm::dbgs() << msg << " ";                                       \
      TypeVar->print(llvm::dbgs(), PO);                                 \
      llvm::dbgs() << " from ";                                         \
      constraint->print(llvm::dbgs(), &CS.getASTContext().SourceMgr);   \
      llvm::dbgs() << "\n");

  if (first->is<TypeVariableType>() && first->isEqual(second)) {
    DEBUG_BAILOUT("First is second");
    return std::nullopt;
  }

  Type type;
  AllowedBindingKind kind;
  if (first->getAs<TypeVariableType>() == TypeVar) {
    // Upper bound for this type variable:
    //
    // $T0 conv Foo
    type = second;
    kind = AllowedBindingKind::Subtypes;
  } else if (second->getAs<TypeVariableType>() == TypeVar) {
    // Lower bound for this type variable:
    //
    // Foo conv $T0
    type = first;
    kind = AllowedBindingKind::Supertypes;
  } else {
    // Infer a binding from `inout $T <convertible to> Unsafe*Pointer<...>?`.
    //
    // This has to be a Fallback binding, because if $T is later bound to
    // an Array type, more conversion possibilities appear.
    if (first->is<InOutType>() &&
        first->getInOutObjectType()->getAs<TypeVariableType>() == TypeVar) {
      if (auto pointeeTy = second->lookThroughAllOptionalTypes()
                               ->getAnyPointerElementType()) {
        if (!pointeeTy->isTypeVariableOrMember()) {
          return PotentialBinding(pointeeTy, AllowedBindingKind::Fallback,
                                  constraint);
        }
      }
    }

    // If the left-hand side of a relational constraint is a
    // type variable representing a closure type, let's delay
    // attempting any bindings related to any type variables
    // on the other side since it could only be either a closure
    // parameter or a result type, and we can't get a full set
    // of bindings for them until closure's body is opened.
    if (auto *typeVar = first->getAs<TypeVariableType>()) {
      if (typeVar->getImpl().isClosureType()) {
        DEBUG_BAILOUT("Delayed (1)");
        recordDelayedBy(constraint);
        return std::nullopt;
      }
    }

    // Now, consider constraints of the form:
    //
    // $T.A conv ...
    // ... conv $T.A
    auto *firstTypeVar = first->getDependentMemberRoot()->getAs<TypeVariableType>();
    auto *secondTypeVar = second->getDependentMemberRoot()->getAs<TypeVariableType>();

    if (!firstTypeVar && !secondTypeVar) {
      // This constraint will simplify into smaller constraints.
      // Don't record anything.
      DEBUG_BAILOUT("Neither side has a type variable root");
      return std::nullopt;
    }

    // The remaining case is that our type variable appears somewhere
    // inside the constraint.
    //
    // Eg, if we're currently looking at $T0, we must record adjacency to $T1
    // because once $T1 is bound, we might get a more precise supertype bound
    // for $T0:
    //
    // $T1 conv [$T0]
    // $T1.A conv [$T0]
    //
    // Note that if we have this, where we're looking at $T0, we do not
    // record anything, because binding $T1 does not generate new bindings
    // for $T0:
    //
    // $T1 conv [$T0.A]
    if (firstTypeVar) {
      TypeVarOccurrences result;
      getTypeVariablesWithVariance(&result, second, TypePosition::Contravariant);

      if (result.invariant.count(TypeVar))
        recordAdjacentVar(firstTypeVar, constraint);
      if (result.covariant.count(TypeVar))
        recordSubtypeDelay(firstTypeVar, constraint);
      if (result.contravariant.count(TypeVar))
        recordSupertypeDelay(firstTypeVar, constraint);

    // The other direction:
    //
    // [$T0] conv $T1
    // [$T0] conv $T1.A
    } else if (secondTypeVar) {
      TypeVarOccurrences result;
      getTypeVariablesWithVariance(&result, first, TypePosition::Covariant);

      if (result.invariant.count(TypeVar))
        recordAdjacentVar(secondTypeVar, constraint);
      if (result.covariant.count(TypeVar))
        recordSubtypeDelay(secondTypeVar, constraint);
      if (result.contravariant.count(TypeVar))
        recordSupertypeDelay(secondTypeVar, constraint);
    }

    // If we have a constraint that looks like this, record an element type:
    //
    // $T0.Element bind X
    if (firstTypeVar == TypeVar &&
        isInterestingElementType(constraint->getKind(), first, TypeVar)) {
      recordElementType(second, constraint);

    // And the other direction:
    //
    // X bind $T0.Element
    } else if (secondTypeVar == TypeVar &&
               isInterestingElementType(constraint->getKind(), second, TypeVar)) {
      recordElementType(first, constraint);
    }

    return std::nullopt;
  }

  // Do not attempt to bind to ErrorType.
  if (type->hasError()) {
    DEBUG_BAILOUT("Has error");
    return std::nullopt;
  }

  // Situations like `v.<member> = { ... }` where member is overloaded.
  // We need to wait until member is resolved otherwise there is a risk
  // of losing some of the contextual attributes important for the closure
  // such as @Sendable and global actor.
  if (TypeVar->getImpl().isClosureType() &&
      kind == AllowedBindingKind::Subtypes) {
    if (type->isTypeVariableOrMember() &&
        constraint->getLocator()->directlyAt<AssignExpr>()) {
      recordDelayedBy(constraint);
    }
  }

  if (TypeVar->getImpl().getLocator()) {
    // Don't allow a protocol type to get propagated from the base to the result
    // type of a chain, Result should always be a concrete type which conforms
    // to the protocol inferred for the base.
    if (constraint->getKind() == ConstraintKind::UnresolvedMemberChainBase &&
        kind == AllowedBindingKind::Subtypes &&
        type->is<ProtocolType, ProtocolCompositionType>()) {
      DEBUG_BAILOUT("Unresolved member chain base");
      return std::nullopt;
    }
  }

  if (constraint->getKind() == ConstraintKind::LValueObject) {
    // Allow l-value type inference from its object type, but
    // not the other way around, that would be handled by constraint
    // simplification.
    if (kind == AllowedBindingKind::Subtypes) {
      if (type->isTypeVariableOrMember()) {
        if (type->is<TypeVariableType>()) {
          DEBUG_BAILOUT("Unsolved l-value object");
          recordLValueOf(constraint);
          return std::nullopt;
        }

        DEBUG_BAILOUT("Disallowed l-value inference");
        return std::nullopt;
      }

      type = LValueType::get(type);
    } else {
      // Right-hand side of the l-value object constraint can only
      // be bound via constraint simplification when l-value type
      // is inferred or contextually from other constraints.
      DEBUG_BAILOUT("Delayed (2)");
      recordDelayedBy(constraint);
      return std::nullopt;
    }
  }

  // If the source of the binding is 'OptionalObject' constraint
  // and type variable is on the left-hand side, that means
  // that it _has_ to be of optional type, since the right-hand
  // side of the constraint is object type of the optional.
  if (constraint->getKind() == ConstraintKind::OptionalObject &&
      kind == AllowedBindingKind::Subtypes) {
    type = OptionalType::get(type);
  }

  // If the type we'd be binding to is a dependent member, don't try to
  // resolve this type variable yet.
  if (type->getWithoutSpecifierType()
          ->lookThroughAllOptionalTypes()
          ->is<DependentMemberType>()) {
    SmallPtrSetVector<TypeVariableType *, 4> referencedVars;
    type->getTypeVariables(referencedVars);

    bool containsSelf = false;
    for (auto *var : referencedVars) {
      // Add all type variables encountered in the type except
      // to the current type variable.
      if (var != TypeVar) {
        recordAdjacentVar(var, constraint);
        continue;
      }

      containsSelf = true;
    }

    // If inferred type doesn't contain the current type variable,
    // let's mark bindings as delayed until dependent member type
    // is resolved.
    if (!containsSelf)
      recordDelayedBy(constraint);

    DEBUG_BAILOUT("Dependent member");
    return std::nullopt;
  }

  // Check whether we can perform this binding.
  if (!checkTypeOfBinding(TypeVar, type)) {
    auto *bindingTypeVar = type->getRValueType()->getAs<TypeVariableType>();

    if (!bindingTypeVar) {
      DEBUG_BAILOUT("Not a type variable");
      return std::nullopt;
    }

    // If current type variable is associated with a code completion token
    // it's possible that it doesn't have enough contextual information
    // to be resolved to anything, so let's note that fact in the potential
    // bindings and use it when forming a hole if there are no other bindings
    // available.
    if (auto *locator = bindingTypeVar->getImpl().getLocator()) {
      if (locator->directlyAt<CodeCompletionExpr>())
        AssociatedCodeCompletionToken = locator->getAnchor();
    }

    switch (constraint->getKind()) {
    case ConstraintKind::Subtype:
    case ConstraintKind::SubclassOf:
    case ConstraintKind::Conversion:
    case ConstraintKind::ArgumentConversion:
    case ConstraintKind::OperatorArgumentConversion: {
      if (kind == AllowedBindingKind::Subtypes) {
        recordSubtypeOf(bindingTypeVar, constraint);
      } else {
        assert(kind == AllowedBindingKind::Supertypes);
        recordSupertypeOf(bindingTypeVar, constraint);
      }

      break;
    }

    case ConstraintKind::Bind:
    case ConstraintKind::BindParam:
    case ConstraintKind::Equal: {
      recordEquivalentTo(bindingTypeVar, constraint);
      recordAdjacentVar(bindingTypeVar, constraint);
      break;
    }

    case ConstraintKind::UnresolvedMemberChainBase: {
      recordEquivalentTo(bindingTypeVar, constraint);

      // Don't record adjacency between base and result types,
      // this is just an auxiliary constraint to enforce ordering.
      break;
    }

    case ConstraintKind::OptionalObject: {
      // Type variable that represents an object type of
      // an un-inferred optional is adjacent to a type
      // variable that presents such optional (`bindingTypeVar`
      // in this case).
      if (kind == AllowedBindingKind::Supertypes) {
        recordAdjacentVar(bindingTypeVar, constraint);

        // If we don't know the lvalue status of the left-hand
        // side yet, our type variable might still become an
        // lvalue type.
        if (bindingTypeVar->getImpl().canBindToLValue())
          recordDelayedBy(constraint);
      }
      break;
    }

    default:
      break;
    }

    return std::nullopt;
  }

  if (TypeVar->getImpl().isKeyPathType()) {
    // If contextual type is an existential with a superclass
    // constraint, let's try to infer a key path type from it.
    if (kind == AllowedBindingKind::Subtypes) {
      if (type->isExistentialType()) {
        auto layout = type->getExistentialLayout();
        if (auto superclass = layout.explicitSuperclass) {
          if (superclass->isKnownKeyPathType()) {
            type = superclass;
          }
        }
      }
    }
  }

  if (TypeVar->getImpl().isKeyPathSubscriptIndex()) {
    // Key path subscript index can only be a r-value non-optional
    // type that is a subtype of a known KeyPath type.
    type = type->getRValueType();

    // If argument to a key path subscript is an existential,
    // we can erase it to superclass (if any) here and solver
    // will perform the opening if supertype turns out to be
    // a valid key path type of its subtype.
    if (kind == AllowedBindingKind::Supertypes) {
      if (type->isExistentialType()) {
        auto layout = type->getExistentialLayout();
        if (auto superclass = layout.explicitSuperclass) {
          type = superclass;
        }
      }
    }
  }

  // If our binding choice is a function type and we're attempting
  // to bind to a type variable that is the result of opening a
  // generic parameter, strip the noescape bit so that we only allow
  // bindings of escaping functions in this position. We do this
  // because within the generic function we have no indication of
  // whether the parameter is a function type and if so whether it
  // should be allowed to escape. As a result we allow anything
  // passed in to escape.
  if (auto *fnTy = type->getAs<AnyFunctionType>()) {
    // Since inference now happens during constraint generation,
    // this hack should be allowed in both `Solving`
    // (during non-diagnostic mode) and `ConstraintGeneration` phases.
    if (isGenericParameter(TypeVar) && !CS.inSalvageMode()) {
      type = fnTy->withExtInfo(fnTy->getExtInfo().withNoEscape(false));
    }
  }

  // Make sure we aren't trying to equate type variables with different
  // lvalue-binding rules.
  if (auto otherTypeVar = type->getAs<TypeVariableType>()) {
    if (TypeVar->getImpl().canBindToLValue() !=
        otherTypeVar->getImpl().canBindToLValue()) {
      DEBUG_BAILOUT("LValue mismatch");
      return std::nullopt;
    }
  }

  if (type->is<InOutType>() && !TypeVar->getImpl().canBindToInOut())
    type = LValueType::get(type->getInOutObjectType());
  if (type->is<LValueType>() && !TypeVar->getImpl().canBindToLValue())
    type = type->getRValueType();

  // BindParam constraints are not reflexive and must be treated specially.
  if (constraint->getKind() == ConstraintKind::BindParam) {
    switch (kind) {
    case AllowedBindingKind::Subtypes: {
      if (auto *lvt = type->getAs<LValueType>()) {
        type = InOutType::get(lvt->getObjectType());
      }
      kind = AllowedBindingKind::Exact;
      break;
    }
    case AllowedBindingKind::Supertypes: {
      if (auto *iot = type->getAs<InOutType>()) {
        type = LValueType::get(iot->getObjectType());
      }
      kind = AllowedBindingKind::Exact;
      break;
    }
    case AllowedBindingKind::Exact:
    case AllowedBindingKind::Fallback:
      break;
    }
  }

  // We allow a funny function conversion (...) -> T conv (...) -> Void
  // in locations with single expression closures (SEC), regardless of the
  // declared type. To handle this correctly, we must avoid binding to Void too
  // soon, and thus produce a Fallback binding when the constraint locator has
  // result conversion kind indicating (SEC), or if TypeVar or any member of its
  // equivalence class has a locator with the same property.
  // The constraint locator check identifies cases with a concrete result type but a
  // type variable inside the closure
  // The type variable locator check handles the other cases, including where equivalence
  // class merging has made the closure result non-representative.
  if (kind == AllowedBindingKind::Subtypes && type->isVoid()) {
    auto conRKind = CS.getImpliedResultConversionKind(constraint->getLocator());
    if (conRKind == ConstraintSystem::ImpliedResultConversionKind::ToVoid ||
        isToVoidTypeVar(TypeVar, &CS)) {
      kind = AllowedBindingKind::Fallback;
    }
  }

  // Void passed on from a closure result is the implied-result conversion,
  // not a lower bound.
  if (kind == AllowedBindingKind::Supertypes && type->isVoid()) {
    if (auto *resultTV =
            constraint->getFirstType()->getAs<TypeVariableType>()) {
      if (isToVoidTypeVar(resultTV, &CS))
        kind = AllowedBindingKind::Fallback;
    }
  }

  // Likewise, an uninhabited type converts to any implied result, so
  // produce a Fallback binding rather than a supertype bound.
  if (kind == AllowedBindingKind::Supertypes && type->isUninhabited()) {
    auto conRKind = CS.getImpliedResultConversionKind(constraint->getLocator());
    if (conRKind != ConstraintSystem::ImpliedResultConversionKind::None)
      kind = AllowedBindingKind::Fallback;
  }

  return PotentialBinding{type, kind, constraint};
}

#undef DEBUG_BAILOUT

bool PotentialBindings::isToVoidTypeVar(TypeVariableType *typeVar,
                                        ConstraintSystem *CS) {
  if (CS->getImpliedResultConversionKind(typeVar->getImpl().getLocator()) ==
      ConstraintSystem::ImpliedResultConversionKind::ToVoid)
    return true;
  auto &typeNode = CS->getConstraintGraph()[typeVar];
  auto equivalenceClass = typeNode.getEquivalenceClass();
  for (auto tv : equivalenceClass) {
    auto tvRKind =
        CS->getImpliedResultConversionKind(tv->getImpl().getLocator());
    if (tvRKind == ConstraintSystem::ImpliedResultConversionKind::ToVoid) {
      return true;
    }
  }
  return false;
}

/// Retrieve the set of potential type bindings for the given
/// representative type variable, along with flags indicating whether
/// those types should be opened.
void PotentialBindings::infer(Constraint *constraint) {
  ASSERT(TypeVar);

  if (!Constraints.insert(constraint))
    return;

  GenerationNumber = CS.getNextBindingGenerationNumber();

  // Record the change, if there are active scopes.
  if (CS.solverState)
    CS.recordChange(
        SolverTrail::Change::AddedConstraintToInference(TypeVar, constraint));

  switch (constraint->getKind()) {
  case ConstraintKind::Bind:
  case ConstraintKind::Equal:
  case ConstraintKind::BindParam:
  case ConstraintKind::BindToPointerType:
  case ConstraintKind::Subtype:
  case ConstraintKind::SubclassOf:
  case ConstraintKind::Conversion:
  case ConstraintKind::ArgumentConversion:
  case ConstraintKind::OperatorArgumentConversion:
  case ConstraintKind::OptionalObject:
  case ConstraintKind::UnresolvedMemberChainBase:
  case ConstraintKind::LValueObject: {
    auto binding = inferFromRelational(constraint);
    if (!binding)
      break;

    addPotentialBinding(*binding);
    break;
  }
  case ConstraintKind::KeyPathApplication: {
    // If this variable is in the application projected result type, delay
    // binding until we've bound other type variables in the key-path
    // application constraint. This ensures we try to bind the key path type
    // first, which can allow us to discover additional bindings for the result
    // type.
    auto third = CS.simplifyType(constraint->getThirdType());

    TypeVarOccurrences result;
    getTypeVariablesWithVariance(&result, third, TypePosition::Invariant);
    if (result.invariant.count(TypeVar)) {
      recordDelayedBy(constraint);
    }

    break;
  }

  case ConstraintKind::NonisolatedConformsTo:
  case ConstraintKind::ConformsTo:
    // Conformances are applicable only to the types they are
    // placed on. They could be transferred to supertypes
    // but that happens separately.
    if (!isDirectRequirement(CS, TypeVar, constraint))
      break;

    if (constraint->getSecondType()->is<ProtocolType>())
      recordProtocol(constraint);
    break;

  case ConstraintKind::BridgingConversion:
  case ConstraintKind::CheckedCast:
  case ConstraintKind::EscapableFunctionOf:
  case ConstraintKind::DeinitableFunctionOf:
  case ConstraintKind::OpenedExistentialOf:
  case ConstraintKind::KeyPath:
  case ConstraintKind::SyntacticElement:
  case ConstraintKind::Conjunction:
  case ConstraintKind::BindTupleOfFunctionParams:
  case ConstraintKind::ShapeOf:
  case ConstraintKind::ExplicitGenericArguments:
  case ConstraintKind::PackElementOf:
  case ConstraintKind::SameShape:
  case ConstraintKind::MaterializePackExpansion:
  case ConstraintKind::ForEachElement:
    // Constraints from which we can't do anything.
    break;

  case ConstraintKind::LiteralConformsTo: {
    // Literal conformances are applicable only to the types they
    // are placed on. They could be transferred to supertypes
    // but that happens separately.
    if (!isDirectRequirement(CS, TypeVar, constraint))
      break;

    inferFromLiteral(constraint);
    break;
  }

  case ConstraintKind::Defaultable:
  case ConstraintKind::FallbackType: {
    // Defaults and fallbacks are applicable only to the types
    // they are associated with. Defaults could be transferred
    // to supertypes but that happens separately.
    if (!isDirectRequirement(CS, TypeVar, constraint))
      break;

    auto newDefault = constraint->getSecondType();
    // Don't record duplicate default types.
    if (llvm::any_of(Defaults, [&](Constraint *existingDefault) {
          return existingDefault->getSecondType()->isEqual(newDefault);
        }))
      break;

    recordDefault(constraint);
    break;
  }

  // For now let's avoid inferring protocol requirements from
  // this constraint, but in the future we could do that to
  // to filter bindings.
  case ConstraintKind::TransitivelyConformsTo:
    break;

  case ConstraintKind::DynamicTypeOf: {
    // Direct binding of the left-hand side could result
    // in `DynamicTypeOf` failure if right-hand side is
    // bound (because 'Bind' requires equal types to
    // succeed), or left is bound to Any which is not an
    // [existential] metatype.
    auto dynamicType = constraint->getFirstType();
    if (auto *tv = dynamicType->getAs<TypeVariableType>()) {
      if (tv->getImpl().getRepresentative(nullptr) == TypeVar) {
        recordDelayedBy(constraint);
        break;
      }
    }

    // This is right-hand side, let's continue.
    break;
  }

  case ConstraintKind::Disjunction:
    recordDelayedBy(constraint);
    break;

  case ConstraintKind::ApplicableFunction:
  case ConstraintKind::DynamicCallableApplicableFunction: {
    auto overloadTy = constraint->getSecondType();
    // If current type variable represents an overload set
    // being applied to the arguments, it can't be delayed
    // by application constraints, because it doesn't
    // depend on argument/result types being resolved first.
    if (overloadTy->isEqual(TypeVar))
      break;

    LLVM_FALLTHROUGH;
  }

  case ConstraintKind::BindOverload: {
    recordDelayedBy(constraint);
    break;
  }

  case ConstraintKind::ValueMember:
  case ConstraintKind::UnresolvedValueMember:
  case ConstraintKind::PropertyWrapper: {
    // If current type variable represents a member type of some reference,
    // it would be bound once member is resolved either to a actual member
    // type or to a hole if member couldn't be found.
    auto memberTy = constraint->getSecondType()->castTo<TypeVariableType>();

    if (memberTy->getImpl().hasRepresentativeOrFixed()) {
      if (auto type = memberTy->getImpl().getFixedType(/*record=*/nullptr)) {
        // It's possible that member has been bound to some other type variable
        // instead of merged with it because it's wrapped in an l-value type.
        if (type->getWithoutSpecifierType()->isEqual(TypeVar)) {
          recordDelayedBy(constraint);
          break;
        }
      } else {
        memberTy = memberTy->getImpl().getRepresentative(/*record=*/nullptr);
      }
    }

    if (memberTy == TypeVar)
      recordDelayedBy(constraint);

    break;
  }

  case ConstraintKind::OneWayEqual:{
    // Don't produce any bindings if this type variable is on the left-hand
    // side of a one-way binding.
    auto firstType = constraint->getFirstType();
    if (auto *tv = firstType->getAs<TypeVariableType>()) {
      if (tv->getImpl().getRepresentative(nullptr) == TypeVar) {
        recordDelayedBy(constraint);
        break;
      }
    }

    break;
  }
  }
}

void PotentialBindings::retract(Constraint *constraint) {
  ASSERT(TypeVar);

  if (!Constraints.remove(constraint))
    return;

  GenerationNumber = CS.getNextBindingGenerationNumber();

  // Record the change, if there are active scopes.
  if (CS.solverState)
    CS.recordChange(SolverTrail::Change::RetractedConstraintFromInference(
        TypeVar, constraint));

  LLVM_DEBUG(
    llvm::dbgs() << Constraints.size() << " " << Bindings.size() << " "
                 << AdjacentVars.size() << " " << SubtypeDelay.size() << " "
                 << SupertypeDelay.size() << " " << DelayedBy.size() << " "
                 << LValueOf.size() << " " << SubtypeOf.size() << " "
                 << SupertypeOf.size() << " " << EquivalentTo.size() << " "
                 << ElementTypes.size() << "\n");

  Bindings.erase(
      llvm::remove_if(Bindings,
                      [&](const PotentialBinding &binding) {
                        if (binding.getSource() == constraint) {
                          if (CS.solverState) {
                            CS.recordChange(SolverTrail::Change::RetractedBinding(
                                TypeVar, binding));
                          }
                          return true;
                        }
                        return false;
                      }),
      Bindings.end());

  Literals.erase(
      llvm::remove_if(Literals,
                      [&](const LiteralRequirement &literal) {
                        if (literal.getSource() == constraint) {
                          if (CS.solverState) {
                            CS.recordChange(SolverTrail::Change::RetractedLiteral(
                                TypeVar, constraint));
                          }
                          return true;
                        }
                        return false;
                      }),
      Literals.end());

#define BINDING_CONSTRAINT_RETRACTION(PropertyName, Storage)                   \
  Storage.erase(                                                               \
      llvm::remove_if(Storage,                                                 \
                      [&](Constraint *other) {                                 \
                        if (other == constraint) {                             \
                          if (CS.solverState) {                                \
                            CS.recordChange(                                   \
                                SolverTrail::Change::Retracted##PropertyName(  \
                                    TypeVar, constraint));                     \
                          }                                                    \
                          return true;                                         \
                        }                                                      \
                        return false;                                          \
                      }),                                                      \
      Storage.end());

#define BINDING_VAR_RELATION_RETRACTION(RelationName, Storage)                 \
  Storage.erase(                                                               \
      llvm::remove_if(Storage,                                                 \
                      [&](std::pair<TypeVariableType *, Constraint *> pair) {  \
                        if (pair.second == constraint) {                       \
                          if (CS.solverState) {                                \
                            CS.recordChange(                                   \
                                SolverTrail::Change::Retracted##RelationName(  \
                                    TypeVar, pair.first, pair.second));        \
                          }                                                    \
                          return true;                                         \
                        }                                                      \
                        return false;                                          \
                      }),                                                      \
      Storage.end());

#define BINDING_TYPE_RELATION_RETRACTION(RelationName, Storage)                \
  Storage.erase(                                                               \
      llvm::remove_if(Storage,                                                 \
                      [&](std::pair<Type, Constraint *> pair) {                \
                        if (pair.second == constraint) {                       \
                          if (CS.solverState) {                                \
                            CS.recordChange(                                   \
                                SolverTrail::Change::Retracted##RelationName(  \
                                    TypeVar, pair.first, pair.second));        \
                          }                                                    \
                          return true;                                         \
                        }                                                      \
                        return false;                                          \
                      }),                                                      \
      Storage.end());
#include "swift/Sema/CSTrail.def"
}

void PotentialBindings::reset() {
  if (CONDITIONAL_ASSERT_enabled()) {
    ASSERT(Constraints.empty());
    ASSERT(Bindings.empty());
    ASSERT(DelayedBy.empty());
    ASSERT(AdjacentVars.empty());
    ASSERT(EquivalentTo.empty());
    ASSERT(LValueOf.empty());
    ASSERT(SubtypeOf.empty());
    ASSERT(SubtypeDelay.empty());
    ASSERT(SupertypeOf.empty());
    ASSERT(SupertypeDelay.empty());
    ASSERT(ElementTypes.empty());
  }

  TypeVar = nullptr;
  AssociatedCodeCompletionToken = ASTNode();
}

void PotentialBindings::printVars(llvm::raw_ostream &out, unsigned indent,
                                  bool showVia) const {
  auto PO = PrintOptions::forDebugging();

  auto printVars = [&](ArrayRef<std::pair<TypeVariableType *, Constraint *>> pairs) {
    interleave(
        pairs,
        [&](std::pair<TypeVariableType *, Constraint *> pair) {
          out << pair.first->getString(PO);
          if (pair.first->getImpl().getFixedType(/*record=*/nullptr))
            out << " (fixed)";
          if (showVia) {
            out << " via ";
            pair.second->print(out, &CS.getASTContext().SourceMgr, indent,
                               /*skipLocator=*/true);
          }
        },
        [&out]() { out << ", "; });
  };

  if (!EquivalentTo.empty()) {
    out << "[equivalent to: ";
    printVars(EquivalentTo);
    out << "] ";
  }

  if (!AdjacentVars.empty()) {
    out << "[adjacent to: ";
    printVars(AdjacentVars);
    out << "] ";
  }

  if (!SupertypeOf.empty()) {
    out << "[supertype of: ";
    printVars(SupertypeOf);
    out << "] ";
  }

  if (!SupertypeDelay.empty()) {
    out << "[supertype delayed by: ";
    printVars(SupertypeDelay);
    out << "] ";
  }

  if (!SubtypeOf.empty()) {
    out << "[subtype of: ";
    printVars(SubtypeOf);
    out << "] ";
  }

  if (!SubtypeDelay.empty()) {
    out << "[subtype delayed by: ";
    printVars(SubtypeDelay);
    out << "] ";
  }

  if (!ElementTypes.empty()) {
    out << "[element types: ";
    interleave(
        ElementTypes,
        [&](std::pair<Type, Constraint *> pair) {
          out << pair.first.getString(PO);
        },
        [&out]() { out << ", "; });
    out << "] ";
  }
}

void PotentialBindings::dump(llvm::raw_ostream &out, unsigned indent) const {
  if (TypeVar) {
    out << "Potential bindings for ";
    TypeVar->getImpl().print(out);
    out << "\n";
  } else {
    out << "<<No type variable assigned>>\n";
  }

  out << "generation: " << GenerationNumber << " ";

  out << "[constraints: ";
  interleave(
      Constraints,
      [&](Constraint *constraint) {
        constraint->print(out, &CS.getASTContext().SourceMgr, indent,
                          /*skipLocator=*/true);
      },
      [&out]() { out << ", "; });
  out << "] ";

  printVars(out, indent, /*skipVia=*/false);
}

void BindingSet::forEachLiteralRequirement(
    llvm::function_ref<void(KnownProtocolKind)> callback) const {
  for (const auto &info : Literals) {
    // Only uncovered defaultable literal protocols participate.
    if (!info.viableAsBinding())
      continue;
    
    if (auto protocolKind = info.getProtocol()->getKnownProtocolKind())
      callback(*protocolKind);
  }
}

LiteralBindingKind BindingSet::getLiteralForScore() const {
  LiteralBindingKind kind = LiteralBindingKind::None;

  forEachLiteralRequirement([&](KnownProtocolKind protocolKind) {
    switch (protocolKind) {
    case KnownProtocolKind::ExpressibleByDictionaryLiteral:
    case KnownProtocolKind::ExpressibleByArrayLiteral:
    case KnownProtocolKind::ExpressibleByStringInterpolation:
      kind = LiteralBindingKind::Collection;
      break;

    case KnownProtocolKind::ExpressibleByFloatLiteral:
      kind = LiteralBindingKind::Float;
      break;

    default:
      if (kind != LiteralBindingKind::Collection)
        kind = LiteralBindingKind::Atom;
      break;
    }
  });
  return kind;
}

unsigned BindingSet::getNumViableLiteralBindings() const {
  return llvm::count_if(Literals, [&](const auto &literal) {
    return literal.viableAsBinding();
  });
}

/// Return string for atomic literal kinds (integer, string, & boolean) for
/// printing in debug output.
static std::string getAtomLiteralAsString(ExprKind EK) {
#define ENTRY(Kind, String)                                                    \
  case ExprKind::Kind:                                                         \
    return String
  switch (EK) {
    ENTRY(IntegerLiteral, "integer");
    ENTRY(StringLiteral, "string");
    ENTRY(BooleanLiteral, "boolean");
    ENTRY(NilLiteral, "nil");
  default:
    return "";
  }
#undef ENTRY
}

/// Return string for collection literal kinds (interpolated string, array,
/// dictionary) for printing in debug output.
static std::string getCollectionLiteralAsString(KnownProtocolKind KPK) {
#define ENTRY(Kind, String)                                                    \
  case KnownProtocolKind::Kind:                                                \
    return String
  switch (KPK) {
    ENTRY(ExpressibleByDictionaryLiteral, "dictionary");
    ENTRY(ExpressibleByArrayLiteral, "array");
    ENTRY(ExpressibleByStringInterpolation, "interpolated string");
  default:
    return "";
  }
#undef ENTRY
}

void BindingSet::dump(llvm::raw_ostream &out, unsigned indent) const {
  PrintOptions PO = PrintOptions::forDebugging();

  if (auto typeVar = getTypeVariable()) {
    typeVar->getImpl().print(out);
    out << " ";
  }

  std::vector<std::string> attributes;
  if (isDirectHole())
    attributes.push_back("hole");
  switch (getLValueState()) {
  case KnownLValueKind::Unknown:
    attributes.push_back("maybe_lvalue");
    break;
  case KnownLValueKind::LValue:
    attributes.push_back("definitely_lvalue");
    break;
  case KnownLValueKind::RValue:
    break;
  }

  if (isPotentiallyIncomplete())
    attributes.push_back("potentially_incomplete");
  if (isDelayed())
    attributes.push_back("delayed");
  if (isSubtypeOfExistentialType())
    attributes.push_back("subtype_of_existential");
  if (isDirty())
    attributes.push_back("dirty");
  if (isConflicting())
    attributes.push_back("conflicting");
  if (!attributes.empty()) {
    out << "[attributes: ";
    interleaveComma(attributes, out);
  }
  
  auto literalKind = getLiteralForScore();
  if (literalKind != LiteralBindingKind::None) {
    if (!attributes.empty()) {
      out << ", ";
    } else {
      out << "[attributes: ";
    }
    out << "[literal: ";
    switch (literalKind) {
    case LiteralBindingKind::Atom: {
      if (auto atomKind = TypeVar->getImpl().getAtomicLiteralKind()) {
        out << getAtomLiteralAsString(*atomKind);
      }
      break;
    }
    case LiteralBindingKind::Collection: {
      std::vector<std::string> collectionLiterals;
      forEachLiteralRequirement([&](KnownProtocolKind protocolKind) {
        collectionLiterals.push_back(
            getCollectionLiteralAsString(protocolKind));
      });
      interleaveComma(collectionLiterals, out);
      break;
    }
    case LiteralBindingKind::Float:
    case LiteralBindingKind::None:
      out << getLiteralBindingKind(literalKind).str();
      break;
    }
    if (attributes.empty()) {
      out << "]] ";
    } else {
      out << "]";
    }
  }
  if (!attributes.empty())
    out << "] ";

  if (!Protocols.empty()) {
    out << "[protocols: ";
    SmallVector<ProtocolDecl *, 2> protocols(Protocols.begin(), Protocols.end());
    llvm::sort(protocols,
               [](const ProtocolDecl *lhs, const ProtocolDecl *rhs) {
                 return TypeDecl::compare(lhs, rhs) < 0;
               });
    interleave(protocols,
               [&](const ProtocolDecl *proto) {
                 out << proto->getName();
               },
               [&out]() { out << ", "; });
    out << "] ";
  }

  Info.printVars(out, indent, /*showVia=*/false);

  if (!ReferencedVars.empty()) {
    out << "[references: ";
    interleave(ReferencedVars,
               [&](auto *typeVar) {
                 out << typeVar->getString(PO);
                 if (typeVar->getImpl().getFixedType(/*record=*/nullptr))
                   out << " (fixed)";
               },
               [&out]() { out << ", "; });
    out << "] ";
  }

  auto numDefaultable = getNumViableDefaultableBindings();
  if (numDefaultable > 0)
    out << "[defaultable bindings: " << numDefaultable << "] ";

  out << "[potential bindings: ";
  SmallVector<PrintableBinding, 2> potentialBindings;
  for (const auto &binding : Bindings) {
    switch (binding.Kind) {
    case AllowedBindingKind::Exact:
      potentialBindings.push_back(
          PrintableBinding::exact(binding.BindingType));
      break;
    case AllowedBindingKind::Supertypes:
      potentialBindings.push_back(
          PrintableBinding::supertypesOf(binding.BindingType));
      break;
    case AllowedBindingKind::Subtypes:
      potentialBindings.push_back(
          PrintableBinding::subtypesOf(binding.BindingType));
      break;
    case AllowedBindingKind::Fallback:
      potentialBindings.push_back(
          PrintableBinding::fallback(binding.BindingType));
      break;
    }
  }
  for (const auto &literal : Literals) {
    potentialBindings.push_back(PrintableBinding::literalDefaultType(
        literal.hasDefaultType()
        ? literal.getDefaultType()
        : Type(),
        literal.viableAsBinding()));
  }
  if (potentialBindings.empty()) {
    out << "<none>";
  } else {
    interleave(
        potentialBindings,
        [&](const PrintableBinding &binding) { binding.print(out, PO); },
        [&] { out << ", "; });
  }
  out << "]";

  if (!Defaults.empty()) {
    out << " [defaults: ";
    interleave(
        Defaults,
        [&](Constraint *constraint) {
          auto defaultBinding =
              PrintableBinding::exact(constraint->getSecondType());
          defaultBinding.print(out, PO);
        },
        [&] { out << ", "; });
    out << "]";
  }
  
}
