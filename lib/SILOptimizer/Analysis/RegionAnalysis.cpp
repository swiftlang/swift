//===--- RegionAnalysis.cpp -----------------------------------------------===//
//
// This source file is part of the Swift.org open source project
//
// Copyright (c) 2014 - 2023 Apple Inc. and the Swift project authors
// Licensed under Apache License v2.0 with Runtime Library Exception
//
// See https://swift.org/LICENSE.txt for license information
// See https://swift.org/CONTRIBUTORS.txt for the list of Swift project authors
//
//===----------------------------------------------------------------------===//

#define DEBUG_TYPE "send-non-sendable"

#include "swift/SILOptimizer/Analysis/RegionAnalysis.h"

#include "swift/AST/ASTWalker.h"
#include "swift/AST/Expr.h"
#include "swift/AST/LifetimeDependence.h"
#include "swift/AST/Type.h"
#include "swift/Basic/FrozenMultiMap.h"
#include "swift/Basic/SmallBitVector.h"
#include "swift/SIL/BasicBlockData.h"
#include "swift/SIL/DynamicCasts.h"
#include "swift/SIL/MemAccessUtils.h"
#include "swift/SIL/OperandDatastructures.h"
#include "swift/SIL/OwnershipUtils.h"
#include "swift/SIL/PatternMatch.h"
#include "swift/SIL/SILBasicBlock.h"
#include "swift/SIL/SILFunction.h"
#include "swift/SIL/SILInstruction.h"
#include "swift/SIL/Test.h"
#include "swift/SILOptimizer/PassManager/Transforms.h"
#include "swift/SILOptimizer/Utils/PartitionUtils.h"
#include "llvm/ADT/DenseMap.h"
#include "llvm/Support/Debug.h"

using namespace swift;
using namespace swift::PartitionPrimitives;
using namespace swift::PatternMatch;
using namespace swift::regionanalysisimpl;

//===----------------------------------------------------------------------===//
//                              MARK: Utilities
//===----------------------------------------------------------------------===//

namespace {

using OperandRefRangeTransform = std::function<Operand *(Operand &)>;
using OperandRefRange =
    iterator_range<llvm::mapped_iterator<MutableArrayRef<Operand>::iterator,
                                         OperandRefRangeTransform>>;

} // anonymous namespace

static OperandRefRange makeOperandRefRange(MutableArrayRef<Operand> input) {
  auto toOperand = [](Operand &operand) { return &operand; };
  auto baseRange = llvm::make_range(input.begin(), input.end());
  return llvm::map_range(baseRange, OperandRefRangeTransform(toOperand));
}

std::optional<ApplyIsolationCrossing>
regionanalysisimpl::getApplyIsolationCrossing(SILInstruction *inst) {
  if (ApplyExpr *apply = inst->getLoc().getAsASTNode<ApplyExpr>())
    if (auto crossing = apply->getIsolationCrossing())
      return crossing;

  if (auto fas = FullApplySite::isa(inst)) {
    if (auto crossing = fas.getIsolationCrossing())
      return crossing;
  }

  return {};
}

//===----------------------------------------------------------------------===//
//                     MARK: AddressBaseComputingVisitor
//===----------------------------------------------------------------------===//

namespace {

/// A visitor that walks from uses -> def attempting to determine an object or
/// address base for the passed in address.
///
/// It also is used to determine if we are assigning into a part of an aggregate
/// or are assigning over an entire value.
///
/// RULES:
///
/// 1. We allow for sendable types to be rooted in non-Sendable types. We allow
/// for our caller to reason about this by placing in our metadata if the entire
/// search path was just sendable types. If any are non-Sendable except for our
/// base, we need to be more conservative.
///
/// 2. We stop when we find a non-Sendable type rooted in a Sendable type. In
/// such a case, we want to process the non-Sendable type as if it is rooted in
/// the Sendable type.
struct AddressBaseComputingVisitor
    : public AccessUseDefChainVisitor<AddressBaseComputingVisitor, SILValue> {
  bool isProjectedFromAggregate = false;

  enum class ImmutablePrefixProjectionPathState {
    Unknown,
    KnownImmutable,
    KnownMutable,
  };

  // We assume that our values are initially immutable and then conservatively
  // make them mutable.
  ImmutablePrefixProjectionPathState immutablePrefixProjectionPathState =
      ImmutablePrefixProjectionPathState::Unknown;

  void setPrefixProjectionPathState(bool isImmutable) {
    if (isImmutable) {
      immutablePrefixProjectionPathState =
          ImmutablePrefixProjectionPathState::KnownImmutable;
    } else {
      immutablePrefixProjectionPathState =
          ImmutablePrefixProjectionPathState::KnownMutable;
    }
  }

  SILValue value;

  /// Top level entrypoint.
  SILValue compute(SILValue initialValue) { return visitAll(initialValue); }

  /// Top level loop. Visited recursively in certain subroutines.
  SILValue visitAll(SILValue sourceAddr) {
    // If we have not yet found a value and our value is Sendable, then that is
    // our value. If we have already found a value, then we are done and are
    // searching for a base.
    if (!value && SILIsolationInfo::isSendable(sourceAddr))
      value = sourceAddr;

    SILValue result = visit(sourceAddr);
    if (!result)
      return sourceAddr;

    while (SILValue nextAddr = visit(result)) {
      result = nextAddr;
    }

    return result;
  }

  //===---
  // MARK: Base Accesses
  //

  /// Do not look through field.
  SILValue visitClassAccess(RefElementAddrInst *reai) {
    // If we do not have a let, we need to unset immutable prefix projection
    // path.
    setPrefixProjectionPathState(reai->getField()->isLet());
    return SILValue();
  }

  SILValue visitBoxAccess(ProjectBoxInst *projection) {
    SILValue box = projection->getOperand();
    if (auto boxType = box->getType().getAs<SILBoxType>()) {
      // Our prefix projection path is only immutable if all fields are
      // immutable.
      setPrefixProjectionPathState(
          llvm::all_of(range(boxType->getNumFields()), [&](unsigned index) {
            return !boxType->isFieldMutable(index);
          }));
    }
    return box;
  }

  SILValue visitValueToAddressAccess(ValueToAddressInst *vta) {
    return vta->getOperand();
  }

  /// If we have an unknown base, do not look through it and set
  /// hasImmutablePrefixProjectionPath to false so we are conservative.
  ///
  /// DISCUSSION: All bases that we handle should be handled by overwriting the
  /// individual base handling methods (e.x.: visitBoxAccess). See our super
  /// class.
  SILValue visitBase(SILValue base, AccessStorage::Kind kind) {
    setPrefixProjectionPathState(false /*is immutable*/);
    return SILValue();
  }

  /// Override AccessUseDefChainVisitor to ignore access markers and find the
  /// outer access base.
  ///
  /// DISCUSSION: We use this as an opportunity to turn off
  /// hasImmutablePrefixProjectionPath.
  SILValue visitNestedAccess(BeginAccessInst *access) {
    if (access->getAccessKind() != SILAccessKind::Read)
      setPrefixProjectionPathState(false /*is immutable*/);
    return visitAll(access->getSource());
  }

  /// Do not look through stack accesses, but also do not override
  /// hasImmutablePrefixProjectionPath.
  SILValue visitStackAccess(AllocStackInst *stack) { return SILValue(); }

  //===---
  // MARK: Non Base Visits
  //

  SILValue visitNonAccess(SILValue value) {
    // For now since it is late in 6.2, work around vector base addr not being
    // treated as a projection.
    if (auto *v = dyn_cast<VectorBaseAddrInst>(value)) {
      // This just adjusts the pointer... it shouldn't impact immutable prefix
      // projection path.
      isProjectedFromAggregate = true;
      return v->getOperand();
    }

    // If we have an unknown non-access, then set immutable prefix projection
    // path to false to be conservative.
    setPrefixProjectionPathState(false /*is immutable*/);
    return SILValue();
  }

  SILValue visitPhi(SILPhiArgument *phi) {
    llvm_unreachable("Should never hit this");
  }

  SILValue visitStorageCast(SingleValueInstruction *cast, Operand *sourceAddr,
                            AccessStorageCast castType) {
    // Be conservative and say that this breaks immutable prefix projection
    // path.
    setPrefixProjectionPathState(false /*is immutable*/);

    // If this is a type case, see if the result of the cast is sendable. In
    // such a case, we do not want to look through this cast.
    if (castType == AccessStorageCast::Type &&
        SILIsolationInfo::isSendable(cast))
      return SILValue();

    // Do not look through begin_borrow [var_decl]. They are start new semantic
    // values.
    //
    // This only comes up if a codegen pattern occurs where the debug
    // information is place on a debug_value instead of the alloc_box.
    if (auto *bbi = dyn_cast<BeginBorrowInst>(cast)) {
      if (bbi->isFromVarDecl())
        return SILValue();
    }

    // If we do not have an identity cast, mark this as if we are projecting out
    // of an aggregate that will require us to merge.
    isProjectedFromAggregate |= castType != AccessStorageCast::Identity;

    return sourceAddr->get();
  }

  SILValue visitAccessProjection(SingleValueInstruction *projInst,
                                 Operand *sourceAddr) {
    // See if this access projection is into a single element value. If so, we
    // do not want to treat this as a merge.
    if (auto p = Projection(projInst)) {
      switch (p.getKind()) {
      // Currently if we load and then project_box from a memory location,
      // we treat that as a projection. This follows the semantics/notes in
      // getAccessProjectionOperand.
      case ProjectionKind::Box: {
        SILValue box = cast<ProjectBoxInst>(projInst)->getOperand();
        if (auto boxType = box->getType().getAs<SILBoxType>()) {
          // Our prefix projection path is only immutable if all fields are
          // immutable.
          setPrefixProjectionPathState(
              llvm::all_of(range(boxType->getNumFields()), [&](unsigned index) {
                return !boxType->isFieldMutable(index);
              }));
        }
        return box;
      }
      case ProjectionKind::Upcast:
      case ProjectionKind::RefCast:
      case ProjectionKind::BlockStorageCast:
      case ProjectionKind::BitwiseCast:
      case ProjectionKind::Class:
      case ProjectionKind::TailElems:
        llvm_unreachable("Shouldn't see this here");
      case ProjectionKind::Index:
        // NOTE: Preserives immutability prefix path.

        // Index is always a merge.
        isProjectedFromAggregate = true;
        break;
      case ProjectionKind::Enum: {
        // NOTE: Preserves immutability prefix path.
        auto op = cast<UncheckedEnumDataAddrInstBase>(projInst)->getEnum();

        // If our operand is Sendable and our field is non-Sendable and we have
        // not stashed a value yet, stash value.
        if (!value && SILIsolationInfo::isSendable(op) &&
            SILIsolationInfo::isNonSendable(projInst)) {
          value = projInst;
        }

        break;
      }
      case ProjectionKind::Tuple: {
        // NOTE: Preserves immutability prefix path.

        // These are merges if we have multiple fields.
        auto op = cast<TupleElementAddrInst>(projInst)->getOperand();

        // If our operand is Sendable and our field is non-Sendable, we need to
        // bail since we want to root the non-Sendable type in the Sendable
        // type.
        if (!value && SILIsolationInfo::isSendable(op) &&
            SILIsolationInfo::isNonSendable(projInst))
          value = projInst;

        isProjectedFromAggregate |= op->getType().getNumTupleElements() > 1;
        break;
      }
      case ProjectionKind::Struct: {
        auto *seai = cast<StructElementAddrInst>(projInst);
        auto op = seai->getOperand();

        // If our operand is Sendable and our field is non-Sendable, we need to
        // bail since we want to root the non-Sendable type in the Sendable
        // type.
        if (!value && SILIsolationInfo::isSendable(op) &&
            SILIsolationInfo::isNonSendable(projInst))
          value = projInst;

        // Only preserves immutable projection path if the field is immutable.
        setPrefixProjectionPathState(seai->getField()->isLet());

        // These are merges if we have multiple fields.
        isProjectedFromAggregate |= op->getType().getNumNominalFields() > 1;
        break;
      }
      }
    }

    return sourceAddr->get();
  }
};

} // namespace

/// Classify an instructions as look through when we are looking through
/// values. We assert that all instructions that are CONSTANT_TRANSLATION
/// LookThrough to make sure they stay in sync.
static bool isStaticallyLookThroughInst(SILInstruction *inst) {
  switch (inst->getKind()) {
  default:
    return false;
  case SILInstructionKind::BeginAccessInst:
  case SILInstructionKind::BeginCOWMutationInst:
  case SILInstructionKind::BeginDeallocRefInst:
  case SILInstructionKind::BorrowedFromInst:
  case SILInstructionKind::BridgeObjectToRefInst:
  case SILInstructionKind::CopyValueInst:
  case SILInstructionKind::CopyableToMoveOnlyWrapperAddrInst:
  case SILInstructionKind::CopyableToMoveOnlyWrapperValueInst:
  case SILInstructionKind::DestructureStructInst:
  case SILInstructionKind::DestructureTupleInst:
  case SILInstructionKind::DifferentiableFunctionExtractInst:
  case SILInstructionKind::DropDeinitInst:
  case SILInstructionKind::EndCOWMutationInst:
  case SILInstructionKind::EndInitLetRefInst:
  case SILInstructionKind::ExplicitCopyValueInst:
  case SILInstructionKind::InitEnumDataAddrInst:
  case SILInstructionKind::LinearFunctionExtractInst:
  case SILInstructionKind::MarkDependenceInst:
  case SILInstructionKind::MarkUninitializedInst:
  case SILInstructionKind::MarkUnresolvedNonCopyableValueInst:
  case SILInstructionKind::MarkUnresolvedReferenceBindingInst:
  case SILInstructionKind::MoveOnlyWrapperToCopyableAddrInst:
  case SILInstructionKind::MoveOnlyWrapperToCopyableBoxInst:
  case SILInstructionKind::MoveOnlyWrapperToCopyableValueInst:
  case SILInstructionKind::OpenExistentialAddrInst:
  case SILInstructionKind::OpenExistentialValueInst:
  case SILInstructionKind::ProjectBlockStorageInst:
  case SILInstructionKind::ProjectBoxInst:
  case SILInstructionKind::RefToBridgeObjectInst:
  case SILInstructionKind::RefToUnownedInst:
  case SILInstructionKind::UncheckedRefCastInst:
  case SILInstructionKind::UnownedCopyValueInst:
  case SILInstructionKind::UnownedToRefInst:
  case SILInstructionKind::UpcastInst:
  case SILInstructionKind::ValueToAddressInst:
  case SILInstructionKind::ValueToBridgeObjectInst:
  case SILInstructionKind::WeakCopyValueInst:
  case SILInstructionKind::StrongCopyWeakValueInst:
  case SILInstructionKind::StrongCopyUnmanagedValueInst:
  case SILInstructionKind::RefToUnmanagedInst:
  case SILInstructionKind::UnmanagedToRefInst:
  case SILInstructionKind::UncheckedEnumDataInst:
  case SILInstructionKind::VectorBaseAddrInst:
    return true;
  case SILInstructionKind::MoveValueInst:
    // Look through if it isn't from a var decl.
    return !cast<MoveValueInst>(inst)->isFromVarDecl();
  case SILInstructionKind::BeginBorrowInst:
    // Look through if it isn't from a var decl.
    return !cast<BeginBorrowInst>(inst)->isFromVarDecl();
  case SILInstructionKind::InitExistentialValueInst:
    return !SILIsolationInfo::getConformanceIsolation(inst);
  case SILInstructionKind::UnconditionalCheckedCastInst: {
    auto cast = SILDynamicCastInst::getAs(inst);
    assert(cast);

    // If this cast introduces isolation due to conformances, we cannot look
    // through it to the source.
    if (SILIsolationInfo::getConformanceIsolation(inst))
      return false;

    if (cast.isRCIdentityPreserving())
      return true;
    return false;
  }
  }
}

static bool isLookThroughIfOperandAndResultNonSendable(SILInstruction *inst) {
  switch (inst->getKind()) {
  default:
    return false;
  case SILInstructionKind::UncheckedTrivialBitCastInst:
  case SILInstructionKind::UncheckedBitwiseCastInst:
  case SILInstructionKind::UncheckedValueCastInst:
  case SILInstructionKind::ConvertEscapeToNoEscapeInst:
  case SILInstructionKind::ConvertFunctionInst:
  case SILInstructionKind::RefToRawPointerInst:
  case SILInstructionKind::RawPointerToRefInst:
  case SILInstructionKind::StructElementAddrInst:
  case SILInstructionKind::UncheckedTakeEnumDataAddrInst:
  case SILInstructionKind::UncheckedBorrowEnumDataAddrInst:
  case SILInstructionKind::UncheckedInPlaceEnumDataAddrInst:
  case SILInstructionKind::TupleElementAddrInst:
    return true;
  }
}

namespace {

struct TermArgSources {
  SmallFrozenMultiMap<SILValue, Operand *, 8> argSources;

  template <typename ValueRangeTy = ArrayRef<Operand *>>
  void addValues(ValueRangeTy valueRange, SILBasicBlock *destBlock) {
    for (auto pair : llvm::enumerate(valueRange))
      argSources.insert(destBlock->getArgument(pair.index()), pair.value());
  }

  TermArgSources() {}

  void init(SILInstruction *inst) {
    switch (cast<TermInst>(inst)->getTermKind()) {
    case TermKind::UnreachableInst:
    case TermKind::ReturnInst:
    case TermKind::ReturnBorrowInst:
    case TermKind::ThrowInst:
    case TermKind::ThrowAddrInst:
    case TermKind::YieldInst:
    case TermKind::UnwindInst:
    case TermKind::TryApplyInst:
    case TermKind::TryBeginApplyInst:
    case TermKind::SwitchValueInst:
    case TermKind::SwitchEnumInst:
    case TermKind::SwitchEnumAddrInst:
    case TermKind::AwaitAsyncContinuationInst:
    case TermKind::CheckedCastAddrBranchInst:
      llvm_unreachable("Unsupported?!");

    case TermKind::BranchInst:
      return init(cast<BranchInst>(inst));

    case TermKind::CondBranchInst:
      return init(cast<CondBranchInst>(inst));

    case TermKind::DynamicMethodBranchInst:
      return init(cast<DynamicMethodBranchInst>(inst));

    case TermKind::CheckedCastBranchInst:
      return init(cast<CheckedCastBranchInst>(inst));
    }

    llvm_unreachable("Covered switch isn't covered?!");
  }

private:
  void init(BranchInst *bi) {
    addValues(makeOperandRefRange(bi->getAllOperands()), bi->getDestBB());
  }

  void init(CondBranchInst *cbi) {
    // A cond_br passes no branch arguments (SIL has no critical edges), so
    // there are no values flowing to its successor blocks.
  }

  void init(DynamicMethodBranchInst *dmBranchInst) {
    addValues({&dmBranchInst->getAllOperands()[0]},
              dmBranchInst->getHasMethodBB());
  }

  void init(CheckedCastBranchInst *ccbi) {
    addValues({&ccbi->getAllOperands()[0]}, ccbi->getSuccessBB());
  }
};

} // namespace

static bool isProjectedFromAggregate(SILValue value) {
  assert(value->getType().isAddress());
  AddressBaseComputingVisitor visitor;
  visitor.compute(value);
  return visitor.isProjectedFromAggregate;
}

namespace {
using AsyncLetSourceValue =
    llvm::PointerUnion<PartialApplyInst *, ThinToThickFunctionInst *>;
} // namespace

static std::optional<AsyncLetSourceValue>
findAsyncLetPartialApplyFromStart(SILValue value) {
  // If our operand is Sendable then we want to return nullptr. We only want to
  // return a value if we are not
  auto fType = value->getType().castTo<SILFunctionType>();
  if (fType->isSendable())
    return {};

  SILValue temp = value;
  while (true) {
    if (isa<ConvertEscapeToNoEscapeInst>(temp) ||
        isa<ConvertFunctionInst>(temp)) {
      temp = cast<SingleValueInstruction>(temp)->getOperand(0);
    }
    if (temp == value)
      break;
    value = temp;
  }

  // We can also get a thin_to_thick_function here if we do not capture
  // anything. In such a case, we just do not process the partial apply get
  if (auto *ttfi = dyn_cast<ThinToThickFunctionInst>(value))
    return {{ttfi}};

  // Ok, we could still have a reabstraction thunk. In such a case, we want the
  // partial_apply that we process to be the original partial_apply (or
  // thin_to_thick)... so in that case process recursively.
  auto *pai = cast<PartialApplyInst>(value);
  if (auto *calleeFunction = pai->getCalleeFunction()) {
    if (calleeFunction->isThunk() == IsReabstractionThunk) {
      return findAsyncLetPartialApplyFromStart(pai->getArgument(0));
    }
  }

  // Otherwise, this is the right partial_apply... apply it!
  return {{pai}};
}

/// This recurses through reabstraction thunks.
static std::optional<AsyncLetSourceValue>
findAsyncLetPartialApplyFromStart(BuiltinInst *bi) {
  return findAsyncLetPartialApplyFromStart(bi->getOperand(1));
}

/// This recurses through reabstraction thunks.
static std::optional<AsyncLetSourceValue>
findAsyncLetPartialApplyFromGet(ApplyInst *ai) {
  auto *bi = cast<BuiltinInst>(FullApplySite(ai).getArgument(0));
  assert(*bi->getBuiltinKind() ==
         BuiltinValueKind::StartAsyncLetWithLocalBuffer);
  return findAsyncLetPartialApplyFromStart(bi);
}

static bool isAsyncLetBeginPartialApply(PartialApplyInst *pai) {
  if (auto *fas = pai->getCalleeFunction())
    if (fas->isThunk())
      return false;

  // Look through reabstraction thunks.
  SILValue result = pai;
  while (true) {
    SILValue iter = result;

    if (auto *use = iter->getSingleUse()) {
      if (auto *maybeThunk = dyn_cast<PartialApplyInst>(use->getUser())) {
        if (auto *fas = maybeThunk->getCalleeFunction()) {
          if (fas->isThunk()) {
            iter = maybeThunk;
          }
        }
      }
    }

    if (auto *cfi = iter->getSingleUserOfType<ConvertFunctionInst>())
      iter = cfi;
    if (auto *cvt = iter->getSingleUserOfType<ConvertEscapeToNoEscapeInst>())
      iter = cvt;

    if (iter == result)
      break;

    result = iter;
  }

  auto *bi = result->getSingleUserOfType<BuiltinInst>();
  if (!bi)
    return false;

  auto kind = bi->getBuiltinKind();
  if (!kind)
    return false;

  return *kind == BuiltinValueKind::StartAsyncLetWithLocalBuffer;
}

// The different kinds of instructions that use a closure value without
// changing which closure it represents, e.g. as part of converting an
// escaping closure to a non-escaping one, or adjusting its abstraction
// level.
enum class ClosureUseKind {
  /// Not a closure use instruction that we look through.
  Unsupported,
  /// A thunk partial_apply that just forwards its single captured
  /// argument.
  Thunk,
  /// A `convert_function`.
  FunctionConversion,
  /// A `convert_escape_to_noescape`.
  EscapeToNoEscape,
};

static ClosureUseKind classifyClosureWrapper(SILInstruction *inst) {
  if (!inst)
    return ClosureUseKind::Unsupported;

  if (auto *pai = dyn_cast<PartialApplyInst>(inst)) {
    auto *calleeFn = pai->getCalleeFunction();
    if (calleeFn && calleeFn->isThunk())
      return ClosureUseKind::Thunk;
    return ClosureUseKind::Unsupported;
  }

  if (isa<ConvertFunctionInst>(inst))
    return ClosureUseKind::FunctionConversion;

  if (isa<ConvertEscapeToNoEscapeInst>(inst))
    return ClosureUseKind::EscapeToNoEscape;

  return ClosureUseKind::Unsupported;
}

// Determine whether this partial application is only used as a non-escaping
// value i.e. a closure that is passed to a non-escaping parameter.
static bool isNoEscapePartialApply(PartialApplyInst *pai) {
  SILValue value = pai;
  while (auto *use = value->getSingleUse()) {
    auto *user = use->getUser();
    switch (classifyClosureWrapper(user)) {
    case ClosureUseKind::Thunk:
    case ClosureUseKind::FunctionConversion:
      value = cast<SingleValueInstruction>(user);
      continue;
    case ClosureUseKind::EscapeToNoEscape:
      return true;
    case ClosureUseKind::Unsupported:
      return false;
    }
  }

  return false;
}

/// Given a value that could be a closure, attempt to walk up through its
/// uses and get a `partial_apply` that forms it.
static PartialApplyInst *getUnderlyingPartialApply(SILValue closure) {
  auto tryLookthroughClosureUse = [](SILValue value) {
    auto *inst = value->getDefiningInstruction();
    switch (classifyClosureWrapper(inst)) {
    case ClosureUseKind::Thunk:
      return cast<PartialApplyInst>(inst)->getArgument(0);
    case ClosureUseKind::FunctionConversion:
    case ClosureUseKind::EscapeToNoEscape:
      return cast<SingleValueInstruction>(inst)->getOperand(0);
    case ClosureUseKind::Unsupported:
      return SILValue();
    }
    llvm_unreachable("covered switch");
  };

  while (SILValue unwrapped = tryLookthroughClosureUse(closure))
    closure = unwrapped;

  return dyn_cast<PartialApplyInst>(closure);
}

/// Returns true if this is a function argument that is able to be sent in the
/// body of our function.
///
/// Needs to stay in sync with SILIsolationInfo::get(SILArgument *).
static bool canFunctionArgumentBeSent(SILFunctionArgument *arg) {
  // Indirect out parameters can never be sent.
  if (arg->isIndirectResult() || arg->isIndirectErrorResult())
    return false;

  // If we have a closure capture...
  if (arg->isClosureCapture()) {
    if (auto declRef = arg->getFunction()->getDeclRef()) {
      // And that closure capture is from an async let, treat it as sending.
      // This is because we allow for disconnected values to be sent into async
      // let closures.
      if (declRef.isAsyncLetClosure)
        return true;

      // The captures of non-escaping noncopyable closures that can be
      // inferred to be `sending` can be sent.
      if (SILIsolationInfo::canInferSendingForClosureCapture(arg))
        return true;
    }
  }

  // Otherwise, we only allow for the argument to be sent if it is explicitly
  // marked as a 'sending' parameter.
  return arg->isSending();
}

//===----------------------------------------------------------------------===//
//                        MARK: RegionAnalysisValueMap
//===----------------------------------------------------------------------===//

SILInstruction *RegionAnalysisValueMap::maybeGetActorIntroducingInst(
    Element trackableValueID) const {
  if (auto value = getValueForId(trackableValueID)) {
    auto rep = value->getRepresentative();
    if (rep.hasRegionIntroducingInst())
      return rep.getActorRegionIntroducingInst();
  }

  return nullptr;
}

std::optional<TrackableValue>
RegionAnalysisValueMap::getValueForId(Element id) const {
  auto iter = stateIndexToEquivalenceClass.find(id);
  if (iter == stateIndexToEquivalenceClass.end())
    return {};
  auto iter2 = equivalenceClassValuesToState.find(iter->second);
  if (iter2 == equivalenceClassValuesToState.end())
    return {};
  return {{iter2->first, iter2->second}};
}

SILValue
RegionAnalysisValueMap::getRepresentative(Element trackableValueID) const {
  return getValueForId(trackableValueID)->getRepresentative().getValue();
}

SILValue
RegionAnalysisValueMap::maybeGetRepresentative(Element trackableValueID) const {
  return getValueForId(trackableValueID)->getRepresentative().maybeGetValue();
}

RepresentativeValue
RegionAnalysisValueMap::getRepresentativeValue(Element trackableValueID) const {
  return getValueForId(trackableValueID)->getRepresentative();
}

SILIsolationInfo
RegionAnalysisValueMap::getIsolationRegion(Element trackableValueID) const {
  auto iter = getValueForId(trackableValueID);
  if (!iter)
    return {};
  return iter->getValueState().getIsolationRegionInfo();
}

SILIsolationInfo
RegionAnalysisValueMap::getIsolationRegion(SILValue value) const {
  auto iter = equivalenceClassValuesToState.find(RepresentativeValue(value));
  if (iter == equivalenceClassValuesToState.end())
    return {};
  return iter->getSecond().getIsolationRegionInfo();
}

/// A nonescaping mark_dependence result may have a Sendable type while its
/// lifetime base is non-Sendable. Treat that specific result as non-Sendable
/// inside region isolation without changing its type's Sendable conformance.
static bool isSendableForRegionIsolation(SILValue value) {
  auto *mdi = dyn_cast<MarkDependenceInst>(value);
  bool isSendable = SILIsolationInfo::isSendable(value);
  if (!isSendable || !mdi || !mdi->isNonEscaping())
    return isSendable;

  auto base = mdi->getBase();
  if (SILIsolationInfo::isNonSendable(base))
    return false;

  if (base->getType().isAddress()) {
    AddressBaseComputingVisitor visitor;
    base = visitor.compute(base);
  }
  return SILIsolationInfo::isSendable(base);
}

std::pair<TrackableValue, bool>
RegionAnalysisValueMap::initializeTrackableValue(
    SILValue value, SILIsolationInfo newInfo) const {
  auto info = getUnderlyingTrackedValue(value);
  value = info.value;

  auto *self = const_cast<RegionAnalysisValueMap *>(this);
  auto iter = self->equivalenceClassValuesToState.try_emplace(
      value, TrackableValueState(equivalenceClassValuesToState.size()));

  // If we did not insert, just return the already stored value.
  if (!iter.second) {
    return {{iter.first->first, iter.first->second}, false};
  }

  // If we did not insert, just return the already stored value.
  self->stateIndexToEquivalenceClass[iter.first->second.getID()] = value;

  // Before we do anything, see if we have a value that region isolation can
  // ignore.
  if (isSendableForRegionIsolation(value)) {
    iter.first->getSecond().addFlag(TrackableValueFlag::isSendable);
    return {{iter.first->first, iter.first->second}, true};
  }

  // Otherwise, we have a non-Sendable type... so wire up the isolation.
  iter.first->getSecond().setIsolationRegionInfo(newInfo);

  return {{iter.first->first, iter.first->second}, true};
}

TrackableValue RegionAnalysisValueMap::getTrackableValueHelper(
    SILValue value, bool isAddressCapturedByPartialApply) const {

  auto *self = const_cast<RegionAnalysisValueMap *>(this);
  auto iter = self->equivalenceClassValuesToState.try_emplace(
      value, TrackableValueState(equivalenceClassValuesToState.size()));

  // If we did not insert, just return the already stored value.
  if (!iter.second) {
    return {iter.first->first, iter.first->second};
  }

  // If we did not insert, just return the already stored value.
  self->stateIndexToEquivalenceClass[iter.first->second.getID()] = value;

  // Otherwise, we need to compute our flags.

  // Treat function ref and class method as either actor isolated or
  // sendable. Formally they are non-Sendable, so we do the check before we
  // check the oracle.
  if (isa<FunctionRefInst, ClassMethodInst>(value)) {
    if (auto isolation = SILIsolationInfo::get(value)) {
      iter.first->getSecond().setIsolationRegionInfo(isolation);
      return {iter.first->first, iter.first->second};
    }

    iter.first->getSecond().addFlag(TrackableValueFlag::isSendable);
    return {iter.first->first, iter.first->second};
  }

  // Then check our oracle to see if region isolation can ignore the value.
  if (isSendableForRegionIsolation(value)) {
    iter.first->getSecond().addFlag(TrackableValueFlag::isSendable);
    return {iter.first->first, iter.first->second};
  }

  // Ok, at this point we have a non-Sendable value. First process addresses.
  if (value->getType().isAddress()) {
    auto storage = AccessStorageWithBase::compute(value);
    if (storage.storage) {
      // Check if we have a uniquely identified address that was not captured
      // by a partial apply... in such a case, we treat it as no-alias.
      if (storage.storage.isUniquelyIdentified() &&
          !isAddressCapturedByPartialApply) {
        iter.first->getSecond().removeFlag(TrackableValueFlag::isMayAlias);
      }

      // Determine whether this value is a non-Sendable field projected directly
      // out of a Sendable aggregate (e.g. '.v' of an @unchecked Sendable struct
      // 'W' stored on an actor). In that case the value was deliberately rooted
      // as its own non-Sendable value by getUnderlyingTrackedValue (see
      // AddressBaseComputingVisitor's Struct, Tuple, and Enum cases). Because
      // it is reached *through* a Sendable value, it must not inherit the
      // isolation of the underlying access base (e.g. the actor instance), so
      // we skip the base-isolation inheritance below.
      //
      // NOTE: This is a check on the *operand* being Sendable, and a Sendable
      // operand can be Sendable for two very different reasons:
      //
      //   1. It is @unchecked Sendable (an unchecked promise that its contents
      //      may freely cross isolation boundaries). A field projected out of
      //      it genuinely is disconnected.
      //
      //   2. It is global-actor isolated (global-actor-isolated value types are
      //      implicitly Sendable). A field projected out of it is NOT
      //      disconnected -- it is isolated to that global actor.
      //
      // Skipping the base-isolation inheritance is correct for *both* cases,
      // and in particular does not lose the global-actor isolation of case 2.
      // The reason is that the base isolation we skip here is the isolation of
      // the *access base* (e.g. the enclosing actor instance), not the
      // isolation of the field itself. A global-actor-isolated field carries
      // its own isolation via its declaration, which is re-derived
      // independently by the SILIsolationInfo::get(value) fallback at the end
      // of this function (it runs precisely because we left the isolation
      // region info unset here). So a global-actor field ends up global-actor
      // isolated, while an
      // @unchecked Sendable field -- which has no declared isolation -- has
      // get(value) return nothing and so correctly ends up disconnected.
      bool projectedOutOfSendableAggregate = false;
      if (auto *svi = dyn_cast<SingleValueInstruction>(value)) {
        if (isa<StructElementAddrInst, TupleElementAddrInst,
                UncheckedEnumDataAddrInstBase>(svi)) {
          SILValue op = svi->getOperand(0);
          if (SILIsolationInfo::isSendable(op) &&
              SILIsolationInfo::isNonSendable(value))
            projectedOutOfSendableAggregate = true;
        }
      }

      if (!projectedOutOfSendableAggregate) {
        if (auto isolation = SILIsolationInfo::get(storage.base)) {
          iter.first->getSecond().setIsolationRegionInfo(isolation);
        }
      }
    }
  }

  // Check if we have a load or load_borrow from an address. In that case, we
  // want to look through the load and find a better root from the address we
  // loaded from.
  if (isa<LoadInst, LoadBorrowInst>(iter.first->first.getValue())) {
    auto *svi = cast<SingleValueInstruction>(iter.first->first.getValue());

    auto storage = AccessStorageWithBase::compute(svi->getOperand(0));
    if (storage.storage) {
      if (auto isolation = SILIsolationInfo::get(storage.base)) {
        iter.first->getSecond().setIsolationRegionInfo(isolation);
      }
    }

    return {iter.first->first, iter.first->second};
  }

  // Ok, we have a non-Sendable type, see if we do not have any isolation
  // yet. If we don't, attempt to infer its isolation.
  if (!iter.first->getSecond().hasIsolationRegionInfo()) {
    if (auto isolation = SILIsolationInfo::get(iter.first->first.getValue())) {
      iter.first->getSecond().setIsolationRegionInfo(isolation);
      return {iter.first->first, iter.first->second};
    }
  }

  return {iter.first->first, iter.first->second};
}

/// If \p isAddressCapturedByPartialApply is set to true, then this value is
/// an address that is captured by a partial_apply and we want to treat it as
/// may alias.
TrackableValueLookupResult RegionAnalysisValueMap::getTrackableValue(
    SILValue inputValue, bool isAddressCapturedByPartialApply) const {
  auto info = getUnderlyingTrackedValue(inputValue);
  SILValue value = info.value;
  SILValue base = info.base;

  auto trackedValue =
      getTrackableValueHelper(value, isAddressCapturedByPartialApply);

  std::optional<TrackableValue> trackedBase;
  if (base)
    trackedBase =
        getTrackableValueHelper(base, isAddressCapturedByPartialApply);
  return {trackedValue, trackedBase};
}

std::optional<TrackableValue>
RegionAnalysisValueMap::getTrackableValueForActorIntroducingInst(
    SILInstruction *inst) const {
  auto *self = const_cast<RegionAnalysisValueMap *>(this);
  auto iter = self->equivalenceClassValuesToState.find(inst);
  if (iter == self->equivalenceClassValuesToState.end())
    return {};

  // Otherwise, we need to compute our flags.
  return {{iter->first, iter->second}};
}

std::optional<TrackableValueLookupResult>
RegionAnalysisValueMap::tryToTrackValue(SILValue value) const {
  auto state = getTrackableValue(value);
  if (state.value.isNonSendable() ||
      (state.base && state.base->isNonSendable()))
    return state;
  return {};
}

TrackableValue RegionAnalysisValueMap::getActorIntroducingRepresentative(
    SILInstruction *introducingInst, SILIsolationInfo actorIsolation) const {
  auto *self = const_cast<RegionAnalysisValueMap *>(this);
  auto iter = self->equivalenceClassValuesToState.try_emplace(
      introducingInst,
      TrackableValueState(equivalenceClassValuesToState.size()));

  // If we did not insert, just return the already stored value.
  if (!iter.second) {
    return {iter.first->first, iter.first->second};
  }

  // Otherwise, wire up the value.
  self->stateIndexToEquivalenceClass[iter.first->second.getID()] =
      introducingInst;
  iter.first->getSecond().setIsolationRegionInfo(actorIsolation);
  return {iter.first->first, iter.first->second};
}

TrackableValue
RegionAnalysisValueMap::getRepresentativeValueForValueFromOverwrittenMemory(
    Operand *op) const {
  auto *self = const_cast<RegionAnalysisValueMap *>(this);
  auto iter = self->equivalenceClassValuesToState.try_emplace(
      op, TrackableValueState(equivalenceClassValuesToState.size()));

  // If we did not insert, just return the already stored value.
  if (!iter.second) {
    return {iter.first->first, iter.first->second};
  }

  // Otherwise, wire up the value.
  auto id = iter.first->second.getID();
  self->stateIndexToEquivalenceClass[id] = op;

  // Then we need to lookup the state of the original memory so that we can
  // transfer it over... unfortunately causing us to do a potential lookup and
  // potential iterator invalidation. So we need to do a 3rd lookup...
  auto originalMemory = getTrackableValue(op->get());
  auto iter2 = self->equivalenceClassValuesToState.find(op);
  iter2->getSecond() = originalMemory.value.getValueState().getWithNewID(id);
  return {iter2->getFirst(), iter2->getSecond()};
}

bool RegionAnalysisValueMap::valueHasID(SILValue value, bool dumpIfHasNoID) {
  assert(getTrackableValue(value).value.isNonSendable() &&
         "Can only accept non-Sendable values");
  bool hasID = equivalenceClassValuesToState.count(value);
  if (!hasID && dumpIfHasNoID) {
    llvm::errs() << "FAILURE: valueHasID of ";
    value->print(llvm::errs());
    llvm::report_fatal_error("standard compiler error");
  }
  return hasID;
}

Element RegionAnalysisValueMap::lookupValueID(SILValue value) {
  auto state = getTrackableValue(value).value;
  assert(state.isNonSendable() &&
         "only non-Sendable values should be entered in the map");
  return state.getID();
}

void RegionAnalysisValueMap::print(llvm::raw_ostream &os) const {
#ifndef NDEBUG
  // Since this is just used for debug output, be inefficient to make nicer
  // output.
  std::vector<std::pair<unsigned, RepresentativeValue>> temp;
  for (auto p : stateIndexToEquivalenceClass) {
    temp.emplace_back(p.first, p.second);
  }
  std::sort(temp.begin(), temp.end());
  for (auto p : temp) {
    os << "%%" << p.first << ": ";
    auto value = getValueForId(Element(p.first));
    value->print(getFunction(), os);
  }
#endif
}

namespace {

/// Walk from use->def looking through instructions. We have two goals here:
/// determining the actual equivilance class representative for the passed in
/// value and looking more aggressively up through uses (even Sendable ones) to
/// see if we are potentially accessing a base address value as a result of our
/// value being loaded. We explain these two below in more detail.
///
/// # Determining the equivalence class representative for our initial value
///
/// We want to determine the actual underlying object that is meant to be used
/// as the underlying object for our initial value. This value must either be
/// Sendable (in case which we take the first one). Or if it is non-Sendable, we
/// need to walk back through instructions that we consider look through until
/// we hit a Sendable value. We want to view the non-Sendable value as rooted in
/// the Sendable value since that Sendable value will likely be global actor
/// isolated or unchecked Sendable and we want SILIsolationInfo to infer
/// isolation from that instruction.
///
/// # Determining the "base" for our initial value
///
/// While the above process would be enough if we lived just in a world of
/// objects, we have to consider additionally the possibility that our object
/// value was loaded from a var, a non-copyable let that was captured, or an
/// address only type. In that case, even though generally the frontend performs
/// all transformations before loading:
///
/// ```sil
/// %0 = alloc_stack $Type
/// %1 = struct_element_addr %0, $Type, #Type.field
/// %2 = load [copy] %1 : $FieldType
/// ```
///
/// To truly be complete, we need to be able to handle cases where the frontend
/// has instead emitted the projection on the object:
///
/// ```sil
/// %0 = alloc_stack $Type
/// %1 = load_borrow %1 : $Type
/// %2 = struct_extract %1 : $Type, #Type.field
/// ```
///
/// To ensure that we can always find that base, we need to do some work like we
/// do in the AddressBaseComputingVisitor: namely we look through sendable
/// object projections (and object projections in general) until we find what I
/// term an object base (e.x.: a function argument, an apply result, a cast from
/// a RawPointer) or a load instruction. If we find a load instruction, then our
/// caller can know to run AddressBaseComputingVisitor to determine if we are
/// loading from a box in order to grab the value.
///
/// NOTE: The author has only seen this happen so far with unchecked_enum_data,
/// but relying on the frontend to emit code in a specific manner rather than
/// coming up with a model that works completely in SIL no matter what the
/// frontend does is the only way to have a coherent, non-brittle
/// model. Otherwise, there is an implicit contract in between the frontend and
/// the optimizer where both are following each other making it easy for the two
/// to get out of sync.
static SILValue getSingleInheritedLifetimeSource(ApplyInst *apply) {
  FullApplySite applySite(apply);
  auto dependence =
      applySite.getSubstCalleeType()->getLifetimeDependenceForResult();
  if (!dependence || !dependence->hasInheritLifetimeParamIndices() ||
      dependence->hasScopeLifetimeParamIndices() || dependence->hasCaptures())
    return {};

  auto *indices = dependence->getInheritIndices();
  if (indices->getNumIndices() != 1)
    return {};

  unsigned parameterIndex = *indices->begin();
  auto arguments = applySite.getArgumentsWithoutIndirectResults();
  if (parameterIndex >= arguments.size())
    return {};
  return arguments[parameterIndex];
}

/// Return true when \p value is forwarded from a nonescaping dependence by
/// ordinary ownership forwarding or by a single-source inherited lifetime.
static bool isForwardedFromNonescapingDependence(SILValue value) {
  while (value) {
    if (auto *mdi = dyn_cast<MarkDependenceInst>(value))
      return mdi->isNonEscaping();

    if (auto *apply = dyn_cast<ApplyInst>(value)) {
      value = getSingleInheritedLifetimeSource(apply);
      continue;
    }

    auto *svi = dyn_cast<SingleValueInstruction>(value);
    if (!svi || !isStaticallyLookThroughInst(svi))
      return false;
    value = svi->getOperand(0);
  }
  return false;
}

struct UnderlyingTrackedObjectValueVisitor {
  SILValue value;

private:
  /// Visit \p sourceValue returning a load base if we find one. The actual
  /// underlying object is value.
  SILValue visit(SILValue sourceValue) {
    // Copies of a nonescaping mark_dependence result must resolve to the
    // mark_dependence itself. It is the point where the dependent value is
    // joined to its base region, even when the result's type is Sendable.
    if (auto *mdi = dyn_cast<MarkDependenceInst>(sourceValue);
        mdi && mdi->isNonEscaping()) {
      value = mdi;
      return {};
    }

    // An inherited lifetime result, such as Span.extracting(...), forwards
    // the dependence of its source without introducing another
    // mark_dependence. Follow that result only when it leads back to the
    // nonescaping dependence tracked here; ordinary Sendable apply results
    // retain their existing behavior.
    if (auto *apply = dyn_cast<ApplyInst>(sourceValue)) {
      auto inheritedSource = getSingleInheritedLifetimeSource(apply);
      if (inheritedSource &&
          isForwardedFromNonescapingDependence(inheritedSource))
        return inheritedSource;
    }

    // If our result is ever Sendable, we record that as our value if we do
    // not have a value yet. We always want to take the first one.
    if (SILIsolationInfo::isSendable(sourceValue)) {
      if (!value) {
        value = sourceValue;
      }
    }

    if (auto *svi = dyn_cast<SingleValueInstruction>(sourceValue)) {
      if (isStaticallyLookThroughInst(svi)) {
        if (!value && SILIsolationInfo::isSendable(svi->getOperand(0)) &&
            SILIsolationInfo::isNonSendable(svi)) {
          value = svi;
        }

        return svi->getOperand(0);
      }

      // If we have a cast and our operand and result are non-Sendable, treat it
      // as a look through.
      if (isLookThroughIfOperandAndResultNonSendable(svi)) {
        if (SILIsolationInfo::isNonSendable(svi) &&
            SILIsolationInfo::isNonSendable(svi->getOperand(0))) {
          return svi->getOperand(0);
        }

        if (!value && SILIsolationInfo::isSendable(svi->getOperand(0)) &&
            SILIsolationInfo::isNonSendable(svi)) {
          value = svi;
        }
      }
    }

    if (auto *inst = sourceValue->getDefiningInstruction()) {
      if (isStaticallyLookThroughInst(inst)) {
        if (!value && SILIsolationInfo::isSendable(inst->getOperand(0)) &&
            SILIsolationInfo::isNonSendable(sourceValue)) {
          value = sourceValue;
        }

        return inst->getOperand(0);
      }
    }

    return SILValue();
  }

public:
  SILValue visitAll(SILValue sourceValue) {
    // Before we do anything,
    if (SILIsolationInfo::isSendable(sourceValue))
      value = sourceValue;

    SILValue result = visit(sourceValue);
    if (!result)
      return sourceValue;

    while (SILValue nextValue = visit(result))
      result = nextValue;

    return result;
  }
};

} // namespace

RegionAnalysisValueMap::UnderlyingTrackedValueInfo
RegionAnalysisValueMap::getUnderlyingTrackedValueHelperObject(
    SILValue value) const {
  // Look through all look through values stopping at any Sendable values.
  UnderlyingTrackedObjectValueVisitor visitor;
  SILValue baseValue = visitor.visitAll(value);
  assert(baseValue->getType().isObject());

  if (!visitor.value) {
    return UnderlyingTrackedValueInfo(baseValue);
  }

  assert(visitor.value->getType().isObject());
  if (visitor.value == baseValue)
    return UnderlyingTrackedValueInfo(visitor.value);
  return UnderlyingTrackedValueInfo(visitor.value, baseValue);
}

RegionAnalysisValueMap::UnderlyingTrackedValueInfo
RegionAnalysisValueMap::getUnderlyingTrackedValueHelperAddress(
    SILValue value) const {
  AddressBaseComputingVisitor visitor;
  SILValue base = visitor.compute(value);
  assert(base);

  // If we have an object base...
  if (base->getType().isObject()) {
    // Recurse.
    //
    // NOTE: We purposely recurse into getUnderlyingTrackedValueHelper instead
    // of getUnderlyingTrackedValue since we could cause an invalidation to
    // occur in the underlying DenseMap that backs getUnderlyingTrackedValue()
    // if we insert another entry into the DenseMap.
    if (!visitor.value)
      return UnderlyingTrackedValueInfo(getUnderlyingTrackedValueHelper(base));

    // TODO: Should we us the base or value from
    // getUnderlyingTrackedValueHelperObject as our base?
    return UnderlyingTrackedValueInfo(
        visitor.value, getUnderlyingTrackedValueHelper(base).value);
  }

  // Otherwise, we return the actorIsolation that our visitor found.
  if (!visitor.value)
    return UnderlyingTrackedValueInfo(base);
  return UnderlyingTrackedValueInfo(visitor.value, base);
}

RegionAnalysisValueMap::UnderlyingTrackedValueInfo
RegionAnalysisValueMap::getUnderlyingTrackedValueHelper(SILValue value) const {
  // If we have an address, immediately delegate to the address implementation.
  if (value->getType().isAddress()) {
    auto addressInfo = getUnderlyingTrackedValueHelperAddress(value);

    // See if we are returned a value that is a load or a load_borrow. In that
    // case, we want to continue.
    if (isa<LoadInst, LoadBorrowInst>(addressInfo.value)) {
      return getUnderlyingTrackedValueHelper(
          cast<SingleValueInstruction>(addressInfo.value)->getOperand(0));
    }

    // If our value is not a load, check if we have a base that is a load. In
    // such a case, we want to search for a better base.
    if (llvm::isa_and_nonnull<LoadInst, LoadBorrowInst>(addressInfo.base)) {
      auto newBase = getUnderlyingTrackedValueHelper(
          cast<SingleValueInstruction>(addressInfo.base)->getOperand(0));
      if (newBase.base)
        return UnderlyingTrackedValueInfo(addressInfo.value, newBase.base);
      return UnderlyingTrackedValueInfo(addressInfo.value, newBase.value);
    }

    return addressInfo;
  }

  // Otherwise, we have an object and need to be a little smarter. First try to
  // find the underlying value and base.
  //
  // NOTE: the base and value are guaranteed by invariant to always be different
  // values. If they are the same, we just return as if we did not have a
  // base. This ensures that if we both value/base return the same load,
  // load_borrow, we process it along the no-base path below.
  UnderlyingTrackedValueInfo objectInfo =
      getUnderlyingTrackedValueHelperObject(value);
  assert(objectInfo.value);

  // If we do not have a base...
  if (!objectInfo.base) {
    // If we do not have a load or a load_borrow, just return the value
    // immediately.
    if (!isa<LoadInst, LoadBorrowInst>(objectInfo.value))
      return UnderlyingTrackedValueInfo(objectInfo.value);

    // Otherwise, look through the load/load_borrow and process its address.
    auto *svi = dyn_cast<SingleValueInstruction>(objectInfo.value);
    return getUnderlyingTrackedValueHelperAddress(svi->getOperand(0));
  }

  // Ok, we have a value and a base. First check if our base is not a load or
  // load_borrow. In such a case, we can just return our value.
  if (!isa<LoadInst, LoadBorrowInst>(objectInfo.base))
    return UnderlyingTrackedValueInfo(objectInfo.value);

  // If we have a base that is a load or load_borrow, we need to perform the
  // address helper to find the true base.
  auto *svi = dyn_cast<SingleValueInstruction>(objectInfo.base);
  auto addressInfo = getUnderlyingTrackedValueHelperAddress(svi->getOperand(0));
  if (addressInfo.base)
    return UnderlyingTrackedValueInfo(objectInfo.value, addressInfo.base);
  return UnderlyingTrackedValueInfo(objectInfo.value, addressInfo.value);
}

//===----------------------------------------------------------------------===//
//                            MARK: TrackableValue
//===----------------------------------------------------------------------===//

bool TrackableValue::isSendingParameter() const {
  // First get our alloc_stack.
  //
  // TODO: We should just put a flag on the alloc_stack, so we /know/ 100% that
  // it is from a consuming parameter. We don't have that so we pattern match.
  auto *asi =
      dyn_cast_or_null<AllocStackInst>(representativeValue.maybeGetValue());
  if (!asi)
    return false;

  if (asi->getParent() != asi->getFunction()->getEntryBlock())
    return false;

  // See if we are initialized from a 'sending' parameter and are the only
  // use of the parameter.
  OperandWorklist worklist(asi->getFunction());
  worklist.pushResultOperandsIfNotVisited(asi);

  while (auto *use = worklist.pop()) {
    auto *user = use->getUser();

    // Look through instructions that we don't care about.
    if (isa<MarkUnresolvedNonCopyableValueInst,
            MoveOnlyWrapperToCopyableAddrInst>(user)) {
      worklist.pushResultOperandsIfNotVisited(user);
    }

    if (auto *si = dyn_cast<StoreInst>(user)) {
      // Check if our store inst is from a 'sending' function argument and for
      // which the store is the only use of the function argument.
      auto *fArg = dyn_cast<SILFunctionArgument>(si->getSrc());
      if (!fArg || !fArg->isSending())
        return false;
      return fArg->getSingleUse();
    }

    if (auto *copyAddr = dyn_cast<CopyAddrInst>(user)) {
      // Check if our copy_addr is from a 'sending' function argument and for
      // which the copy_addr is the only use of the function argument.
      auto *fArg = dyn_cast<SILFunctionArgument>(copyAddr->getSrc());
      if (!fArg || !fArg->isSending())
        return false;
      return fArg->getSingleUse();
    }
  }

  // Otherwise, this isn't a consuming parameter.
  return false;
}

//===----------------------------------------------------------------------===//
//                      MARK: TrackableValueLookupResult
//===----------------------------------------------------------------------===//

void TrackableValueLookupResult::print(SILFunction *fn,
                                       llvm::raw_ostream &os) const {
  os << "Value:\n";
  value.print(fn, os);
  if (base) {
    os << "Base:\n";
    base->print(fn, os);
  }
}

//===----------------------------------------------------------------------===//
//                      MARK: UnderlyingTrackedValueInfo
//===----------------------------------------------------------------------===//

void RegionAnalysisValueMap::UnderlyingTrackedValueInfo::print(
    llvm::raw_ostream &os) const {
  os << "RegionAnalysisValueMap.\nValue: " << value;
  if (base)
    os << "Base: " << base;
}

//===----------------------------------------------------------------------===//
//                      MARK: Partial Apply Reachability
//===----------------------------------------------------------------------===//

namespace {

/// We need to be able to know if instructions that extract sendable fields from
/// non-sendable addresses are reachable from a partial_apply that captures the
/// non-sendable value or its underlying object by reference. In such a case, we
/// need to require the value to not be sent when the extraction happens since
/// we could race on extracting the value.
///
/// The reason why we use a dataflow to do this is that:
///
/// 1. We do not want to recompute this for each individual instruction that
/// might be reachable from the partial apply.
///
/// 2. Just computing reachability early is a very easy way to do this.
struct PartialApplyReachabilityDataflow {
  RegionAnalysisValueMap &valueMap;
  PostOrderFunctionInfo *pofi;
  llvm::DenseMap<SILValue, unsigned> valueToBit;
  std::vector<std::pair<SILValue, SILInstruction *>> valueToGenInsts;

  struct BlockState {
    SmallBitVector entry;
    SmallBitVector exit;
    SmallBitVector gen;
    bool needsUpdate = true;
  };

  BasicBlockData<BlockState> blockData;
  bool propagatedReachability = false;

  PartialApplyReachabilityDataflow(SILFunction *fn,
                                   RegionAnalysisValueMap &valueMap,
                                   PostOrderFunctionInfo *pofi)
      : valueMap(valueMap), pofi(pofi), blockData(fn) {}

  /// Begin tracking an operand of a partial apply.
  void add(Operand *op);

  /// Once we have finished adding data to the data, propagate reachability.
  void propagateReachability();

  bool isReachable(SILValue value, SILInstruction *user) const;
  bool isReachable(Operand *op) const {
    return isReachable(op->get(), op->getUser());
  }

  bool isGenInstruction(SILValue value, SILInstruction *inst) const {
    assert(propagatedReachability && "Only valid once propagated reachability");
    auto iter =
        std::lower_bound(valueToGenInsts.begin(), valueToGenInsts.end(),
                         std::make_pair(value, nullptr),
                         [](const std::pair<SILValue, SILInstruction *> &p1,
                            const std::pair<SILValue, SILInstruction *> &p2) {
                           return p1 < p2;
                         });
    return iter != valueToGenInsts.end() && iter->first == value &&
           iter->second == inst;
  }

  void print(llvm::raw_ostream &os) const;

  SWIFT_DEBUG_DUMP { print(llvm::dbgs()); }

private:
  SILValue getRootValue(SILValue value) const {
    return valueMap.getRepresentative(value);
  }

  unsigned getBitForValue(SILValue value) const {
    unsigned size = valueToBit.size();
    auto &self = const_cast<PartialApplyReachabilityDataflow &>(*this);
    auto iter = self.valueToBit.try_emplace(value, size);
    return iter.first->second;
  }
};

} // namespace

void PartialApplyReachabilityDataflow::add(Operand *op) {
  assert(!propagatedReachability &&
         "Cannot add more operands once reachability is computed");
  SILValue underlyingValue = getRootValue(op->get());
  REGIONBASEDISOLATION_LOG(llvm::dbgs()
                           << "PartialApplyReachability::add.\nValue: "
                           << underlyingValue << "User: " << *op->getUser());

  unsigned bit = getBitForValue(underlyingValue);
  auto &state = blockData[op->getParentBlock()];
  state.gen.resize(bit + 1);
  state.gen.set(bit);
  valueToGenInsts.emplace_back(underlyingValue, op->getUser());
}

bool PartialApplyReachabilityDataflow::isReachable(SILValue value,
                                                   SILInstruction *user) const {
  assert(
      propagatedReachability &&
      "Can only check for reachability once reachability has been propagated");
  SILValue baseValue = getRootValue(value);
  auto iter = valueToBit.find(baseValue);
  // If we aren't tracking this value... just bail.
  if (iter == valueToBit.end())
    return false;
  unsigned bitNum = iter->second;
  auto &state = blockData[user->getParent()];

  // If we are reachable at entry, then we are done.
  if (state.entry.test(bitNum)) {
    return true;
  }

  // Otherwise, check if we are reachable at exit. If we are not, then we are
  // not reachable.
  if (!state.exit.test(bitNum)) {
    return false;
  }

  // We were not reachable at entry but are at our exit... walk the block and
  // see if our user is before a gen instruction.

  // To do so, first find the range of pairs in valueToGenInsts that contains
  // our base value.
  auto genStart = std::lower_bound(
      valueToGenInsts.begin(), valueToGenInsts.end(),
      std::make_pair(baseValue, nullptr),
      [](const std::pair<SILValue, SILInstruction *> &p1,
         const std::pair<SILValue, SILInstruction *> &p2) { return p1 < p2; });
  if (genStart == valueToGenInsts.end() || genStart->first != baseValue)
    return false;

  // Then determine the end of that range.
  auto genEnd = genStart;
  while (genEnd != valueToGenInsts.end() && genEnd->first == baseValue)
    ++genEnd;

  // Walk forward from the beginning of the block to user. If we do not find a
  // gen instruction, then we know the gen occurs after the op.
  //
  // NOTE: It is important that we include the user within our range since our
  // user might also be a gen instruction.
  return llvm::any_of(
      llvm::make_range(user->getParent()->begin(),
                       std::next(user->getIterator())), [&](SILInstruction &inst) {
        // Our computation works by computing a lower bound and seeing if we
        // have (baseValue, inst) within our sorted range.
        auto iter = std::lower_bound(
            genStart, genEnd, std::make_pair(baseValue, &inst),
            [](const std::pair<SILValue, SILInstruction *> &p1,
               const std::pair<SILValue, SILInstruction *> &p2) {
              return p1 < p2;
            });

        // If we did not hit end and found our pair, then we are done.
        return iter != valueToGenInsts.end() && iter->first == baseValue &&
               iter->second == &inst;
      });
}

void PartialApplyReachabilityDataflow::propagateReachability() {
  assert(!propagatedReachability && "Cannot propagate reachability twice");
  propagatedReachability = true;

  // Now that we have finished initializing, resize all of our bitVectors to the
  // final number of bits.
  unsigned numBits = valueToBit.size();

  // If numBits is none, we have nothing to process.
  if (numBits == 0)
    return;

  for (auto iter : blockData) {
    iter.data.entry.resize(numBits);
    iter.data.exit.resize(numBits);
    iter.data.gen.resize(numBits);
    iter.data.needsUpdate = true;
  }

  // Freeze our value to gen insts map so we can perform in block checks.
  sortUnique(valueToGenInsts);

  // We perform a simple gen-kill dataflow with union. Since we are just
  // propagating reachability, there isn't any kill.
  bool anyNeedUpdate = true;
  SmallBitVector temp(numBits);
  blockData[&*blockData.getFunction()->begin()].needsUpdate = true;
  while (anyNeedUpdate) {
    anyNeedUpdate = false;

    for (auto *block : pofi->getReversePostOrder()) {
      auto &state = blockData[block];

      if (!state.needsUpdate) {
        continue;
      }

      state.needsUpdate = false;
      temp.reset();
      for (auto *predBlock : block->getPredecessorBlocks()) {
        auto &predState = blockData[predBlock];
        temp |= predState.exit;
      }

      state.entry = temp;

      temp |= state.gen;

      if (temp != state.exit) {
        state.exit = temp;
        for (auto *succBlock : block->getSuccessorBlocks()) {
          anyNeedUpdate = true;
          blockData[succBlock].needsUpdate = true;
        }
      }
    }
  }

  REGIONBASEDISOLATION_LOG(llvm::dbgs() << "Propagating Captures Result!\n";
                           print(llvm::dbgs()));
}

void PartialApplyReachabilityDataflow::print(llvm::raw_ostream &os) const {
  // This is only invoked for debugging purposes, so make nicer output.
  std::vector<std::pair<unsigned, SILValue>> data;
  for (auto [value, bitNo] : valueToBit) {
    data.emplace_back(bitNo, value);
  }
  std::sort(data.begin(), data.end());

  os << "(BitNo, Value):\n";
  for (auto [bitNo, value] : data) {
    os << "    " << bitNo << ": " << value;
  }

  os << "(Block,GenBits):\n";
  for (auto [block, state] : blockData) {
    os << "    bb" << block.getDebugID() << ".\n"
       << "        Entry: " << state.entry << '\n'
       << "        Gen: " << state.gen << '\n'
       << "        Exit: " << state.exit << '\n';
  }
}

//===----------------------------------------------------------------------===//
//                 MARK: Expr/Type Inference for Diagnostics
//===----------------------------------------------------------------------===//

namespace {

struct InferredCallerArgumentTypeInfo {
  Type baseInferredType;
  SmallVector<std::pair<Type, std::optional<ApplyIsolationCrossing>>, 4>
      applyUses;

  void init(const Operand *op);

  /// Init for an apply that does not have an associated apply expr.
  ///
  /// This should only occur when writing SIL test cases today. In the future,
  /// we may represent all of the actor isolation information at the SIL level,
  /// but we are not there yet today.
  void initForApply(ApplyIsolationCrossing isolationCrossing);

  void initForApply(const Operand *op, ApplyExpr *expr);
  void initForAutoclosure(const Operand *op, AutoClosureExpr *expr);

  Expr *getFoundExprForSelf(ApplyExpr *sourceApply) {
    if (auto callExpr = dyn_cast<CallExpr>(sourceApply))
      if (auto calledExpr =
              dyn_cast<DotSyntaxCallExpr>(callExpr->getDirectCallee()))
        return calledExpr->getBase();
    return nullptr;
  }

  Expr *getFoundExprForParam(ApplyExpr *sourceApply, unsigned argNum) {
    auto *expr = sourceApply->getArgs()->getExpr(argNum);

    // If we have an erasure expression, lets use the original type. We do
    // this since we are not saying the specific parameter that is the
    // issue and we are using the type to explain it to the user.
    if (auto *erasureExpr = dyn_cast<ErasureExpr>(expr))
      expr = erasureExpr->getSubExpr();

    return expr;
  }
};

} // namespace

void InferredCallerArgumentTypeInfo::initForApply(
    ApplyIsolationCrossing isolationCrossing) {
  applyUses.emplace_back(baseInferredType, isolationCrossing);
}

void InferredCallerArgumentTypeInfo::initForApply(const Operand *op,
                                                  ApplyExpr *sourceApply) {
  auto isolationCrossing = sourceApply->getIsolationCrossing();
  assert(isolationCrossing && "Should have valid isolation crossing?!");

  // Grab out full apply site and see if we can find a better expr.
  SILInstruction *i = const_cast<SILInstruction *>(op->getUser());
  auto fai = FullApplySite::isa(i);

  Expr *foundExpr = nullptr;

  // If we have self, then infer it.
  if (fai.hasSelfArgument() && op == &fai.getSelfArgumentOperand()) {
    foundExpr = getFoundExprForSelf(sourceApply);
  } else {
    // Otherwise, try to infer using the operand of the ApplyExpr.
    unsigned argNum = [&]() -> unsigned {
      if (fai.isCalleeOperand(*op))
        return op->getOperandNumber();
      return fai.getAppliedArgIndexWithoutIndirectResults(*op);
    }();

    // If something funny happened and we get an arg num that is larger than our
    // num args... just return nullptr so we emit an error using our initial
    // foundExpr.
    //
    // TODO: We should emit a "I don't understand error" so this gets reported
    // to us.
    if (argNum < sourceApply->getArgs()->size()) {
      foundExpr = getFoundExprForParam(sourceApply, argNum);
    }
  }

  auto inferredArgType =
      foundExpr ? foundExpr->findOriginalType() : baseInferredType;
  applyUses.emplace_back(inferredArgType, isolationCrossing);
}

namespace {

struct Walker : ASTWalker {
  InferredCallerArgumentTypeInfo &foundTypeInfo;
  ValueDecl *targetDecl;
  SmallPtrSet<Expr *, 8> visitedCallExprDeclRefExprs;

  Walker(InferredCallerArgumentTypeInfo &foundTypeInfo, ValueDecl *targetDecl)
      : foundTypeInfo(foundTypeInfo), targetDecl(targetDecl) {}

  Expr *lookThroughExpr(Expr *expr) {
    while (true) {
      if (auto *memberRefExpr = dyn_cast<MemberRefExpr>(expr)) {
        expr = memberRefExpr->getBase();
        continue;
      }

      if (auto *cvt = dyn_cast<ImplicitConversionExpr>(expr)) {
        expr = cvt->getSubExpr();
        continue;
      }

      if (auto *e = dyn_cast<ForceValueExpr>(expr)) {
        expr = e->getSubExpr();
        continue;
      }

      if (auto *t = dyn_cast<TupleElementExpr>(expr)) {
        expr = t->getBase();
        continue;
      }

      return expr;
    }
  }

  PreWalkResult<Expr *> walkToExprPre(Expr *expr) override {
    if (auto *declRef = dyn_cast<DeclRefExpr>(expr)) {
      // If this decl ref expr was not visited as part of a callExpr, add it as
      // something without isolation crossing.
      if (!visitedCallExprDeclRefExprs.count(declRef)) {
        if (declRef->getDecl() == targetDecl) {
          visitedCallExprDeclRefExprs.insert(declRef);
          foundTypeInfo.applyUses.emplace_back(declRef->findOriginalType(),
                                               std::nullopt);
          return Action::Continue(expr);
        }
      }
    }

    if (auto *callExpr = dyn_cast<CallExpr>(expr)) {
      if (auto isolationCrossing = callExpr->getIsolationCrossing()) {
        // Search callExpr's arguments to see if we have our targetDecl.
        auto *argList = callExpr->getArgs();
        for (auto pair : llvm::enumerate(argList->getArgExprs())) {
          auto *arg = lookThroughExpr(pair.value());
          if (auto *declRef = dyn_cast<DeclRefExpr>(arg)) {
            if (declRef->getDecl() == targetDecl) {
              // Found our target!
              visitedCallExprDeclRefExprs.insert(declRef);
              foundTypeInfo.applyUses.emplace_back(declRef->findOriginalType(),
                                                   isolationCrossing);
              return Action::Continue(expr);
            }
          }
        }
      }
    }

    return Action::Continue(expr);
  }
};

} // namespace

void InferredCallerArgumentTypeInfo::init(const Operand *op) {
  baseInferredType = op->get()->getType().getASTType();
  auto *nonConstOp = const_cast<Operand *>(op);

  auto loc = op->getUser()->getLoc();
  if (auto *sourceApply = loc.getAsASTNode<ApplyExpr>()) {
    return initForApply(op, sourceApply);
  }

  if (auto fas = FullApplySite::isa(nonConstOp->getUser())) {
    if (auto isolationCrossing = fas.getIsolationCrossing()) {
      return initForApply(*isolationCrossing);
    }
  }

  auto *autoClosureExpr = loc.getAsASTNode<AutoClosureExpr>();
  if (!autoClosureExpr) {
    llvm::report_fatal_error("Unknown node");
  }

  auto *i = const_cast<SILInstruction *>(op->getUser());
  auto pai = ApplySite::isa(i);
  unsigned captureIndex = pai.getAppliedArgIndex(*op);

  auto captureInfo =
      autoClosureExpr->getCaptureInfo().getCaptures()[captureIndex];
  auto *captureDecl = captureInfo.getDecl();
  Walker walker(*this, captureDecl);
  autoClosureExpr->walk(walker);
}

//===----------------------------------------------------------------------===//
//                       MARK: Instruction Level Model
//===----------------------------------------------------------------------===//

namespace {

constexpr StringLiteral SEP_STR = "╾──────────────────────────────╼\n";
constexpr StringLiteral PER_FUNCTION_SEP_STR =
    "╾++++++++++++++++++++++++++++++╼\n";

} // namespace

//===----------------------------------------------------------------------===//
//                          MARK: PartitionOpBuilder
//===----------------------------------------------------------------------===//

namespace {

struct PartitionOpBuilder {
  /// Parent translator that contains state.
  PartitionOpTranslator *translator;

  /// Used to statefully track the instruction currently being translated, for
  /// insertion into generated PartitionOps.
  SILInstruction *currentInst = nullptr;

  /// List of partition ops mapped to the current instruction. Used when
  /// generating partition ops.
  std::vector<PartitionOp> *currentInstPartitionOps = nullptr;

  /// The initial partition op index since the last reset. We use this so that
  /// we can dump out the partition ops that we generated for a specific
  /// instruction without needing to waste cycles maintaining a separate
  /// SmallVector of PartitionOps inside of PartitionOpBuilder.
  unsigned initialPartitionOpIndex = 0;

  void initialize(std::vector<PartitionOp> &foundPartitionOps) {
    assert(foundPartitionOps.empty());
    currentInstPartitionOps = &foundPartitionOps;
    initialPartitionOpIndex = currentInstPartitionOps->size();
  }

  SILFunction *getFunction() const {
    assert(currentInst);
    return currentInst->getFunction();
  }

  void reset(SILInstruction *inst) {
    assert(currentInstPartitionOps);
    currentInst = inst;
    initialPartitionOpIndex = currentInstPartitionOps->size();
  }

  /// Return an ArrayRef containing the PartitionOps associated with the current
  /// instruction being built.
  ArrayRef<PartitionOp> getPartitionOpsForCurrentInst() const {
    assert(currentInstPartitionOps);
    unsigned numElts =
        currentInstPartitionOps->size() - initialPartitionOpIndex;
    return llvm::ArrayRef(*currentInstPartitionOps).take_back(numElts);
  }

  Element lookupValueID(SILValue value);
  bool valueHasID(SILValue value, bool dumpIfHasNoID = false);

  Element getActorIntroducingRepresentative(SILIsolationInfo actorIsolation);
  Element getEltForOverwrittenMemoryLocation(Operand *overwrittingUse);

  void addAssignFresh(TrackableValue value) {
    if (value.isSendable())
      return;
    auto id = lookupValueID(value.getRepresentative().getValue());
    currentInstPartitionOps->emplace_back(
        PartitionOp::AssignFresh(id, currentInst));
  }

  /// Assign fresh an entire range of values to the same region.
  template <typename ValueRangeTy>
  void addAssignFresh(ValueRangeTy values) {
    auto iter = values.begin();
    auto end = values.end();
    if (iter == end)
      return;

    TrackableValue first = *iter;
    ++iter;
    currentInstPartitionOps->emplace_back(
        PartitionOp::AssignFresh(first.getID(), currentInst));

    while (iter != end) {
      currentInstPartitionOps->emplace_back(PartitionOp::AssignFreshAssign(
          (*iter).getID(), first.getID(), currentInst));
      ++iter;
    }
  }

  /// Assign to \p srcOperand to \p destValue as a direct result. This means
  /// that the destValue can either be an address or object but in either case
  /// must be a new SSA value. It is incorrect to use this API to assign into an
  /// SSA value that is a separate memory address produced by a different
  /// instruction.
  ///
  /// Ok:
  ///
  /// struct_extract // object.
  /// pack_element_get // produces a new address that must be tracked
  /// separately.
  ///
  /// Bad:
  ///
  /// alloc_stack
  void addAssignDirectResult(TrackableValue destValue, Operand *srcOperand) {
    assert(valueHasID(srcOperand->get(), /*dumpIfHasNoID=*/true) &&
           "source value of assignment should already have been encountered");

    Element srcID = lookupValueID(srcOperand->get());
    if (destValue.getID() == srcID) {
      REGIONBASEDISOLATION_LOG(llvm::dbgs()
                               << "    Skipping assign since tgt and src have "
                                  "the same representative.\n");
      REGIONBASEDISOLATION_LOG(llvm::dbgs()
                               << "    Rep ID: %%" << srcID.num << ".\n");
      return;
    }

    currentInstPartitionOps->emplace_back(PartitionOp::AssignDirect(
        destValue.getID(), lookupValueID(srcOperand->get()), srcOperand));
  }

  /// Assign \p srcOperand to the memory location \p destOperand points to as an
  /// indirect result.
  ///
  /// This is used when one is assigning to a memory location that was created
  /// by a different instruction. We will regardless of init/assign always
  /// create a new value for the old value that was potentially in the memory
  /// location originally. If there wasn't a value there then we know that we
  /// are just creating a new region for the value. We could in the future more
  /// exactly track memory value initialization and destruction in the
  /// dataflow. But for now we do not, so there isn't any harm.
  ///
  /// Example:
  ///
  ///   %0 = alloc_stack
  ///   store %newValue to [init] %0
  void addAssignIndirectResult(Operand *destOperand, Operand *srcOperand) {
    assert(valueHasID(destOperand->get(), /*dumpIfHasNoID=*/true) &&
           "dest value of assignment should have already been encountered");
    assert(valueHasID(srcOperand->get(), /*dumpIfHasNoID=*/true) &&
           "source value of assignment should already have been encountered");

    Element destID = lookupValueID(destOperand->get());
    Element srcID = lookupValueID(srcOperand->get());
    if (destID == srcID) {
      REGIONBASEDISOLATION_LOG(llvm::dbgs()
                               << "    Skipping assign since tgt and src have "
                                  "the same representative.\n");
      REGIONBASEDISOLATION_LOG(llvm::dbgs()
                               << "    Rep ID: %%" << srcID.num << ".\n");
      return;
    }

    currentInstPartitionOps->emplace_back(PartitionOp::AssignIndirect(
        destID, srcID, getEltForOverwrittenMemoryLocation(destOperand),
        srcOperand));
  }

  void addSend(TrackableValue value, Operand *op,
               PartitionOp::Options options = {}) {
    if (value.isSendable())
      return;

    auto representative = value.getRepresentative().getValue();
    assert(valueHasID(representative) &&
           "sent value should already have been encountered");

    currentInstPartitionOps->emplace_back(
        PartitionOp::Send(lookupValueID(representative), op, options));
  }

  void addUndoSend(TrackableValue value, SILInstruction *unsendingInst) {
    if (value.isSendable())
      return;

    auto representative = value.getRepresentative().getValue();
    assert(valueHasID(representative) &&
           "sent value should already have been encountered");

    currentInstPartitionOps->emplace_back(
        PartitionOp::UndoSend(lookupValueID(representative), unsendingInst));
  }

  /// Undo the sends by \p sendingOps after \p unsendingInst.
  void addUndoSendByOperands(ArrayRef<Operand *> sendingOps,
                             SILInstruction *unsendingInst);

  void addMerge(TrackableValue destValue, Operand *srcOperand,
                RegionMergeReason reason = RegionMergeReason::Unknown) {
    if (destValue.isSendable())
      return;
    auto rep = destValue.getRepresentative().getValue();
    assert(valueHasID(rep, /*dumpIfHasNoID=*/true) &&
           valueHasID(srcOperand->get(), /*dumpIfHasNoID=*/true) &&
           "merged values should already have been encountered");

    if (lookupValueID(rep) == lookupValueID(srcOperand->get()))
      return;

    currentInstPartitionOps->emplace_back(
        PartitionOp::Merge(lookupValueID(rep), lookupValueID(srcOperand->get()),
                           reason, srcOperand));
  }

  /// Merge a tracked source that is the non-Sendable base of \p srcOperand.
  /// The operand is retained so diagnostics still point at the SIL use which
  /// caused the regions to be joined.
  void addMerge(TrackableValue destValue, TrackableValue srcValue,
                Operand *srcOperand,
                RegionMergeReason reason = RegionMergeReason::Unknown) {
    if (destValue.isSendable() || srcValue.isSendable())
      return;

    if (destValue.getID() == srcValue.getID())
      return;

    currentInstPartitionOps->emplace_back(PartitionOp::Merge(
        destValue.getID(), srcValue.getID(), reason, srcOperand));
  }

  /// Mark \p value artifically as being part of an actor-isolated region by
  /// introducing a new fake actor introducing representative and merging them.
  void addActorIntroducingInst(TrackableValue sourceValue,
                               Operand *sourceOperand,
                               SILIsolationInfo actorIsolation) {
    auto elt = getActorIntroducingRepresentative(actorIsolation);
    currentInstPartitionOps->emplace_back(
        PartitionOp::AssignFresh(elt, currentInst));
    currentInstPartitionOps->emplace_back(PartitionOp::Merge(
        elt, sourceValue.getID(), RegionMergeReason::ActorIntroducingInst,
        sourceOperand));
  }

  void addActorIntroducingInst(
      ArrayRef<std::pair<Operand *, TrackableValue>> sourceOperandTVPairs,
      SILIsolationInfo actorIsolation) {
    auto elt = getActorIntroducingRepresentative(actorIsolation);
    currentInstPartitionOps->emplace_back(
        PartitionOp::AssignFresh(elt, currentInst));
    for (auto pair : sourceOperandTVPairs) {
      currentInstPartitionOps->emplace_back(PartitionOp::Merge(
          elt, pair.second.getID(), RegionMergeReason::ActorIntroducingInst,
          pair.first));
    }
  }

  void addRequire(TrackableValueLookupResult value);

private:
  void addRequire(TrackableValue value, PartitionOp::Options options = {});

  void addRequire(std::optional<TrackableValue> value,
                  PartitionOp::Options options = {}) {
    if (!value)
      return;
    addRequire(*value, options);
  }

public:
  void addInOutSendingAtFunctionExit(TrackableValue value) {
    if (value.isSendable())
      return;
    auto rep = value.getRepresentative().getValue();
    assert(valueHasID(rep, /*dumpIfHasNoID=*/true) &&
           "required value should already have been encountered");
    currentInstPartitionOps->emplace_back(
        PartitionOp::InOutSendingAtFunctionExit(lookupValueID(rep),
                                                currentInst));
  }

  void addUnknownPatternError(SILValue value) {
    if (currentInst->getFunction()->getModule().getOptions()
            .AbortOnUnknownRegionIsolationPatternError) {
      llvm::report_fatal_error(
          "RegionIsolation: Found unknown SIL pattern in PartitionOpBuilder. "
          "See -sil-region-isolation-assert-on-unknown-pattern");
    }
    currentInstPartitionOps->emplace_back(
        PartitionOp::UnknownPatternError(lookupValueID(value), currentInst));
  }

  void addMergeError(SILValue value) {
    currentInstPartitionOps->emplace_back(
        PartitionOp::UnknownPatternError(lookupValueID(value), currentInst));
  }

  void addNonSendableIsolationCrossingResultError(TrackableValue value) {
    if (value.isSendable())
      return;
    auto rep = value.getRepresentative().getValue();
    currentInstPartitionOps->emplace_back(
        PartitionOp::NonSendableIsolationCrossingResult(lookupValueID(rep),
                                                        currentInst));
  }

  SWIFT_DEBUG_DUMP { print(llvm::dbgs()); }

  void print(llvm::raw_ostream &os) const;
};

} // namespace

//===----------------------------------------------------------------------===//
//                     MARK: Top Level Translator Struct
//===----------------------------------------------------------------------===//

namespace {

enum class TranslationSemantics {
  /// An instruction that does not affect region-based state or if it does we
  /// would like to error on some other use. An example would be something
  /// like end_borrow, inject_enum_addr, or alloc_global. We do not produce
  /// any partition op.
  Ignored,

  /// An instruction whose result produces a completely new region. E.x.:
  /// alloc_box, alloc_pack, key_path, a function without any parameters. This
  /// results in the translator producing a partition op that introduces the new
  /// region.
  ///
  /// NOTE: This just introduces a new value and must always occur before a
  /// value is actually used. The isolation of the value is actually determined
  /// by invoking tryToTrackValue and SILIsolationInfo::get().
  AssignFresh,

  /// An instruction that merges together all of its operands regions and
  /// assigns all of its results to be that new merged region. If the
  /// instruction does not have any non-Sendable operands, we produce a new
  /// singular region that all of the results are assigned to.
  ///
  /// IMPORTANT: This semantic only handles direct (SSA) results. It does NOT
  /// properly handle indirect results, i.e., memory locations that are written
  /// to by the instruction. For instructions with indirect results, write a
  /// custom handler using TranslationSemantics::Special that calls
  /// translateSILMultiAssign with the indirect result operands passed as the
  /// second parameter. This is necessary because indirect writes must track
  /// the region of the value being overwritten, not just produce a new region.
  ///
  /// Note: It IS safe to use AssignDirect for instructions that produce a new
  /// SSA address value (like init_existential_addr or ref_element_addr) since
  /// these create new address references rather than writing to existing
  /// memory.
  ///
  /// From a partition op perspective, we emit require partition ops for each
  /// of the operands of the instruction, then merge the operand partition
  /// ops. If we do not have any non-Sendable operands, we then create an
  /// assign fresh op for the first result. If we do, we assign the first
  /// result to that merged region. Regardless of the case, we then assign all
  /// of the rest of the results to the region of the first operand.
  AssignDirect,

  /// An instruction that getUnderlyingTrackedValue looks through and thus we
  /// look through from a region translation perspective. The result of this
  /// is we do not produce a new partition op and just assert that
  /// getUnderlyingTrackedValue can look through the instruction.
  LookThrough,

  /// Require that the region associated with a value not be consumed at this
  /// program point.
  Require,

  /// A "CopyLikeInstruction" with a Dest and Src operand value. If the store
  /// is considered to be to unaliased store (computed through a combination
  /// of AccessStorage's isUniquelyIdentified check and a custom search for
  /// captures by partial apply), then we treat this like an assignment of src
  /// to dest and emit assign partition ops. Otherwise, we emit merge
  /// partition ops so that we merge the old region of dest into the new src
  /// region. This ensures in the case of our value being captured by a
  /// closure, we do not lose that the closure could affect the memory
  /// location.
  Store,

  /// An instruction that is not handled in a standardized way. Examples:
  ///
  /// 1. Select insts.
  /// 2. Instructions without a constant way of being handled that change
  ///    their behavior depending on some state on the instruction itself.
  Special,

  /// An instruction that is a full apply site. Can cause sending or
  /// unsending of regions.
  Apply,

  /// A terminator instruction that acts like a phi in terms of its region.
  TerminatorPhi,

  /// An instruction that we should never see and if we do see, we should assert
  /// upon. This is generally used for non-Ownership SSA instructions and
  /// instructions that can only appear in Lowered SIL. Even if we should never
  /// see one of these instructions, we would still like to ensure that we
  /// handle every instruction to ensure we cover the IR.
  Asserting,

  /// An instruction that the checker thinks it can ignore as long as all of its
  /// operands are Sendable. If we see that such an instruction has a
  /// non-Sendable parameter, then someone added an instruction to the compiler
  /// without updating this code correctly. This is most likely driver error and
  /// should be caught in testing when we assert.
  AssertingIfNonSendable,

  /// Instructions that always unconditionally send all of their non-Sendable
  /// parameters and that do not have any results.
  SendingNoResult,
};

} // namespace

namespace {

llvm::raw_ostream &operator<<(llvm::raw_ostream &os,
                              TranslationSemantics semantics) {
  switch (semantics) {
  case TranslationSemantics::Ignored:
    os << "ignored";
    return os;
  case TranslationSemantics::AssignFresh:
    os << "assign_fresh";
    return os;
  case TranslationSemantics::AssignDirect:
    os << "assign";
    return os;
  case TranslationSemantics::LookThrough:
    os << "look_through";
    return os;
  case TranslationSemantics::Require:
    os << "require";
    return os;
  case TranslationSemantics::Store:
    os << "store";
    return os;
  case TranslationSemantics::Special:
    os << "special";
    return os;
  case TranslationSemantics::Apply:
    os << "apply";
    return os;
  case TranslationSemantics::TerminatorPhi:
    os << "terminator_phi";
    return os;
  case TranslationSemantics::Asserting:
    os << "asserting";
    return os;
  case TranslationSemantics::AssertingIfNonSendable:
    os << "asserting_if_nonsendable";
    return os;
  case TranslationSemantics::SendingNoResult:
    os << "sending_no_result";
    return os;
  }

  llvm_unreachable("Covered switch isn't covered?!");
}

} // namespace

namespace swift {
namespace regionanalysisimpl {

static void
getPartitionOpsForInstruction(PartitionOpTranslator *translator,
                              SILInstruction *inst,
                              std::vector<PartitionOp> &foundPartitionOps);

static void
getPartitionOpsForBlock(PartitionOpTranslator *translator, SILBasicBlock *block,
                        std::vector<PartitionOp> &foundPartitionOps);

/// PartitionOpTranslator is responsible for performing the translation from
/// SILInstructions to PartitionOps. Not all SILInstructions have an effect on
/// the region partition, and some have multiple effects - such as an
/// application pairwise merging its arguments - so the core functions like
/// translateSILBasicBlock map SILInstructions to std::vectors of PartitionOps.
/// No more than a single instance of PartitionOpTranslator should be used for
/// each SILFunction, as SILValues are assigned unique IDs through the
/// nodeIDMap. Some special correspondences between SIL values are also tracked
/// statefully by instances of this class, such as the "projection"
/// relationship: instructions like begin_borrow and begin_access create
/// effectively temporary values used for alternative access to base "projected"
/// values. These are tracked to implement "write-through" semantics for
/// assignments to projections when they're addresses.
///
/// TODO: when translating basic blocks, optimizations might be possible
///       that reduce lists of PartitionOps to smaller, equivalent lists
class PartitionOpTranslator {
  friend PartitionOpBuilder;
  friend void(getPartitionOpsForInstruction)(PartitionOpTranslator *,
                                             SILInstruction *,
                                             std::vector<PartitionOp> &);
  friend void(getPartitionOpsForBlock)(PartitionOpTranslator *, SILBasicBlock *,
                                       std::vector<PartitionOp> &);
  SILFunction *function;

  /// The initial partition of the entry block.
  ///
  /// This contains a single region for non-sending parameters as well as
  /// separate regions for each sending parameter.
  std::optional<Partition> initialEntryBlockPartition;

  /// A builder struct that we use to convert individual instructions into lists
  /// of PartitionOps.
  PartitionOpBuilder builder;

  PartialApplyReachabilityDataflow partialApplyReachabilityDataflow;

  RegionAnalysisValueMap &valueMap;

  /// Creates the sets of operands that UndoSendByOperands ops undo the sends
  /// of. The same factory creates the sets of operands that sent each region.
  SendingOperandSetFactory &ptrSetFactory;

  void gatherFlowInsensitiveInformationBeforeDataflow() {
    REGIONBASEDISOLATION_LOG(llvm::dbgs()
                             << SEP_STR
                             << "Performing pre-dataflow scan to gather "
                                "flow insensitive information "
                             << function->getName() << ":\n"
                             << SEP_STR);

    for (auto &block : *function) {
      for (auto &inst : block) {
        if (auto *pai = dyn_cast<PartialApplyInst>(&inst)) {
          ApplySite applySite(pai);
          for (Operand &op : applySite.getArgumentOperands()) {
            // See if this operand is inout_aliasable or is passed as a box. In
            // such a case, we are passing by reference so we need to add it to
            // the reachability.
            if (applySite.getArgumentConvention(op) ==
                    SILArgumentConvention::Indirect_InoutAliasable ||
                op.get()->getType().is<SILBoxType>())
              partialApplyReachabilityDataflow.add(&op);

            // See if this instruction is a partial apply whose non-sendable
            // address operands we need to mark as captured_uniquely identified.
            //
            // If we find an address or a box of a non-Sendable type that is
            // passed to a partial_apply, mark the value's representative as
            // being uniquely identified and captured.
            SILValue val = op.get();
            if (val->getType().isAddress() &&
                SILIsolationInfo::isNonSendable(val)) {
              auto trackVal = getTrackableValue(val, true);
              (void)trackVal;
              REGIONBASEDISOLATION_LOG(
                  trackVal.print(val->getFunction(), llvm::dbgs()));
              continue;
            }
            if (auto *pbi = dyn_cast<ProjectBoxInst>(val)) {
              if (SILIsolationInfo::isNonSendable(pbi)) {
                auto trackVal = getTrackableValue(val, true);
                (void)trackVal;
                continue;
              }
            }
          }
        }
      }
    }

    // Once we have finished processing all blocks, propagate reachability.
    partialApplyReachabilityDataflow.propagateReachability();
  }

  /// Returns the definition of the closure \p pai's callee, or nullptr if
  /// it's unknown or only a declaration.
  static SILFunction *getCalleeDefinition(PartialApplyInst *pai) {
    auto *calleeFn = pai->getCalleeFunction();
    if (!calleeFn || !calleeFn->isDefinition())
      return nullptr;
    return calleeFn;
  }

  /// The results of getSentCapturesOfNoncopyableClosure for the isolated
  /// non-escaping noncopyable closures, which are needed both where the
  /// closure is formed and where it's passed to a call.
  llvm::DenseMap<PartialApplyInst *, std::optional<SentValues>>
      isolatedClosureSentCaptures;

  /// Returns the sent captures of the isolated non-escaping noncopyable closure
  /// \p pai, or std::nullopt if its body isn't available.
  std::optional<SentValues>
  getSentCapturesOfIsolatedNoncopyableClosure(PartialApplyInst *pai) {
    auto [iter, inserted] = isolatedClosureSentCaptures.try_emplace(pai);
    if (inserted)
      iter->second =
          getSentCapturesOfNoncopyableClosure(pai, /*analyzeBody=*/true);
    return iter->second;
  }

  /// Returns how each argument operand of \p pai is sent, relative to the
  /// closure's isolation, or std::nullopt if the body needs to be analyzed but
  /// isn't available.
  std::optional<SentValues>
  getSentCapturesOfNoncopyableClosure(PartialApplyInst *pai, bool analyzeBody) {
    ApplySite callSite(pai);
    auto captures = callSite.getArgumentOperands();
    SentValues result(captures.size());

    SmallVector<unsigned, 4> capturesToAnalyze;
    for (auto [index, op] : llvm::enumerate(captures)) {
      if (!tryToTrackValue(op.get()))
        continue;
      if (callSite.isSending(op))
        result.markSent(index, /*outsideIsolation=*/true);
      else if (analyzeBody)
        capturesToAnalyze.push_back(index);
    }
    if (capturesToAnalyze.empty())
      return result;

    auto *calleeFn = getCalleeDefinition(pai);
    if (!calleeFn)
      return std::nullopt;

    // A capture that can't be inferred to be `sending` isn't disconnected in
    // the body, so the body can't send it.
    SmallVector<unsigned, 4> inferableCaptures;
    SmallVector<SILValue, 4> calleeArgs;
    for (unsigned index : capturesToAnalyze) {
      auto *calleeArg = cast<SILFunctionArgument>(
          callSite.getCalleeArgument(calleeFn, captures[index]));
      if (!SILIsolationInfo::canInferSendingForClosureCapture(calleeArg))
        continue;
      inferableCaptures.push_back(index);
      calleeArgs.push_back(calleeArg);
    }
    if (inferableCaptures.empty())
      return result;

    // If the body can't be analyzed, conservatively send all of the captures
    // that can be inferred to be `sending`.
    PostOrderFunctionInfo calleePOFI(calleeFn);
    RegionAnalysisFunctionInfo calleeInfo(calleeFn, &calleePOFI);
    if (!calleeInfo.isSupportedFunction()) {
      for (unsigned index : inferableCaptures)
        result.markSent(index, /*outsideIsolation=*/true);
      return result;
    }

    auto sentArgs = calleeInfo.wereValuesEverSent(
        calleeArgs, SILIsolationInfo::getFunctionIsolation(calleeFn));
    for (auto [argIndex, index] : llvm::enumerate(inferableCaptures)) {
      if (sentArgs.isSent(argIndex))
        result.markSent(index, sentArgs.isSentOutsideIsolation(argIndex));
    }
    return result;
  }

  /// How translateSILPartialApply translates a partial_apply.
  enum class PartialApplyKind {
    /// A Sendable closure that isn't global actor isolated, which isn't
    /// tracked.
    Untracked,
    /// The closure of an async let.
    AsyncLetBegin,
    /// A reabstraction thunk.
    ReabstractionThunk,
    /// An isolated closure, which sends all of its captures when it's formed.
    Isolated,
    /// Any other closure.
    Nonisolated,
  };

  /// Classifies how translateSILPartialApply translates \p pai. If \p pai is
  /// an isolated closure, sets \p isolation to its isolation.
  static PartialApplyKind classifyPartialApply(PartialApplyInst *pai,
                                               SILIsolationInfo &isolation) {
    // If our partial apply is Sendable and not global actor isolated, we will
    // have emitted an earlier warning in Sema. If we have a
    // global-actor-isolated partial_apply, we can be looser and can use region
    // isolation since we know that the Sendable closure will be executed
    // serially due to the closure having to run on the global actor queue
    // meaning that we do not have to worry about the Sendable closure being run
    // concurrency.
    if (pai->getFunctionType()->isSendableType()) {
      auto isolationInfo = SILIsolationInfo::get(pai);
      if (!isolationInfo || !isolationInfo.hasActorIsolation() ||
          !isolationInfo.getActorIsolation().isGlobalActor())
        return PartialApplyKind::Untracked;
    }

    // NOTE: If it is an async_let, then the closure itself will be Sendable. We
    // treat passing in a value into the async Sendable closure as sending
    // it into the closure.
    if (isAsyncLetBeginPartialApply(pai))
      return PartialApplyKind::AsyncLetBegin;

    if (auto *calleeFn = pai->getCalleeFunction();
        calleeFn && calleeFn->isThunk() == IsReabstractionThunk)
      return PartialApplyKind::ReabstractionThunk;

    if (auto isolationInfo = SILIsolationInfo::get(pai);
        isolationInfo && !isolationInfo.isDisconnected()) {
      isolation = isolationInfo;
      return PartialApplyKind::Isolated;
    }
    return PartialApplyKind::Nonisolated;
  }

  /// \p argument is a non-escaping noncopyable value. If it's an isolated
  /// closure, which sends all of its captures when it's formed (see
  /// translateIsolatedPartialApply), undo the send of the captures that can be
  /// inferred to be `sending` but that its body doesn't actually send.
  ///
  /// The body can tie those captures to each other, to a parameter of the
  /// closure, or to its result. So, like the captures of a nonisolated
  /// noncopyable closure, which are merged into the closure's region, they are
  /// merged with each other and with the other non-sending arguments and
  /// results of the call, \p nonSendingOperands and \p nonSendingResults.
  void tryUndoSendOfValuesCapturedByNonescapingNoncopyableClosure(
      Operand *argument, ArrayRef<Operand *> nonSendingOperands,
      ArrayRef<SILValue> nonSendingResults) {
    // Dig up partial_apply that represents the closure.
    auto *pai = getUnderlyingPartialApply(argument->get());
    if (!pai || !pai->hasCalledAtMostOnceSemantics())
      return;

    // If the closure is nonisolated then it only sends the captures that its
    // body sends (see translateSILNoncopyablePartialApply).
    SILIsolationInfo isolation;
    if (classifyPartialApply(pai, isolation) != PartialApplyKind::Isolated)
      return;

    auto *calleeFn = getCalleeDefinition(pai);
    if (!calleeFn)
      return;

    auto sentCaptures = getSentCapturesOfIsolatedNoncopyableClosure(pai);
    if (!sentCaptures)
      return;

    ApplySite callSite(pai);
    SmallVector<Operand *, 4> unsentCaptures;
    for (auto [index, op] : llvm::enumerate(callSite.getArgumentOperands())) {
      if (sentCaptures->isSent(index))
        continue;

      // The other captures stay sent, like the captures of any other isolated
      // closure.
      if (!SILIsolationInfo::canInferSendingForClosureCapture(
              cast<SILFunctionArgument>(
                  callSite.getCalleeArgument(calleeFn, op))))
        continue;

      auto trackedValue = tryToTrackValue(op.get());
      if (!trackedValue || trackedValue->value.isSendable())
        continue;
      unsentCaptures.push_back(&op);
    }
    if (unsentCaptures.empty())
      return;

    // Only undo the sends by the closure. If a capture's region was also sent
    // by something else, such as a `sending` argument of the call, it stays
    // sent.
    builder.addUndoSendByOperands(unsentCaptures, argument->getUser());

    // The other non-sending arguments and results of the call are already in
    // the closure's region, so merge into any one of them. If there are none,
    // don't merge into the closure's region, which is actor-isolated.
    auto isNonSendable = [&](SILValue value) {
      auto trackedValue = tryToTrackValue(value);
      return trackedValue && trackedValue->value.isNonSendable();
    };
    SILValue dest;
    for (Operand *op : nonSendingOperands) {
      if (op != argument && isNonSendable(op->get())) {
        dest = op->get();
        break;
      }
    }
    for (SILValue result : nonSendingResults) {
      if (dest)
        break;
      if (isNonSendable(result))
        dest = result;
    }

    auto capturesToMerge = ArrayRef(unsentCaptures);
    if (!dest) {
      dest = capturesToMerge.front()->get();
      capturesToMerge = capturesToMerge.drop_front();
    }
    translateSILMerge(dest, capturesToMerge, /*requireOperands=*/false,
                      RegionMergeReason::NonisolatedFunction);
  }

public:
  PartitionOpTranslator(SILFunction *function, PostOrderFunctionInfo *pofi,
                        RegionAnalysisValueMap &valueMap,
                        IsolationHistory::Factory &historyFactory,
                        SendingOperandSetFactory &ptrSetFactory)
      : function(function), initialEntryBlockPartition(),
        partialApplyReachabilityDataflow(function, valueMap, pofi),
        valueMap(valueMap), ptrSetFactory(ptrSetFactory) {
    builder.translator = this;

    REGIONBASEDISOLATION_LOG(
        llvm::dbgs()
            << PER_FUNCTION_SEP_STR
            << "Beginning processing: " << function->getName() << '\n'
            << "Demangled: "
            << Demangle::demangleSymbolAsString(
                   function->getName(),
                   Demangle::DemangleOptions::SimplifiedUIDemangleOptions())
            << '\n'
            << PER_FUNCTION_SEP_STR << "Dump:\n";
        function->print(llvm::dbgs()));

    gatherFlowInsensitiveInformationBeforeDataflow();

    REGIONBASEDISOLATION_LOG(llvm::dbgs() << "Initializing Function Args:\n");
    auto functionArguments = function->getArguments();
    if (functionArguments.empty()) {
      REGIONBASEDISOLATION_LOG(llvm::dbgs() << "    None.\n");
      initialEntryBlockPartition = Partition::singleRegion(
          SILLocation::invalid(), {}, historyFactory.get());
      return;
    }

    llvm::SmallVector<Element, 8> nonSendableJoinedIndices;
    llvm::SmallVector<Element, 8> nonSendableSeparateIndices;
    for (SILArgument *arg : functionArguments) {
      // This will decide what the isolation region is.
      if (auto lookupResult = tryToTrackValue(arg)) {
        auto value = lookupResult->value;
        assert(value.isNonSendable() &&
               "We should never see a sendable function argument from "
               "tryToTrackValue since we will never have a non-Sendable base");

        // If we can send our parameter, just add it to
        // nonSendableSeparateIndices.
        //
        // NOTE: We do not support today the ability to have multiple parameters
        // send together as part of the same region.
        if (canFunctionArgumentBeSent(cast<SILFunctionArgument>(arg))) {
          REGIONBASEDISOLATION_LOG(llvm::dbgs() << "    %%" << value.getID()
                                                << " (sending): " << *arg);
          nonSendableSeparateIndices.push_back(value.getID());
          continue;
        }

        // Otherwise, it is one of our merged parameters. Add it to the never
        // send list and to the region join list.
        REGIONBASEDISOLATION_LOG(
            llvm::dbgs() << "    %%" << value.getID() << ": ";
            value.print(function, llvm::dbgs()); llvm::dbgs() << *arg);
        nonSendableJoinedIndices.push_back(value.getID());
      } else {
        REGIONBASEDISOLATION_LOG(llvm::dbgs() << "    Sendable: " << *arg);
      }
    }

    initialEntryBlockPartition = Partition::singleRegion(
        SILLocation::invalid(), nonSendableJoinedIndices, historyFactory.get());
    for (Element elt : nonSendableSeparateIndices) {
      initialEntryBlockPartition->trackNewElement(elt);
    }
  }

  bool isClosureCaptured(SILValue value, SILInstruction *inst) const {
    return partialApplyReachabilityDataflow.isReachable(value, inst);
  }

  std::optional<TrackableValue> getValueForId(Element id) const {
    return valueMap.getValueForId(id);
  }

  RegionAnalysisValueMap &getValueMap() const { return valueMap; }

  SendingOperandSetFactory &getOperandSetFactory() const {
    return ptrSetFactory;
  }

private:
  TrackableValueLookupResult
  getTrackableValue(SILValue value,
                    bool isAddressCapturedByPartialApply = false) {
    return valueMap.getTrackableValue(value, isAddressCapturedByPartialApply);
  }

  std::optional<TrackableValueLookupResult>
  tryToTrackValue(SILValue value) const {
    return valueMap.tryToTrackValue(value);
  }

  /// If \p value already has state associated with it, return that. Otherwise
  /// begin tracking \p value and initialize its isolation info to be \p.
  ///
  /// This is in contrast to tryToTrackValue which infers isolation
  /// information. This should only be used in exceptional cases when one 100%
  /// knows what the isolation is already. E.x.: a partial_apply.
  std::optional<std::pair<TrackableValue, bool>>
  initializeTrackedValue(SILValue value, SILIsolationInfo info) const {
    auto trackedValuePair = valueMap.initializeTrackableValue(value, info);

    // If we have a Sendable value return none.
    if (!trackedValuePair.first.isNonSendable())
      return {};

    return trackedValuePair;
  }

  TrackableValue
  getActorIntroducingRepresentative(SILInstruction *introducingInst,
                                    SILIsolationInfo actorIsolation) const {
    return valueMap.getActorIntroducingRepresentative(introducingInst,
                                                      actorIsolation);
  }

  bool valueHasID(SILValue value, bool dumpIfHasNoID = false) {
    return valueMap.valueHasID(value, dumpIfHasNoID);
  }

  Element lookupValueID(SILValue value) {
    return valueMap.lookupValueID(value);
  }

public:
  /// Return the partition consisting of all function arguments.
  ///
  /// Used to initialize the initial partition of the entry block of the CFG.
  const Partition &getInitialEntryPartition() const {
    return *initialEntryBlockPartition;
  }

  /// Get the results of an apply instruction.
  ///
  /// This is the single result value for most apply instructions, but for try
  /// apply it is the two arguments to each succ block.
  void getApplyResults(const SILInstruction *inst,
                       SmallVectorImpl<SILValue> &foundResults) {
    if (isa<ApplyInst, BeginApplyInst, BuiltinInst, PartialApplyInst>(inst)) {
      copy(inst->getResults(), std::back_inserter(foundResults));
      return;
    }

    if (auto tryApplyInst = dyn_cast<TryApplyInst>(inst)) {
      foundResults.emplace_back(tryApplyInst->getNormalBB()->getArgument(0));
      if (tryApplyInst->getErrorBB()->getNumArguments() > 0) {
        foundResults.emplace_back(tryApplyInst->getErrorBB()->getArgument(0));
      }
      return;
    }

    if (auto *tryBeginApplyInst = dyn_cast<TryBeginApplyInst>(inst)) {
      copy(tryBeginApplyInst->getNormalBB()->getArguments(),
           std::back_inserter(foundResults));
      foundResults.emplace_back(tryBeginApplyInst->getErrorBB()->getArgument(0));
      return;
    }

    llvm::report_fatal_error("all apply instructions should be covered");
  }

  /// Require all non-sendable sources, merge their regions, and assign the
  /// resulting region to all non-sendable targets, or assign non-sendable
  /// targets to a fresh region if there are no non-sendable sources.
  ///
  /// \arg isolationInfo An isolation info that can be specified as the true
  /// base isolation of results. Otherwise, results are assumed to have a
  /// element isolation of disconnected. NOTE: The results will still be in the
  /// region of the non-Sendable arguments so at the region level they will have
  /// the same value.
  template <typename DirectResultsRangeTy, typename IndirectResultsRangeTy,
            typename SourceValueRangeTy>
  void
  translateSILMultiAssign(const DirectResultsRangeTy &directResultValues,
                          const IndirectResultsRangeTy &indirectResultAddresses,
                          const SourceValueRangeTy &sourceValues,
                          RegionMergeReason reason,
                          SILIsolationInfo resultIsolationInfoOverride = {},
                          bool requireSrcValues = true) {
    SmallVector<std::pair<Operand *, TrackableValue>, 8> sourceOperandTVPairs;
    SmallVector<TrackableValue, 8> directResultTVs;
    SmallVector<std::pair<Operand *, TrackableValue>, 8> indirectResultTVPairs;

    // For each operand...
    for (Operand *srcOperand : sourceValues) {
      // Grab our value...
      auto src = srcOperand->get();

      // Perform our lookup result.
      if (auto lookupResult = tryToTrackValue(src)) {
        // If our value is non-Sendable require it and if we have a base and
        // that base is non-Sendable, require that as well.
        //
        // DISCUSSION: The reason that this may be useful is for special
        // instructions like store_borrow. On the one hand, we want store_borrow
        // to act like a store in the sense that we want to combine the regions
        // of its src and dest... but at the same time, we do not want to treat
        // the store itself as a use of its parent value. We want that to be any
        // subsequent uses of the store_borrow.
        if (requireSrcValues) {
          builder.addRequire(*lookupResult);
        }

        auto value = lookupResult->value;

        // If our value was actually Sendable, skip it, we do not want to merge
        // anything.
        if (value.isSendable())
          continue;

        sourceOperandTVPairs.push_back({srcOperand, value});
      }
    }

    // Then process our direct results.
    for (SILValue result : directResultValues) {
      // If we had isolation info explicitly passed in... use our
      // resultIsolationInfoError. Otherwise, we want to infer.
      if (resultIsolationInfoOverride) {
        // We only get back result if it is non-Sendable.
        if (auto nonSendableValue =
                initializeTrackedValue(result, resultIsolationInfoOverride)) {
          // If we did not insert, emit an unknown patten error.
          if (!nonSendableValue->second) {
            builder.addUnknownPatternError(result);
          }
          directResultTVs.push_back(nonSendableValue->first);
        }
      } else {
        if (auto lookupResult = tryToTrackValue(result)) {
          if (lookupResult->value.isSendable())
            continue;
          auto value = lookupResult->value;
          directResultTVs.push_back(value);
        }
      }
    }

    // Finally, process our indirect results.
    for (Operand *result : indirectResultAddresses) {
      if (auto lookupResult = tryToTrackValue(result->get())) {
        if (lookupResult->value.isSendable())
          continue;
        auto value = lookupResult->value;
        indirectResultTVPairs.emplace_back(result, value);
      }
    }

    // Merge all srcs if we have any.
    if (sourceOperandTVPairs.size()) {
      // NOTE: A merge can fail if we have multiple operands with incompatible
      // regions. We will dynamically emit an error in such a case and not merge
      // that value into our region... we do want to merge /all/ other operands
      // though so we merge as much as possible. To ensure that this happens, we
      // merge all operands into the first operand's region to ensure that we
      // are always accumulating into a value that we haven't skipped since we
      // never skip the firstValue.
      auto firstValue = sourceOperandTVPairs[0].second;
      for (unsigned i = 1; i < sourceOperandTVPairs.size(); i++) {
        builder.addMerge(firstValue, sourceOperandTVPairs[i].first, reason);
      }
    }

    // If we do not have any non sendable results, return early.
    if (directResultTVs.empty() && indirectResultTVPairs.empty()) {
      // If we did not have any non-Sendable results and we did have
      // non-Sendable operands and we are supposed to mark value as actor
      // derived, introduce a fake element so we just propagate the actor
      // region.
      //
      // NOTE: Here we check if we have resultIsolationInfoOverride rather than
      // isolationInfo since we want to do this regardless of whether or not we
      // passed in a specific isolation info unlike earlier when processing
      // actual results.
      if (sourceOperandTVPairs.size() && resultIsolationInfoOverride) {
        builder.addActorIntroducingInst(sourceOperandTVPairs.back().second,
                                        sourceOperandTVPairs.back().first,
                                        resultIsolationInfoOverride);
      }

      return;
    }

    // If we do not have any non-Sendable srcs, then all of our results get one
    // large fresh region.
    if (sourceOperandTVPairs.empty()) {
      auto transformRange = makeTransformRange(
          iterator_range(indirectResultTVPairs),
          [](const std::pair<Operand *, TrackableValue> &pair) {
            return pair.second;
          });
      // TODO: How can we inject if there isn't an operand? I think we may need
      // to make a cheating way to do it.
      builder.addAssignFresh(
          llvm::concat<TrackableValue>(directResultTVs, transformRange));
      return;
    }

    if (resultIsolationInfoOverride)
      builder.addActorIntroducingInst(sourceOperandTVPairs.back().second,
                                      sourceOperandTVPairs.back().first,
                                      resultIsolationInfoOverride);

    // Otherwise, we need to assign all of the results to be in the same region
    // as the operands. Without losing generality, we just use the first
    // non-Sendable one.
    for (auto result : directResultTVs) {
      builder.addAssignDirectResult(result, sourceOperandTVPairs.front().first);
    }
    for (auto result : indirectResultTVPairs) {
      builder.addAssignIndirectResult(result.first,
                                      sourceOperandTVPairs.front().first);
    }
  }

  /// Send the parameters of our partial_apply.
  ///
  /// Handling async let has three-four parts:
  ///
  /// %partial_apply = partial_apply()
  /// %reabstraction = maybe reabstraction thunk of partial_apply
  /// builtin "async let start"(%reabstraction | %partial_apply)
  /// call %asyncLetGet()
  ///
  /// We send the captured parameters of %partial_apply at the async let
  /// start and then unsend them at async let get.
  void translateAsyncLetStart(BuiltinInst *bi) {
    // Just track the result of the builtin inst as an assign fresh. We do this
    // so we properly track the partial_apply get. We already sent the
    // parameters.
    if (auto lookupResult = tryToTrackValue(bi))
      builder.addAssignFresh(lookupResult->value);
  }

  /// For discussion on how we handle async let, please see the comment on
  /// translateAsyncLetStart.
  void translateAsyncLetGet(ApplyInst *ai) {
    // This looks through reabstraction thunks.
    auto source = findAsyncLetPartialApplyFromGet(ai);
    assert(source.has_value());

    // If we didn't find a partial_apply, then we must have had a
    // thin_to_thick_function meaning we did not capture anything.
    if (isa<ThinToThickFunctionInst *>(source.value()))
      return;

    // If our partial_apply was Sendable, then Sema should have checked that
    // none of our captures were non-Sendable and we should have emitted an
    // error earlier.
    assert(bool(source.value()) &&
           "AsyncLet Get should always have a derivable partial_apply");
    auto *pai = cast<PartialApplyInst *>(source.value());
    if (pai->getFunctionType()->isSendable())
      return;

    ApplySite applySite(pai);

    // For each of our partial apply operands...
    for (auto pair : llvm::enumerate(applySite.getArgumentOperands())) {
      Operand &op = pair.value();

      // If we are tracking the value...
      if (auto lookupResult = tryToTrackValue(op.get())) {
        auto trackedArgValue = lookupResult->value;

        // If we see that our arg value was Sendable, continue. We do not need
        // to consider a base here since when we capture variables, we always
        // capture them completely by reference meaning we will actually capture
        // the base.
        if (trackedArgValue.isSendable()) {
          assert(!lookupResult->base.has_value() && "Should never have a base");
          continue;
        }

        // Gather the isolation info from the AST for this operand...
        InferredCallerArgumentTypeInfo typeInfo;
        typeInfo.init(&op);

        // Then see if /any/ of our uses are passed to over a isolation boundary
        // that is actor isolated... if we find one continue so we do not undo
        // the send for that element.
        if (llvm::any_of(
                typeInfo.applyUses,
                [](const std::pair<Type, std::optional<ApplyIsolationCrossing>>
                       &data) {
                  // If we do not have an apply isolation crossing, we just use
                  // undefined crossing since that is considered nonisolated.
                  ApplyIsolationCrossing crossing;
                  return data.second.value_or(crossing)
                      .CalleeIsolation.isActorIsolated();
                }))
          continue;

        builder.addUndoSend(trackedArgValue, ai);
      }
    }
  }

  void translateSILPartialApplyAsyncLetBegin(PartialApplyInst *pai) {
    REGIONBASEDISOLATION_LOG(llvm::dbgs()
                             << "Translating Async Let Begin Partial Apply!\n");
    // Grab our partial apply and send all of its non-sendable
    // parameters. We do not merge the parameters since each individual capture
    // of the async let at the program level is viewed as still being in
    // separate regions. Otherwise, we would need to error on the following
    // code:
    //
    // let x = NonSendable(), x2 = NonSendable()
    // async let y = sendToActor(x) + sendToNonIsolated(x2)
    // _ = await y
    // useValue(x2)
    for (auto &op : ApplySite(pai).getArgumentOperands()) {
      if (auto lookupResult = tryToTrackValue(op.get())) {
        builder.addRequire(*lookupResult);
        builder.addSend(lookupResult->value, &op);
      }
    }

    // Then mark our partial_apply result as being returned fresh.
    if (auto lookupResult = tryToTrackValue(pai))
      builder.addAssignFresh(lookupResult->value);
  }

  void translateSILNoncopyablePartialApply(PartialApplyInst *pai) {
    REGIONBASEDISOLATION_LOG(llvm::dbgs()
                             << "Translating noncopyable Partial Apply!\n");

    // A noncopyable closure sends its explicitly `sending` captures when
    // it's formed. A nonescaping closure also sends the captures that its body
    // sends (or it sends all of its non-Sendable captures if the body can't be
    // analyzed). The remaining captures are merged into the closure's region.
    auto sentCaptures = getSentCapturesOfNoncopyableClosure(
        pai, /*analyzeBody=*/isNoEscapePartialApply(pai));

    SmallVector<Operand *, 8> operandsToMerge;
    for (auto [index, op] :
         llvm::enumerate(ApplySite(pai).getArgumentOperands())) {
      auto lookupResult = tryToTrackValue(op.get());
      if (!lookupResult)
        continue;

      if (sentCaptures && !sentCaptures->isSent(index)) {
        operandsToMerge.push_back(&op);
        continue;
      }
      builder.addRequire(*lookupResult);
      builder.addSend(lookupResult->value, &op);
    }

    SmallVector<SILValue, 8> directResults;
    getApplyResults(pai, directResults);
    translateSILMultiAssign(
        directResults,
        ArrayRef<Operand *>(), // No indirect results for a partial_apply.
        operandsToMerge,
        RegionMergeReason::NonisolatedClosure);
  }

  /// Handles the semantics for SIL applies that cross isolation.
  ///
  /// Semantically this causes all arguments of the applysite to be sent.
  void translateIsolatedPartialApply(PartialApplyInst *pai,
                                     SILIsolationInfo actorIsolation) {
    ApplySite applySite(pai);
    REGIONBASEDISOLATION_LOG(llvm::dbgs()
                             << "Translating Isolated Partial Apply!\n");

    // The body of a non-escaping noncopyable closure treats the captures that
    // it sends as disconnected, even if they share the closure's isolation. So
    // the captures that it sends outside of its own isolation domain must be
    // sent like `sending` arguments, without eliding the send or later uses
    // because the isolation matches. If the body isn't available, treat every
    // capture as sent outside of the closure's isolation domain.
    //
    // Whether the body treats a capture as disconnected depends on the
    // closure's AST type (see canInferSendingForClosureCapture), not on the
    // shape of its uses, so don't check isNoEscapePartialApply here.
    std::optional<SentValues> capturesSentByBody;
    bool bodyCanSendCaptures = pai->hasCalledAtMostOnceSemantics();
    if (bodyCanSendCaptures)
      capturesSentByBody = getSentCapturesOfIsolatedNoncopyableClosure(pai);

    // For each argument operand.
    for (auto [index, op] : llvm::enumerate(applySite.getArgumentOperands())) {
      // See if we tracked it.
      if (auto lookupResult = tryToTrackValue(op.get())) {
        // If we are tracking it, sent it and if it is actor derived, mark
        // our partial apply as actor derived.
        PartitionOp::Options options;
        if (bodyCanSendCaptures &&
            (!capturesSentByBody ||
             capturesSentByBody->isSentOutsideIsolation(index)))
          options |= PartitionOp::Flag::SendDespiteMatchingIsolation;
        builder.addRequire(*lookupResult);
        builder.addSend(lookupResult->value, &op, options);
      }
    }

    // Now that we have sent everything into the partial_apply, perform
    // an assign fresh for the partial_apply if it is non-Sendable. If we use
    // any of the sent values later, we will error, so it is safe to just
    // create a new value.
    if (pai->getFunctionType()->isSendable())
      return;

    auto trackedValue = initializeTrackedValue(pai, actorIsolation);
    assert(trackedValue && "Should not have happened already");
    assert(
        trackedValue->second &&
        "Insert should have happened since this could not happen before this");
    translateSILAssignFresh(trackedValue->first.getRepresentative().getValue());
  }

  void translateSILPartialApply(PartialApplyInst *pai) {
    SILIsolationInfo isolation;
    switch (classifyPartialApply(pai, isolation)) {
    case PartialApplyKind::Untracked:
      return;

    case PartialApplyKind::AsyncLetBegin:
      return translateSILPartialApplyAsyncLetBegin(pai);

    // Just do an assign of all of the operands to the result of the
    // partial_apply.
    case PartialApplyKind::ReabstractionThunk:
      return translateSILAssignDirect(pai, pai->getAllOperands());

    case PartialApplyKind::Isolated:
      return translateIsolatedPartialApply(pai, isolation);

    case PartialApplyKind::Nonisolated:
      break;
    }

    // Noncopyable closures are allowed to send their captures, which needs
    // special handling.
    if (pai->hasCalledAtMostOnceSemantics())
      return translateSILNoncopyablePartialApply(pai);

    SmallVector<SILValue, 8> directResults;
    getApplyResults(pai, directResults);
    translateSILMultiAssign(
        directResults,
        ArrayRef<Operand *>(), // No indirect results for a partial_apply.
        pai->getRealOperands(),
        RegionMergeReason::NonisolatedClosure);
  }

  void translateCreateAsyncTask(BuiltinInst *bi) {
    if (auto lookupResult = tryToTrackValue(bi->getOperand(1))) {
      builder.addRequire(*lookupResult);
      builder.addSend(lookupResult->value, &bi->getAllOperands()[1]);
    }

    // The new task and its initial context are fresh values.
    translateSILMultiAssign(bi->getResults(), ArrayRef<Operand *>(),
                            ArrayRef<Operand *>(), RegionMergeReason::Builtin);
  }

  void translateSILBuiltin(BuiltinInst *bi) {
    if (auto kind = bi->getBuiltinKind()) {
      if (kind == BuiltinValueKind::StartAsyncLetWithLocalBuffer) {
        return translateAsyncLetStart(bi);
      }

      if (kind == BuiltinValueKind::CreateAsyncTask) {
        return translateCreateAsyncTask(bi);
      }
    }

    // If we do not have a special builtin, just do a multi-assign. Builtins do
    // not cross async boundaries.
    //
    // TODO: Change this into a large switch so when builtins are added, this
    // code needs to be updated. We can even use a separate visitor if
    // needed. The important thing is that in the future, builtins that use
    // indirect results are passed in the indirect result array.
    return translateSILMultiAssign(bi->getResults(), ArrayRef<Operand *>(),
                                   makeOperandRefRange(bi->getAllOperands()),
                                   RegionMergeReason::Builtin);
  }

  void translateNonIsolationCrossingSILApply(FullApplySite fas) {
    // For non-self parameters, gather all of the sending parameters and
    // gather our non-sending parameters.
    SmallVector<Operand *, 8> nonSendingParameters;
    // Isolated non-escaping noncopyable closures require a post-call undo
    // of their un-sent captures.
    SmallVector<Operand *, 2> nonescapingCalledAtMostOnceArguments;
    SmallVector<Operand *, 8> sendingIndirectResults;

    // NOTE: We want to process indirect parameters as if they are
    // parameters... so we process them in nonSendingParameters.
    for (auto &op : fas->getAllOperands()) {
      // If op is the callee operand or type dependent operand, skip it.
      if (op.isTypeDependent())
        continue;

      if (fas.isCalleeOperand(op)) {
        if (auto calleeResult = tryToTrackValue(op.get())) {
          builder.addRequire(*calleeResult);
        }
        continue;
      }

      // If our parameter is not sending, just add it to the non-sending
      // parameters array and continue.
      if (!fas.isSending(op)) {
        auto argumentType = op.get()->getType();

        // Isolated non-escaping noncopyable closures require special
        // handling to undo send of non-Sendable captures that
        // weren't sent in the body.
        if (argumentType.hasCalledAtMostOnceSemantics() &&
            argumentType.containsNoEscapeFunction()) {
          nonescapingCalledAtMostOnceArguments.push_back(&op);
        }

        nonSendingParameters.push_back(&op);
        continue;
      }

      // Otherwise, first handle indirect result operands.
      if (fas.isIndirectResultOperand(op)) {
        sendingIndirectResults.push_back(&op);
        continue;
      }

      // Attempt to lookup the value we are passing as sending. We want to
      // require/send value if it is non-Sendable and require its base if it
      // is non-Sendable as well.
      if (auto lookupResult = tryToTrackValue(op.get())) {
        builder.addRequire(*lookupResult);
        builder.addSend(lookupResult->value, &op);
      }
    }

    SmallVector<SILValue, 8> applyResults;
    getApplyResults(*fas, applyResults);

    auto type = fas.getSubstCalleeSILType().castTo<SILFunctionType>();
    auto isolationInfo = SILIsolationInfo::get(*fas);

    SWIFT_DEFER {
      for (auto &op : fas->getAllOperands()) {
        if (!fas.isInOutSending(op))
          continue;
        if (auto lookupResult = tryToTrackValue(op.get())) {
          builder.addUndoSend(lookupResult->value, op.getUser());
        }
      }

      // Attempt to undo send of captures that weren't sent in the body of
      // an isolated non-escaping noncopyable closure.
      ArrayRef<SILValue> nonSendingResults;
      if (!type->hasSendingResult())
        nonSendingResults = applyResults;
      for (Operand *op : nonescapingCalledAtMostOnceArguments) {
        tryUndoSendOfValuesCapturedByNonescapingNoncopyableClosure(
            op, nonSendingParameters, nonSendingResults);
      }
    };

    // If our result is not a 'sending' result, just do the normal multi-assign.
    if (!type->hasSendingResult()) {
      return translateSILMultiAssign(
          applyResults, ArrayRef<Operand *>(), nonSendingParameters,
          RegionMergeReason::NonisolatedFunction, isolationInfo);
    }

    // If our result is a 'sending' result, then pass in empty as our results,
    // no override isolation, then perform assign fresh.
    ArrayRef<SILValue> empty;
    translateSILMultiAssign(empty, ArrayRef<Operand *>(), nonSendingParameters,
                            {});

    // Sending direct results.
    for (SILValue result : applyResults) {
      if (auto lookupResult = tryToTrackValue(result)) {
        builder.addAssignFresh(lookupResult->value);
      }
    }

    // Sending indirect results.
    for (Operand *op : sendingIndirectResults) {
      if (auto lookupResult = tryToTrackValue(op->get())) {
        builder.addAssignFresh(lookupResult->value);
      }
    }
  }

  void translateSILApply(SILInstruction *inst) {
    // Handles normal builtins and async let start.
    if (auto *bi = dyn_cast<BuiltinInst>(inst)) {
      return translateSILBuiltin(bi);
    }

    if (auto *eai = dyn_cast<EndApplyInst>(inst)) {
      // FIXME: This might not be not entirely correct.
      auto *coroutine = eai->getBeginApply().getInstruction();
      return translateSILMultiAssign(
          eai->getResults(), ArrayRef<Operand *>(),
          makeOperandRefRange(coroutine->getAllOperands()), {});
    }

    auto fas = FullApplySite::isa(inst);
    assert(bool(fas) && "Builtins should be handled above");

    // Handle async let get.
    if (auto *f = fas.getCalleeFunction()) {
      if (f->getName() == "swift_asyncLet_get") {
        return translateAsyncLetGet(cast<ApplyInst>(*fas));
      }
    }

    // If this apply does not cross isolation domains, it has normal
    // non-sending multi-assignment semantics
    if (!getApplyIsolationCrossing(*fas))
      return translateNonIsolationCrossingSILApply(fas);

    if (auto cast = dyn_cast<ApplyInst>(inst))
      return translateIsolationCrossingSILApply(cast);
    if (auto cast = dyn_cast<BeginApplyInst>(inst))
      return translateIsolationCrossingSILApply(cast);
    if (auto cast = dyn_cast<TryApplyInst>(inst)) {
      return translateIsolationCrossingSILApply(cast);
    }

    llvm_unreachable("Only ApplyInst, BeginApplyInst, and TryApplyInst should "
                     "cross isolation domains");
  }

  /// Handles the semantics for SIL applies that cross isolation.
  ///
  /// Semantically we are attempting to implement the following:
  ///
  /// * Step 1: Require all non-sending parameters and then send those
  ///   parameters. We perform all of the requires first and the sends second
  ///   since all of the parameters are getting sent to the same isolation
  ///   domains and become part of the same region in our callee. So in a
  ///   certain sense, we are performing a require over the entire merge of the
  ///   parameter regions and then send each constituant part of the region
  ///   without requiring again so we do not emit use-after-send diagnostics.
  ///
  /// * Step 2: Require/Send each of the sending parameters one by one. This
  ///   includes both 'sending' and 'inout sending' parameters. We purposely
  ///   interleave the require/send operations to ensure that if one passes a
  ///   value twice to different 'sending' or 'inout sending' parameters, we
  ///   will emit an error.
  ///
  /// * Step 3: Unsend each of the unsending parameters. Since our caller
  ///   ensures that 'inout sending' parameters are disconnected on return and
  ///   are in different regions from all other parameters, we can just simply
  ///   unsend the parameter so we can use it again later.
  void translateIsolationCrossingSILApply(FullApplySite applySite) {
    SmallVector<TrackableValue, 8> inoutSendingParams;

    // First go through and require all of our operands that are not 'sending'
    for (auto &op : applySite.getArgumentOperands()) {
      if (applySite.isSending(op))
        continue;
      if (auto lookupResult = tryToTrackValue(op.get()))
        builder.addRequire(*lookupResult);
    }

    // Then go through our operands again and send all of our non-sending
    // parameters. We do not interleave these sends with our requires since we
    // are considering these values to be merged into the same region. We could
    // also merge them in the caller but there is no point in doing so
    // semantically since the values cannot be used again locally.
    for (auto &op : applySite.getOperandsWithoutIndirectResults()) {
      if (applySite.isSending(op))
        continue;
      if (auto lookupResult = tryToTrackValue(op.get())) {
        builder.addSend(lookupResult->value, &op);
      }
    };

    // Then go through our 'sending' params and require/send each in sequence.
    //
    // We do this interleaved so that if a value is passed to multiple 'sending'
    // parameters, we emit errors.
    for (auto &op : applySite.getOperandsWithoutIndirectResults()) {
      if (!applySite.isSending(op))
        continue;
      auto lookupResult = tryToTrackValue(op.get());
      if (!lookupResult)
        continue;
      builder.addRequire(*lookupResult);
      builder.addSend(lookupResult->value, &op);
    }

    // Now use a SWIFT_DEFER so that when the function is done executing, we
    // unsend 'inout sending' params.
    SWIFT_DEFER {
      for (auto &op : applySite.getOperandsWithoutIndirectResults()) {
        if (!applySite.isInOutSending(op))
          continue;
        auto lookupResult = tryToTrackValue(op.get());
        if (!lookupResult)
          continue;
        builder.addUndoSend(lookupResult->value, *applySite);
      }
    };

    // Create a new assign fresh for each one of our values and unless our
    // return value is sending, emit an extra error bit on the results that are
    // non-Sendable.
    SmallVector<SILValue, 8> applyResults;
    getApplyResults(*applySite, applyResults);

    auto substCalleeType = applySite.getSubstCalleeType();

    // Today, all values in result info are sending or none are. So this is a
    // safe to check that we have a sending result. In the future if we allow
    // for sending to vary, then this code will need to be updated to vary with
    // each result.
    auto results = substCalleeType->getResults();
    auto *applyExpr = applySite->getLoc().getAsASTNode<ApplyExpr>();

    // We only emit the error if we do not have a sending result and if our
    // callee isn't nonisolated.
    //
    // DISCUSSION: If our callee is non-isolated, we know that the value must
    // have been returned as a non-sent disconnected value. The reason why this
    // is different from a sending result is that the result may be part of the
    // region of the operands while the sending result will not be. In either
    // case though, we do not want to emit the error.
    bool emitIsolationCrossingResultError =
        (results.empty() || !results[0].hasOption(SILResultInfo::IsSending)) &&
        // We have to check if we actually have an apply expr since we may not
        // have one if we are processing a SIL test case since SIL does not have
        // locations (which is how we grab our AST information).
        !(applyExpr && applyExpr->getIsolationCrossing()
                           ->getCalleeIsolation()
                           .isNonisolatedOrConcurrent());

    for (auto result : applyResults) {
      if (auto lookupResult = tryToTrackValue(result)) {
        builder.addAssignFresh(lookupResult->value);
        if (emitIsolationCrossingResultError)
          builder.addNonSendableIsolationCrossingResultError(
              lookupResult->value);
      }
    }

    // If we are supposed to emit isolation crossing errors, go through our
    // parameters and add the error on any indirect results that are
    // non-Sendable.
    if (emitIsolationCrossingResultError) {
      for (auto result : applySite.getIndirectSILResults()) {
        if (auto lookupResult = tryToTrackValue(result)) {
          builder.addNonSendableIsolationCrossingResultError(
              lookupResult->value);
        }
      }
    }
  }

  template <typename DestValues>
  void translateSILLookThrough(DestValues destValues, SILValue src) {
    auto srcResult = tryToTrackValue(src);

    for (SILValue dest : destValues) {
      // If we have a non-Sendable result and a Sendable src, we assign fresh.
      if (auto destResult = tryToTrackValue(dest)) {
        if (!srcResult || srcResult->value.isSendable()) {
          builder.addAssignFresh(destResult->value);
          continue;
        }

        // Otherwise, we do a real look through.
        assert(((!destResult || !srcResult || destResult->value.isSendable() ||
                 srcResult->value.isSendable()) ||
                destResult->value.getID() == srcResult->value.getID()) &&
               "srcID and dstID are different?!");
      }
    }
  }

  /// Add a look through operation. This asserts that dest and src map to the
  /// same ID. Should only be used on instructions that are always guaranteed to
  /// have this property due to getUnderlyingTrackedValue looking through them.
  ///
  /// DISCUSSION: We use this to ensure that the connection in between
  /// getUnderlyingTrackedValue and these instructions is enforced and
  /// explicit. Previously, we always called translateSILAssign and relied on
  /// the builder to recognize these cases and not create an assign
  /// PartitionOp. Doing such a thing obscures what is actually happening.
  template <>
  void translateSILLookThrough<SILValue>(SILValue dest, SILValue src) {
    auto srcResult = tryToTrackValue(src);

    if (auto destResult = tryToTrackValue(dest)) {
      if (!srcResult || srcResult->value.isSendable()) {
        builder.addAssignFresh(destResult->value);
        return;
      }

      // Otherwise, we do a real look through.
      assert(((!srcResult || destResult->value.isSendable() ||
               srcResult->value.isSendable()) ||
              destResult->value.getID() == srcResult->value.getID()) &&
             "srcID and dstID are different?!");
    }
  }

  void translateSILLookThrough(SingleValueInstruction *svi) {
    assert(svi->getNumRealOperands() == 1);
    auto srcResult = tryToTrackValue(svi->getOperand(0));
    if (auto destResult = tryToTrackValue(svi)) {
      if (!srcResult || srcResult->value.isSendable()) {
        builder.addAssignFresh(destResult->value);
        return;
      }

      // Otherwise, we do a real look through.
      assert(((!srcResult || destResult->value.isSendable() ||
               srcResult->value.isSendable()) ||
              destResult->value.getID() == srcResult->value.getID()) &&
             "srcID and dstID are different?!");
    }
  }

  /// Perform an assign for dest that is an indirect parameter. It should be a
  /// parameter of the current inst we are processing.
  template <typename SourceOperandsTy>
  void translateSILAssignIndirect(Operand *dest,
                                  SourceOperandsTy sourceOperands) {
    return translateSILMultiAssign(
        ArrayRef<SILValue>(), TinyPtrVector<Operand *>(dest), sourceOperands);
  }

  /// Perform an assign for dest that is an indirect parameter. It should be a
  /// parameter of the current inst we are processing.
  template <>
  void translateSILAssignIndirect<Operand *>(Operand *dest,
                                             Operand *srcOperand) {
    return translateSILMultiAssign(
        ArrayRef<SILValue>(), TinyPtrVector<Operand *>(dest),
        TinyPtrVector<Operand *>(srcOperand), RegionMergeReason::Assign);
  }

  /// Perform an assign for dest that is a direct parameter. It should be a
  /// parameter of the current inst we are processing.
  template <typename Collection>
  void translateSILAssignDirect(SILValue dest, Collection collection) {
    return translateSILMultiAssign(TinyPtrVector<SILValue>(dest),
                                   ArrayRef<Operand *>(), collection,
                                   RegionMergeReason::Assign);
  }

  template <>
  void translateSILAssignDirect(SILValue dest,
                                MutableArrayRef<Operand> collection) {
    auto transform = [](Operand &op) { return &op; };
    return translateSILMultiAssign(
        TinyPtrVector<SILValue>(dest), ArrayRef<Operand *>(),
        makeTransformRange(collection, transform), RegionMergeReason::Assign);
  }
  /// Perform an assign for dest that is a direct parameter. It should be a
  /// parameter of the current inst we are processing.
  template <>
  void translateSILAssignDirect<Operand *>(SILValue dest, Operand *srcOperand) {
    return translateSILAssignDirect(dest, TinyPtrVector<Operand *>(srcOperand));
  }

  /// If the passed SILValue is NonSendable, then create a fresh region for it,
  /// otherwise do nothing.
  ///
  /// By default this is initialized with disconnected isolation info unless \p
  /// isolationInfo is set.
  void translateSILAssignFresh(SILValue val) {
    return translateSILMultiAssign(TinyPtrVector<SILValue>(val),
                                   ArrayRef<Operand *>(), ArrayRef<Operand *>(),
                                   RegionMergeReason::Assign);
  }

  void translateSILAssignFresh(SILValue val, SILIsolationInfo info) {
    auto v = initializeTrackedValue(val, info);
    if (!v)
      return translateSILAssignFresh(val);

    if (!v->second)
      return translateUnknownPatternError(val);

    return translateSILAssignFresh(v->first.getRepresentative().getValue());
  }

  template <typename Collection>
  void translateSILMerge(SILValue dest, Collection srcCollection,
                         bool requireOperands, RegionMergeReason reason,
                         SILIsolationInfo resultIsolationInfoOverride = {}) {
    auto destResult =  tryToTrackValue(dest);
    if (!destResult)
      return;

    if (requireOperands) {
      builder.addRequire(*destResult);

      if (resultIsolationInfoOverride && !srcCollection.empty()) {
        using std::begin;
        builder.addActorIntroducingInst(destResult->value,
                                        *begin(srcCollection),
                                        resultIsolationInfoOverride);
      }
    }

    for (Operand *op : srcCollection) {
      // If we have a trackable src, we need to require both if asked to and
      // then merge the dest/src.
      if (auto srcResult = tryToTrackValue(op->get())) {
        if (requireOperands) {
          builder.addRequire(*srcResult);
        }

        if (srcResult->value.isNonSendable())
          builder.addMerge(destResult->value, op, reason);
      }
    }
  }

  template <>
  void
  translateSILMerge<Operand *>(SILValue dest, Operand *src,
                               bool requireOperands, RegionMergeReason reason,
                               SILIsolationInfo resultIsolationInfoOverride) {
    return translateSILMerge(dest, TinyPtrVector<Operand *>(src),
                             requireOperands, reason,
                             resultIsolationInfoOverride);
  }

  void translateSILMerge(MutableArrayRef<Operand> array, bool requireOperands,
                         RegionMergeReason reason,
                         SILIsolationInfo resultIsolationInfoOverride = {}) {
    if (array.size() < 2)
      return;

    std::optional<TrackableValueLookupResult> destResult;
    if (resultIsolationInfoOverride) {
      if (auto nonSendableValue = initializeTrackedValue(
              array.front().get(), resultIsolationInfoOverride)) {
        destResult = TrackableValueLookupResult{
            nonSendableValue->first, std::nullopt};
      }
    } else {
      destResult = tryToTrackValue(array.front().get());
    }

    if (!destResult)
      return;

    if (requireOperands) {
      builder.addRequire(*destResult);
    }

    for (Operand &op : array.drop_front()) {
      if (auto srcResult = tryToTrackValue(op.get())) {
        if (requireOperands) {
          builder.addRequire(*srcResult);
        }

        if (srcResult->value.isNonSendable())
          builder.addMerge(destResult->value, &op);
      }
    }
  }

  /// If \p dest is known to be unaliased (computed through a combination of
  /// AccessStorage's inUniquelyIdenfitied check and a custom search for
  /// captures by applications), then these can be treated as assignments of \p
  /// dest to src. If the \p dest could be aliased, then we must instead treat
  /// them as merges, to ensure any aliases of \p dest are also updated.
  void translateSILStore(Operand *dest, Operand *src,
                         SILIsolationInfo resultIsolationInfoOverride = {}) {
    SILValue destValue = dest->get();

    if (auto destResult = tryToTrackValue(destValue)) {
      // In the following situations, we can perform an assign:
      //
      // 1. A store to unaliased storage.
      // 2. A store that is to an entire value.
      //
      // DISCUSSION: If we have case 2, we need to merge the regions since we
      // are not overwriting the entire region of the value. This does mean that
      // we artificially include the previous region that was stored
      // specifically in this projection... but that is better than
      // miscompiling. For memory like this, we probably need to track it on a
      // per field basis to allow for us to assign.
      //
      // TODO: Should this change if we have a Sendable address with a
      // non-Sendable base.
      if (destResult.value().value.isNoAlias() &&
          !resultIsolationInfoOverride &&
          !isProjectedFromAggregate(destValue))
        return translateSILAssignIndirect(dest, src);

      // Stores to possibly aliased storage must be treated as merges.
      return translateSILMerge(destValue, src, /*requireOperand*/ true,
                               RegionMergeReason::Assign,
                               resultIsolationInfoOverride);
    }

    // If we reached this point, our destination is something that is Sendable
    // and is not an address that comes from a non-Sendable base... so we can
    // ignore the store part. But we still need tosee if our src (which also
    // must be Sendable) comes from a non-Sendable base. In such a case, we need
    // to require that.
    if (auto srcResult = tryToTrackValue(src->get())) {
      builder.addRequire(*srcResult);
    }
  }

  void translateSILTupleAddrConstructor(TupleAddrConstructorInst *inst) {
    SILValue dest = inst->getDest();
    if (auto nonSendableTgt = tryToTrackValue(dest)) {
      // In the following situations, we can perform an assign:
      //
      // 1. A store to unaliased storage.
      // 2. A store that is to an entire value.
      //
      // DISCUSSION: If we have case 2, we need to merge the regions since we
      // are not overwriting the entire region of the value. This does mean that
      // we artificially include the previous region that was stored
      // specifically in this projection... but that is better than
      // miscompiling. For memory like this, we probably need to track it on a
      // per field basis to allow for us to assign.
      //
      // TODO: Should this change if we have a Sendable address with a
      // non-Sendable base.
      if (nonSendableTgt.value().value.isNoAlias() &&
          !isProjectedFromAggregate(dest))
        return translateSILAssignDirect(
            dest, makeOperandRefRange(inst->getElementOperands()));

      // Stores to possibly aliased storage must be treated as merges.
      return translateSILMerge(
          dest, makeOperandRefRange(inst->getElementOperands()),
          /*requireOperands=*/true, RegionMergeReason::Assign);
    }

    // Stores to storage of non-Sendable type can be ignored.
  }

  void translateSILRequire(SILValue val) {
    if (auto lookupResult = tryToTrackValue(val)) {
      builder.addRequire(*lookupResult);
    }
  }

  /// An enum select is just a multi assign.
  void translateSILSelectEnum(SelectEnumOperation selectEnumInst) {
    SmallVector<Operand *, 8> enumOperands;
    for (unsigned i = 0; i < selectEnumInst.getNumCases(); i++)
      enumOperands.push_back(selectEnumInst.getCaseOperand(i).second);
    if (selectEnumInst.hasDefault())
      enumOperands.push_back(selectEnumInst.getDefaultResultOperand());
    return translateSILMultiAssign(
        TinyPtrVector<SILValue>(selectEnumInst->getResult(0)),
        ArrayRef<Operand *>(), enumOperands, RegionMergeReason::Assign);
  }

  void translateSILSwitchEnum(SwitchEnumInst *switchEnumInst) {
    TermArgSources argSources;

    // accumulate each switch case that branches to a basic block with an arg
    for (unsigned i = 0; i < switchEnumInst->getNumCases(); i++) {
      SILBasicBlock *dest = switchEnumInst->getCase(i).second;
      if (dest->getNumArguments() > 0) {
        assert(dest->getNumArguments() == 1 &&
               "expected at most one bb arg in dest of enum switch");
        argSources.addValues({&switchEnumInst->getOperandRef()}, dest);
      }
    }

    translateSILPhi(argSources);
  }

  // translate a SIL instruction corresponding to possible branches with args
  // to one or more basic blocks. This is the SIL equivalent of SSA Phi nodes.
  // each element of `branches` corresponds to the arguments passed to a bb,
  // and a pointer to the bb being branches to itself.
  // this is handled as assigning to each possible arg being branched to the
  // merge of all values that could be passed to it from this basic block.
  void translateSILPhi(TermArgSources &argSources,
                       SILIsolationInfo resultIsolationInfoOverride = {}) {
    argSources.argSources.setFrozen();
    for (auto pair : argSources.argSources.getRange()) {
      translateSILMultiAssign(
          TinyPtrVector<SILValue>(pair.first), ArrayRef<Operand *>(),
          pair.second, RegionMergeReason::Unknown, resultIsolationInfoOverride);
    }
  }

  /// Instructions that send all of their non-Sendable parameters
  /// unconditionally and that do not have a result.
  void translateSILSendingNoResult(MutableArrayRef<Operand> values) {
    for (auto &op : values) {
      if (auto lookupResult = tryToTrackValue(op.get())) {
        builder.addRequire(*lookupResult);
        builder.addSend(lookupResult->value, &op);
      }
    }
  }

  /// Emit an unknown pattern error.
  void translateUnknownPatternError(SILValue value) {
    builder.addUnknownPatternError(value);
  }

  void translatePredTransformingTerminator(
      SILBasicBlock *basicBlock, std::vector<PartitionOp> &foundPartitionOps) {
    // Always just use front for this purpose.
    builder.reset(&basicBlock->front());
    auto *singlePred = basicBlock->getSinglePredecessorBlock();
    if (!singlePred)
      return;

    auto *termInst =
        dyn_cast<CheckedCastBranchInst>(singlePred->getTerminator());
    if (!termInst)
      return;

    auto castValue = tryToTrackValue(termInst->getOperand());

    if (termInst->getSuccessBB() == basicBlock) {
      if (auto argValue =
              tryToTrackValue(basicBlock->getSILPhiArguments()[0])) {
        builder.addAssignFresh(argValue->value);
        if (castValue) {
          builder.addMerge(argValue->value, &termInst->getOperandRef(),
                           RegionMergeReason::Cast);
        }
      }
      return;
    }

    // Along the non-success path for simplicity today, we just assign fresh and
    // assign. TODO: We could make this lookthrough.
    if (auto argValue = tryToTrackValue(basicBlock->getSILPhiArguments()[0])) {
      builder.addAssignFresh(argValue->value);
      if (castValue) {
        builder.addAssignDirectResult(argValue->value,
                                      &termInst->getOperandRef());
      }
    }
  }

  /// Translate the instruction's in \p basicBlock to a vector of PartitionOps
  /// that define the block's dataflow.
  void translateSILBasicBlock(SILBasicBlock *basicBlock,
                              std::vector<PartitionOp> &foundPartitionOps) {
    REGIONBASEDISOLATION_LOG(
        llvm::dbgs() << SEP_STR << "Compiling basic block for function "
                     << basicBlock->getFunction()->getName() << ": ";
        basicBlock->printID(llvm::dbgs()); llvm::dbgs() << SEP_STR;
        basicBlock->print(llvm::dbgs());
        llvm::dbgs() << SEP_STR << "Results:\n";);

    // Translate each SIL instruction to the PartitionOps that it represents if
    // any.
    builder.initialize(foundPartitionOps);

    // First perform any operations that are sunk from terminators from previous
    // blocks.
    //
    // E.x.: If we cast, we want to only merge each of the SIL phi parameters
    // along their respective paths.
    translatePredTransformingTerminator(basicBlock, foundPartitionOps);

    for (auto &instruction : *basicBlock) {
      REGIONBASEDISOLATION_LOG(llvm::dbgs() << "Visiting: " << instruction);
      translateSILInstruction(&instruction);
    }
  }

#define INST(INST, PARENT) TranslationSemantics visit##INST(INST *inst);
#include "swift/SIL/SILNodes.def"

  TranslationSemantics visitProjection(SingleValueInstruction *projection);

  /// Adds requires for all sending inout parameters to make sure that they are
  /// properly updated before the end of the function.
  void addEndOfFunctionChecksForInOutSendingParameters(TermInst *inst) {
    assert(inst->isFunctionExiting() && "Must be function exiting term inst?!");
    for (auto *arg : inst->getFunction()->getArguments()) {
      auto *fArg = cast<SILFunctionArgument>(arg);
      if (fArg->getArgumentConvention().isInoutConvention() &&
          fArg->getKnownParameterInfo().hasOption(SILParameterInfo::Sending)) {
        if (auto lookupResult = tryToTrackValue(arg)) {
          builder.addInOutSendingAtFunctionExit(lookupResult->value);
        }
      }
    }
  }

  /// Top level switch that translates SIL instructions.
  void translateSILInstruction(SILInstruction *inst) {
    builder.reset(inst);
    SWIFT_DEFER { REGIONBASEDISOLATION_LOG(builder.print(llvm::dbgs())); };

    auto computeOpKind = [&]() -> TranslationSemantics {
      switch (inst->getKind()) {
#define INST(ID, PARENT)                                                       \
  case SILInstructionKind::ID:                                                 \
    return visit##ID(cast<ID>(inst));
#include "swift/SIL/SILNodes.def"
      }
      llvm_unreachable("covered switch");
    };

    auto kind = computeOpKind();
    REGIONBASEDISOLATION_LOG(llvm::dbgs() << "    Semantics: " << kind << '\n');
    switch (kind) {
    case TranslationSemantics::Ignored:
      return;

    case TranslationSemantics::AssignFresh:
      for (auto result : inst->getResults())
        translateSILAssignFresh(result);
      return;

    case TranslationSemantics::AssignDirect:
      return translateSILMultiAssign(
          inst->getResults(), ArrayRef<Operand *>(),
          makeOperandRefRange(inst->getAllOperands()),
          RegionMergeReason::Assign,
          SILIsolationInfo::getConformanceIsolation(inst));

    case TranslationSemantics::Require:
      for (auto op : inst->getOperandValues())
        translateSILRequire(op);
      return;

    case TranslationSemantics::LookThrough:
      assert(inst->getNumRealOperands() == 1 || isa<BorrowedFromInst>(inst));
      assert((isStaticallyLookThroughInst(inst) ||
              isLookThroughIfOperandAndResultNonSendable(inst)) &&
             "Out of sync... should return true for one of these categories!");
      return translateSILLookThrough(inst->getResults(), inst->getOperand(0));

    case TranslationSemantics::Store:
      return translateSILStore(
          &inst->getAllOperands()[CopyLikeInstruction::Dest],
          &inst->getAllOperands()[CopyLikeInstruction::Src],
          SILIsolationInfo::getConformanceIsolation(inst));

    case TranslationSemantics::Special:
      return;

    case TranslationSemantics::Apply:
      return translateSILApply(inst);

    case TranslationSemantics::TerminatorPhi: {
      TermArgSources sources;
      sources.init(inst);
      return translateSILPhi(
          sources, SILIsolationInfo::getConformanceIsolation(inst));
    }

    case TranslationSemantics::Asserting:
      llvm::errs() << "BannedInst: " << *inst;
      llvm::report_fatal_error("send-non-sendable: Found banned instruction?!");
      return;

    case TranslationSemantics::AssertingIfNonSendable:
      // Do not error if all of our operands are sendable.
      if (llvm::none_of(inst->getOperandValues(), [&](SILValue value) {
            return ::SILIsolationInfo::isNonSendable(value);
          }))
        return;
      llvm::errs() << "BadInst: " << *inst;
      llvm::report_fatal_error(
          "send-non-sendable: Found instruction that is not allowed to "
          "have non-Sendable parameters with such parameters?!");
      return;
    case TranslationSemantics::SendingNoResult:
      return translateSILSendingNoResult(inst->getAllOperands());
    }
    llvm_unreachable("Covered switch isn't covered?!");
  }
};

} // namespace regionanalysisimpl
} // namespace swift

void regionanalysisimpl::getPartitionOpsForInstruction(
    PartitionOpTranslator *translator, SILInstruction *inst,
    std::vector<PartitionOp> &foundPartitionOps) {
  translator->builder.initialize(foundPartitionOps);
  translator->translateSILInstruction(inst);
}

void regionanalysisimpl::getPartitionOpsForBlock(
    PartitionOpTranslator *translator, SILBasicBlock *block,
    std::vector<PartitionOp> &foundPartitionOps) {
  translator->builder.initialize(foundPartitionOps);
  translator->translateSILBasicBlock(block, foundPartitionOps);
}

Element PartitionOpBuilder::lookupValueID(SILValue value) {
  return translator->lookupValueID(value);
}

Element PartitionOpBuilder::getEltForOverwrittenMemoryLocation(
    Operand *overwrittingUse) {
  return translator->getValueMap()
      .getRepresentativeValueForValueFromOverwrittenMemory(overwrittingUse)
      .getID();
}

Element PartitionOpBuilder::getActorIntroducingRepresentative(
    SILIsolationInfo actorIsolation) {
  return translator
      ->getActorIntroducingRepresentative(currentInst, actorIsolation)
      .getID();
}

bool PartitionOpBuilder::valueHasID(SILValue value, bool dumpIfHasNoID) {
  auto v = translator->valueMap.getTrackableValue(value);
  if (auto m = v.value.getRepresentative().maybeGetValue())
    return translator->valueHasID(m, dumpIfHasNoID);
  return true;
}

void PartitionOpBuilder::print(llvm::raw_ostream &os) const {
#ifndef NDEBUG
  // If we do not have anything to dump, just return.
  auto ops = getPartitionOpsForCurrentInst();
  if (ops.empty())
    return;

  // First line.
  llvm::dbgs() << " ┌─┬─╼";
  currentInst->print(llvm::dbgs());

  // Second line.
  llvm::dbgs() << " │ └─╼  ";
  currentInst->getLoc().getSourceLoc().printLineAndColumn(
      llvm::dbgs(), currentInst->getFunction()->getASTContext().SourceMgr);

  // First op on its own line.
  llvm::dbgs() << "\n ├─────╼ ";
  ops.front().print(llvm::dbgs());

  // Rest of ops each on their own line.
  for (const PartitionOp &op : ops.drop_front()) {
    llvm::dbgs() << " │    └╼ ";
    op.print(llvm::dbgs());
  }

  // Now print out a translation from region to equivalence class value.
  llvm::dbgs() << " └─────╼ Used Values\n";
  llvm::SmallVector<Element, 8> opsToPrint;
  SWIFT_DEFER { opsToPrint.clear(); };
  for (const PartitionOp &op : ops) {
    // Now dump our the root value we map.
    op.getOpArgs(opsToPrint);
  }
  sortUnique(opsToPrint);
  for (Element opArg : opsToPrint) {
    llvm::dbgs() << "          └╼ ";
    auto trackableValue = translator->getValueForId(opArg);
    assert(trackableValue);
    llvm::dbgs() << "State: %%" << opArg << ". ";
    trackableValue->getValueState().print(getFunction(), llvm::dbgs());
    llvm::dbgs() << "\n             Rep Value: "
                 << trackableValue->getRepresentative();
    if (auto value = trackableValue->getRepresentative().maybeGetValue()) {
      llvm::dbgs() << "             Type: " << value->getType() << '\n';
    }
  }
#endif
}

void PartitionOpBuilder::addUndoSendByOperands(ArrayRef<Operand *> sendingOps,
                                               SILInstruction *unsendingInst) {
  SmallVector<Operand *, 4> sortedOps(sendingOps);
  sortUnique(sortedOps);
  currentInstPartitionOps->emplace_back(PartitionOp::UndoSendByOperands(
      translator->getOperandSetFactory().get(sortedOps), unsendingInst));
}

void PartitionOpBuilder::addRequire(TrackableValue value,
                                    PartitionOp::Options options) {
  if (value.isSendable())
    return;
  auto silValue = value.getRepresentative().getValue();
  assert(valueHasID(silValue, /*dumpIfHasNoID=*/true) &&
         "required value should already have been encountered");

  currentInstPartitionOps->emplace_back(
      PartitionOp::Require(lookupValueID(silValue), currentInst, options));
}

void PartitionOpBuilder::addRequire(TrackableValueLookupResult value) {
  // Call addRequire which will short curcuit if we have a sendable value.
  addRequire(value.value);

  if (value.value.isSendable()) {
    auto options = PartitionOp::Options();
    if (value.base && value.base->isNonSendable()) {
      // Check if our base was captured by a closure. In such a case, we need to
      // treat this as a use of the base.
      auto rep = value.base->getRepresentative().getValue();
      if (auto boxType = rep->getType().getAs<SILBoxType>()) {
        // If we are not mutable, we are always safe to access the Sendable
        // value. The reason why is that we will have copied the non-Sendable
        // segment by value at +1 when we send it implying that we will
        if (!boxType->getLayout()->isMutable())
          return;

        options |= PartitionOp::Flag::RequireOfMutableBaseOfSendableValue;
      } else if (auto *asi = dyn_cast<AllocStackInst>(rep)) {
        if (asi->isLet())
          return;

        options |= PartitionOp::Flag::RequireOfMutableBaseOfSendableValue;
      }

      addRequire(value.base, options);
    }
  }
}

//===----------------------------------------------------------------------===//
//                 MARK: Translator - Instruction To Op Kind
//===----------------------------------------------------------------------===//

#ifdef CONSTANT_TRANSLATION
#error "CONSTANT_TRANSLATION already defined?!"
#endif

#define CONSTANT_TRANSLATION(INST, Kind)                                       \
  TranslationSemantics PartitionOpTranslator::visit##INST(INST *inst) {        \
    assert((TranslationSemantics::Kind != TranslationSemantics::LookThrough || \
            isStaticallyLookThroughInst(inst)) &&                              \
           "Out of sync?!");                                                   \
    assert((TranslationSemantics::Kind == TranslationSemantics::LookThrough || \
            !isStaticallyLookThroughInst(inst)) &&                             \
           "Out of sync?!");                                                   \
    return TranslationSemantics::Kind;                                         \
  }

//===---
// Assign Fresh
//

CONSTANT_TRANSLATION(AllocBoxInst, AssignFresh)
CONSTANT_TRANSLATION(AllocPackInst, AssignFresh)
CONSTANT_TRANSLATION(AllocRefDynamicInst, AssignFresh)
CONSTANT_TRANSLATION(AllocRefInst, AssignFresh)
CONSTANT_TRANSLATION(KeyPathInst, AssignFresh)
CONSTANT_TRANSLATION(FunctionRefInst, AssignFresh)
CONSTANT_TRANSLATION(DynamicFunctionRefInst, AssignFresh)
CONSTANT_TRANSLATION(PreviousDynamicFunctionRefInst, AssignFresh)
CONSTANT_TRANSLATION(GlobalAddrInst, AssignFresh)
CONSTANT_TRANSLATION(GlobalValueInst, AssignFresh)
CONSTANT_TRANSLATION(HasSymbolInst, AssignFresh)
CONSTANT_TRANSLATION(ObjCProtocolInst, AssignFresh)
CONSTANT_TRANSLATION(WitnessMethodInst, AssignFresh)
// TODO: These should always be sendable.
CONSTANT_TRANSLATION(IntegerLiteralInst, AssignFresh)
CONSTANT_TRANSLATION(FloatLiteralInst, AssignFresh)
CONSTANT_TRANSLATION(StringLiteralInst, AssignFresh)
// Metatypes are often, but not always, Sendable, but AnyObject isn't
CONSTANT_TRANSLATION(ObjCMetatypeToObjectInst, AssignDirect)
CONSTANT_TRANSLATION(ObjCExistentialMetatypeToObjectInst, AssignDirect)
CONSTANT_TRANSLATION(MetatypeInst, AssignFresh)

//===---
// AssignDirect
//

// These are instructions that we treat as true assigns since we want to
// error semantically upon them if there is a use of one of these. For
// example, a cast would be inappropriate here. This is implemented by
// propagating the operand's region into the result's region and by
// requiring all operands.
CONSTANT_TRANSLATION(LoadWeakInst, AssignDirect)
CONSTANT_TRANSLATION(StrongCopyUnownedValueInst, AssignDirect)
CONSTANT_TRANSLATION(ClassMethodInst, AssignDirect)
CONSTANT_TRANSLATION(ObjCMethodInst, AssignDirect)
CONSTANT_TRANSLATION(COMMethodInst, AssignDirect)
CONSTANT_TRANSLATION(SuperMethodInst, AssignDirect)
CONSTANT_TRANSLATION(ObjCSuperMethodInst, AssignDirect)
CONSTANT_TRANSLATION(LoadUnownedInst, AssignDirect)

// These instructions are in between look through and a true assign. We should
// probably eventually treat them as look through but we haven't done the work
// yet of validating that everything fits together in terms of
// getUnderlyingTrackedObject.
CONSTANT_TRANSLATION(AddressToPointerInst, AssignDirect)
CONSTANT_TRANSLATION(BaseAddrForOffsetInst, AssignDirect)
CONSTANT_TRANSLATION(ThunkInst, AssignDirect)
CONSTANT_TRANSLATION(CopyBlockInst, AssignDirect)
CONSTANT_TRANSLATION(CopyBlockWithoutEscapingInst, AssignDirect)
CONSTANT_TRANSLATION(IndexAddrInst, AssignDirect)
CONSTANT_TRANSLATION(InitBlockStorageHeaderInst, AssignDirect)
CONSTANT_TRANSLATION(OpenExistentialBoxInst, AssignDirect)
CONSTANT_TRANSLATION(OpenExistentialRefInst, AssignDirect)
CONSTANT_TRANSLATION(OpenCOMExistentialInst, AssignDirect)
CONSTANT_TRANSLATION(TailAddrInst, AssignDirect)
CONSTANT_TRANSLATION(ThickToObjCMetatypeInst, AssignDirect)
CONSTANT_TRANSLATION(ThinToThickFunctionInst, AssignDirect)
CONSTANT_TRANSLATION(UncheckedAddrCastInst, AssignDirect)
CONSTANT_TRANSLATION(UncheckedOwnershipConversionInst, AssignDirect)
CONSTANT_TRANSLATION(IndexRawPointerInst, AssignDirect)
CONSTANT_TRANSLATION(MarkDependenceAddrInst, AssignDirect)
CONSTANT_TRANSLATION(ImplicitActorToOpaqueIsolationCastInst, AssignDirect)

CONSTANT_TRANSLATION(InitExistentialMetatypeInst, AssignDirect)
CONSTANT_TRANSLATION(OpenExistentialMetatypeInst, AssignDirect)
CONSTANT_TRANSLATION(ObjCToThickMetatypeInst, AssignDirect)
CONSTANT_TRANSLATION(ValueMetatypeInst, AssignDirect)
CONSTANT_TRANSLATION(ExistentialMetatypeInst, AssignDirect)

// These are used by SIL to aggregate values together in a gep like way. We
// want to look at uses of structs, not the struct uses itself. So just
// propagate.
CONSTANT_TRANSLATION(ObjectInst, AssignDirect)
CONSTANT_TRANSLATION(StructInst, AssignDirect)
CONSTANT_TRANSLATION(TupleInst, AssignDirect)
CONSTANT_TRANSLATION(SelectEnumAddrInst, AssignDirect)
CONSTANT_TRANSLATION(SelectEnumInst, AssignDirect)

//===---
// Look Through
//

// Instructions that getUnderlyingTrackedValue is guaranteed to look through
// and whose operand and result are guaranteed to be mapped to the same
// underlying region.
CONSTANT_TRANSLATION(BeginAccessInst, LookThrough)
CONSTANT_TRANSLATION(BorrowedFromInst, LookThrough)
CONSTANT_TRANSLATION(BridgeObjectToRefInst, LookThrough)
CONSTANT_TRANSLATION(CopyValueInst, LookThrough)
CONSTANT_TRANSLATION(ExplicitCopyValueInst, LookThrough)
CONSTANT_TRANSLATION(EndCOWMutationInst, LookThrough)
CONSTANT_TRANSLATION(EndCOWMutationAddrInst, Ignored)
CONSTANT_TRANSLATION(EndFormalScopeInst, Ignored)
CONSTANT_TRANSLATION(ProjectBoxInst, LookThrough)
CONSTANT_TRANSLATION(EndInitLetRefInst, LookThrough)
CONSTANT_TRANSLATION(InitEnumDataAddrInst, LookThrough)
CONSTANT_TRANSLATION(OpenExistentialAddrInst, LookThrough)
CONSTANT_TRANSLATION(UncheckedRefCastInst, LookThrough)
CONSTANT_TRANSLATION(UpcastInst, LookThrough)
CONSTANT_TRANSLATION(ValueToAddressInst, LookThrough)
CONSTANT_TRANSLATION(MarkUnresolvedNonCopyableValueInst, LookThrough)
CONSTANT_TRANSLATION(MarkUnresolvedReferenceBindingInst, LookThrough)
CONSTANT_TRANSLATION(CopyableToMoveOnlyWrapperValueInst, LookThrough)
CONSTANT_TRANSLATION(MoveOnlyWrapperToCopyableValueInst, LookThrough)
CONSTANT_TRANSLATION(MoveOnlyWrapperToCopyableBoxInst, LookThrough)
CONSTANT_TRANSLATION(MoveOnlyWrapperToCopyableAddrInst, LookThrough)
CONSTANT_TRANSLATION(CopyableToMoveOnlyWrapperAddrInst, LookThrough)
CONSTANT_TRANSLATION(MarkUninitializedInst, LookThrough)
CONSTANT_TRANSLATION(UncheckedOwnershipInst, LookThrough)
// We identify destructured results with their operand's region.
CONSTANT_TRANSLATION(DestructureTupleInst, LookThrough)
CONSTANT_TRANSLATION(DestructureStructInst, LookThrough)
CONSTANT_TRANSLATION(ProjectBlockStorageInst, LookThrough)
CONSTANT_TRANSLATION(RefToUnownedInst, LookThrough)
CONSTANT_TRANSLATION(UnownedToRefInst, LookThrough)
CONSTANT_TRANSLATION(UnownedCopyValueInst, LookThrough)
CONSTANT_TRANSLATION(DropDeinitInst, LookThrough)
CONSTANT_TRANSLATION(ValueToBridgeObjectInst, LookThrough)
CONSTANT_TRANSLATION(BeginCOWMutationInst, LookThrough)
CONSTANT_TRANSLATION(OpenExistentialValueInst, LookThrough)
CONSTANT_TRANSLATION(WeakCopyValueInst, LookThrough)
CONSTANT_TRANSLATION(StrongCopyWeakValueInst, LookThrough)
CONSTANT_TRANSLATION(StrongCopyUnmanagedValueInst, LookThrough)
CONSTANT_TRANSLATION(RefToUnmanagedInst, LookThrough)
CONSTANT_TRANSLATION(UnmanagedToRefInst, LookThrough)
CONSTANT_TRANSLATION(UncheckedEnumDataInst, LookThrough)
CONSTANT_TRANSLATION(VectorBaseAddrInst, LookThrough)
CONSTANT_TRANSLATION(MakeBorrowInst, LookThrough)
CONSTANT_TRANSLATION(DereferenceBorrowInst, LookThrough)
CONSTANT_TRANSLATION(MakeAddrBorrowInst, LookThrough)
CONSTANT_TRANSLATION(DereferenceAddrBorrowInst, LookThrough)
CONSTANT_TRANSLATION(DereferenceBorrowAddrInst, LookThrough)

//===---
// Store
//

// These are treated as stores - meaning that they could write values into
// memory. The behavior of this depends on whether the tgt addr is aliased,
// but conservative behavior is to treat these as merges of the regions of
// the src value and tgt addr
CONSTANT_TRANSLATION(CopyAddrInst, Store)
CONSTANT_TRANSLATION(ExplicitCopyAddrInst, Store)
// `assign` is ordinarily lowered away by DI before this pass but
// non-escaping noncopyable closure and `async let` bodies require analysis
// (when a noncopyable closure is formed or called, and at the `await` for
// `async let`) to determine which captures are sent and that can happen
// before DI run on the closure and so `assign` has to be treated as a
// `store`.
CONSTANT_TRANSLATION(AssignInst, Store)
CONSTANT_TRANSLATION(StoreInst, Store)
CONSTANT_TRANSLATION(StoreWeakInst, Store)
CONSTANT_TRANSLATION(MarkUnresolvedMoveAddrInst, Store)
CONSTANT_TRANSLATION(UncheckedRefCastAddrInst, Store)
CONSTANT_TRANSLATION(UnconditionalCheckedCastAddrInst, Store)
CONSTANT_TRANSLATION(StoreUnownedInst, Store)
CONSTANT_TRANSLATION(InitBorrowAddrInst, Store)

//===---
// Ignored
//

// These instructions are ignored because they cannot affect the region that a
// value is within or because even though they are technically a use we would
// rather emit an error on a better instruction.
CONSTANT_TRANSLATION(AllocGlobalInst, Ignored)
CONSTANT_TRANSLATION(AutoreleaseValueInst, Ignored)
CONSTANT_TRANSLATION(DeallocBoxInst, Ignored)
CONSTANT_TRANSLATION(DeallocPartialRefInst, Ignored)
CONSTANT_TRANSLATION(DeallocRefInst, Ignored)
CONSTANT_TRANSLATION(DeallocStackInst, Ignored)
CONSTANT_TRANSLATION(DeallocStackRefInst, Ignored)
CONSTANT_TRANSLATION(DebugValueInst, Ignored)
CONSTANT_TRANSLATION(DeinitExistentialAddrInst, Ignored)
CONSTANT_TRANSLATION(DeinitExistentialValueInst, Ignored)
CONSTANT_TRANSLATION(DestroyAddrInst, Ignored)
CONSTANT_TRANSLATION(DestroyValueInst, Ignored)
CONSTANT_TRANSLATION(EndAccessInst, Ignored)
CONSTANT_TRANSLATION(EndBorrowInst, Ignored)
CONSTANT_TRANSLATION(EndLifetimeInst, Ignored)
CONSTANT_TRANSLATION(ExtendLifetimeInst, Ignored)
CONSTANT_TRANSLATION(DiagnoseInst, Ignored)
CONSTANT_TRANSLATION(EndUnpairedAccessInst, Ignored)
CONSTANT_TRANSLATION(HopToExecutorInst, Ignored)
CONSTANT_TRANSLATION(InjectEnumAddrInst, Ignored)
CONSTANT_TRANSLATION(DestroyNotEscapedClosureInst, Ignored)
CONSTANT_TRANSLATION(AbortApplyInst, Ignored)
CONSTANT_TRANSLATION(DebugStepInst, Ignored)
CONSTANT_TRANSLATION(IncrementProfilerCounterInst, Ignored)
CONSTANT_TRANSLATION(SpecifyTestInst, Ignored)
CONSTANT_TRANSLATION(TypeValueInst, Ignored)
CONSTANT_TRANSLATION(IgnoredUseInst, Ignored)

//===---
// Require
//

// Instructions that only require that the region of the value be live:
CONSTANT_TRANSLATION(FixLifetimeInst, Require)
CONSTANT_TRANSLATION(ClassifyBridgeObjectInst, Require)
CONSTANT_TRANSLATION(BridgeObjectToWordInst, Require)
CONSTANT_TRANSLATION(IsUniqueInst, Require)
CONSTANT_TRANSLATION(MarkFunctionEscapeInst, Require)
CONSTANT_TRANSLATION(UnmanagedRetainValueInst, Require)
CONSTANT_TRANSLATION(UnmanagedReleaseValueInst, Require)
CONSTANT_TRANSLATION(UnmanagedAutoreleaseValueInst, Require)
CONSTANT_TRANSLATION(RebindMemoryInst, Require)
CONSTANT_TRANSLATION(BindMemoryInst, Require)
CONSTANT_TRANSLATION(BeginUnpairedAccessInst, Require)
// These can take a parameter. If it is non-Sendable, use a require.
CONSTANT_TRANSLATION(GetAsyncContinuationAddrInst, Require)

//===---
// Terminators
//

// Ignored terminators.
CONSTANT_TRANSLATION(CondFailInst, Ignored)
// Switch value inst is ignored since we only switch over integers and
// function_ref/class_method which are considered sendable.
CONSTANT_TRANSLATION(SwitchValueInst, Ignored)
CONSTANT_TRANSLATION(UnreachableInst, Ignored)

// Terminators that only need require.
CONSTANT_TRANSLATION(SwitchEnumAddrInst, Require)
CONSTANT_TRANSLATION(YieldInst, Require)

// Terminators that act as phis.
CONSTANT_TRANSLATION(BranchInst, TerminatorPhi)
CONSTANT_TRANSLATION(CondBranchInst, TerminatorPhi)
CONSTANT_TRANSLATION(DynamicMethodBranchInst, TerminatorPhi)

// Function exiting terminators.
//
// We handle these especially since we want to make sure that inout parameters
// that are sent are forced to be reinitialized.
//
// There is an assert in TermInst::isFunctionExiting that makes sure we do this
// correctly.
//
// NOTE: We purposely do not require reinitialization along paths that end in
// unreachable.
#ifdef FUNCTION_EXITING_TERMINATOR_TRANSLATION
#error "FUNCTION_EXITING_TERMINATOR_TRANSLATION already defined?!"
#endif

#define FUNCTION_EXITING_TERMINATOR_CONSTANT(INST, Kind)                       \
  TranslationSemantics PartitionOpTranslator::visit##INST(INST *inst) {        \
    assert(inst->isFunctionExiting() && "Must be function exiting?!");         \
    addEndOfFunctionChecksForInOutSendingParameters(inst);                     \
    return TranslationSemantics::Kind;                                         \
  }

FUNCTION_EXITING_TERMINATOR_CONSTANT(UnwindInst, Ignored)
FUNCTION_EXITING_TERMINATOR_CONSTANT(ThrowAddrInst, Ignored)
FUNCTION_EXITING_TERMINATOR_CONSTANT(ThrowInst, Require)

#undef FUNCTION_EXITING_TERMINATOR_CONSTANT

// Today, await_async_continuation just takes Sendable values
// (UnsafeContinuation and UnsafeThrowingContinuation).
CONSTANT_TRANSLATION(AwaitAsyncContinuationInst, AssertingIfNonSendable)
CONSTANT_TRANSLATION(GetAsyncContinuationInst, AssertingIfNonSendable)
CONSTANT_TRANSLATION(ExtractExecutorInst, AssertingIfNonSendable)
CONSTANT_TRANSLATION(FunctionExtractIsolationInst, Require)

//===---
// Existential Box
//

// NOTE: Today these can only be used with Errors. Since Error is a sub-protocol
// of Sendable, we actually do not have any way to truly test them. These are
// just hypothetical assignments so we are complete.
CONSTANT_TRANSLATION(AllocExistentialBoxInst, AssignFresh)
CONSTANT_TRANSLATION(ProjectExistentialBoxInst, AssignDirect)
CONSTANT_TRANSLATION(OpenExistentialBoxValueInst, AssignDirect)
CONSTANT_TRANSLATION(DeallocExistentialBoxInst, Ignored)

//===---
// Differentiable
//

CONSTANT_TRANSLATION(DifferentiabilityWitnessFunctionInst, AssignFresh)
CONSTANT_TRANSLATION(DifferentiableFunctionExtractInst, LookThrough)
CONSTANT_TRANSLATION(LinearFunctionExtractInst, LookThrough)
CONSTANT_TRANSLATION(LinearFunctionInst, AssignDirect)
CONSTANT_TRANSLATION(DifferentiableFunctionInst, AssignDirect)

//===---
// Packs
//

CONSTANT_TRANSLATION(DeallocPackInst, Ignored)
CONSTANT_TRANSLATION(DynamicPackIndexInst, Ignored)
CONSTANT_TRANSLATION(OpenPackElementInst, Ignored)
CONSTANT_TRANSLATION(PackLengthInst, Ignored)
CONSTANT_TRANSLATION(PackPackIndexInst, Ignored)
CONSTANT_TRANSLATION(ScalarPackIndexInst, Ignored)

//===---
// Apply
//

CONSTANT_TRANSLATION(ApplyInst, Apply)
CONSTANT_TRANSLATION(BeginApplyInst, Apply)
CONSTANT_TRANSLATION(BuiltinInst, Apply)
CONSTANT_TRANSLATION(TryApplyInst, Apply)
CONSTANT_TRANSLATION(EndApplyInst, Apply)
CONSTANT_TRANSLATION(TryBeginApplyInst, Apply)

//===---
// Asserting
//

// Non-OSSA instructions that we should never see since we bail on non-OSSA
// functions early.
CONSTANT_TRANSLATION(ReleaseValueAddrInst, Asserting)
CONSTANT_TRANSLATION(ReleaseValueInst, Asserting)
CONSTANT_TRANSLATION(RetainValueAddrInst, Asserting)
CONSTANT_TRANSLATION(RetainValueInst, Asserting)
CONSTANT_TRANSLATION(StrongReleaseInst, Asserting)
CONSTANT_TRANSLATION(StrongRetainInst, Asserting)
CONSTANT_TRANSLATION(StrongRetainUnownedInst, Asserting)
CONSTANT_TRANSLATION(UnownedReleaseInst, Asserting)
CONSTANT_TRANSLATION(UnownedRetainInst, Asserting)

// Instructions only valid in lowered SIL. Please only add instructions here
// after adding an assert into the SILVerifier that this property is true.
CONSTANT_TRANSLATION(AllocPackMetadataInst, Asserting)
CONSTANT_TRANSLATION(DeallocPackMetadataInst, Asserting)

// This should be removed by DI which runs before us in the pass pipeline.
CONSTANT_TRANSLATION(AssignOrInitInst, Asserting)

// We should never hit this since it can only appear as a final instruction in a
// global variable static initializer list.
CONSTANT_TRANSLATION(VectorInst, Asserting)

#undef CONSTANT_TRANSLATION

#define IGNORE_IF_SENDABLE_RESULT_ASSIGN_OTHERWISE(INST)                       \
  TranslationSemantics PartitionOpTranslator::visit##INST(INST *inst) {        \
    return TranslationSemantics::AssignDirect;                                 \
  }

IGNORE_IF_SENDABLE_RESULT_ASSIGN_OTHERWISE(TupleExtractInst)
IGNORE_IF_SENDABLE_RESULT_ASSIGN_OTHERWISE(StructExtractInst)

#undef IGNORE_IF_SENDABLE_RESULT_ASSIGN_OTHERWISE

#ifdef LOOKTHROUGH_IF_NONSENDABLE_RESULT_AND_OPERAND
#error "LOOKTHROUGH_IF_NONSENDABLE_RESULT_AND_OPERAND already defined"
#endif

#define LOOKTHROUGH_IF_NONSENDABLE_RESULT_AND_OPERAND(INST)                    \
                                                                               \
  TranslationSemantics PartitionOpTranslator::visit##INST(INST *cast) {        \
    assert(isLookThroughIfOperandAndResultNonSendable(cast) && "Out of sync"); \
    bool isOperandNonSendable =                                                \
        SILIsolationInfo::isNonSendable(cast->getOperand());                   \
    bool isResultNonSendable = SILIsolationInfo::isNonSendable(cast);          \
                                                                               \
    if (isOperandNonSendable) {                                                \
      if (isResultNonSendable) {                                               \
        return TranslationSemantics::LookThrough;                              \
      }                                                                        \
                                                                               \
      return TranslationSemantics::Require;                                    \
    }                                                                          \
                                                                               \
    /* We always use assign fresh here regardless of whether or not a */       \
    /* type is sendable.                                              */       \
    /*                                                                */       \
    /* DISCUSSION: Since the typechecker is lazy, if there is a bug   */       \
    /* that causes us to not look up enough type information it is    */       \
    /* possible for a type to move from being Sendable to being       */       \
    /* non-Sendable. For example, we could call isNonSendableType and */       \
    /* get that the type is non-Sendable, but as a result of calling  */       \
    /* that API, the type checker could get more information that the */       \
    /* next time we call isNonSendableType, we will get that the type */       \
    /* is non-Sendable.                                               */       \
    return TranslationSemantics::AssignFresh;                                  \
  }

LOOKTHROUGH_IF_NONSENDABLE_RESULT_AND_OPERAND(UncheckedTrivialBitCastInst)
LOOKTHROUGH_IF_NONSENDABLE_RESULT_AND_OPERAND(UncheckedBitwiseCastInst)
LOOKTHROUGH_IF_NONSENDABLE_RESULT_AND_OPERAND(UncheckedValueCastInst)
LOOKTHROUGH_IF_NONSENDABLE_RESULT_AND_OPERAND(ConvertEscapeToNoEscapeInst)
LOOKTHROUGH_IF_NONSENDABLE_RESULT_AND_OPERAND(ConvertFunctionInst)

#undef LOOKTHROUGH_IF_NONSENDABLE_RESULT_AND_OPERAND

//===---
// Structured Projections
//

TranslationSemantics
PartitionOpTranslator::visitProjection(SingleValueInstruction *proj) {
  assert(proj->getNumOperands() == 1);
  bool isOperandNonSendable =
      SILIsolationInfo::isNonSendable(proj->getOperand(0));
  bool isResultNonSendable = SILIsolationInfo::isNonSendable(proj);

  // If our operand is non-Sendable...
  if (isOperandNonSendable) {
    // And our result is non-Sendable... we are just lookthrough.
    if (isResultNonSendable) {
      return TranslationSemantics::LookThrough;
    }

    // If our result is Sendable, we know that we can ignore this extraction as
    // long as we can prove that the field containing the Sendable value in the
    // non-Sendable parent type can never be written to. If it can never be
    // written to, then it can never be written to concurrently meaning that we
    // can avoid needing to require our operand and can just ignore this use. If
    // the field could be written to, then we need to require the operand to
    // make sure we have not escaped into another isolation domain.
    AddressBaseComputingVisitor visitor;
    (void)visitor.compute(proj);
    if (visitor.immutablePrefixProjectionPathState ==
        AddressBaseComputingVisitor::ImmutablePrefixProjectionPathState::
            KnownImmutable)
      return TranslationSemantics::Ignored;

    // Otherwise, we need to conservatively assume that our operand /could/ be
    // written to concurrently so we need to perform a sendable mutable base
    // require. This is different from a normal require since passing ::Require
    // would normally just require the non-Sendable operand. We want to actually
    // require our Sendable result so that when we require, we require of
    // mutable base of sendable value instead.
    translateSILRequire(proj);
    return TranslationSemantics::Special;
  }

  // We always use assign fresh here regardless of whether or not a
  // type is sendable.
  //
  // DISCUSSION: Since the typechecker is lazy, if there is a bug
  // that causes us to not look up enough type information it is
  // possible for a type to move from being Sendable to being
  // non-Sendable. For example, we could call isNonSendableType and
  // get that the type is non-Sendable, but as a result of calling
  // that API, the type checker could get more information that the
  // next time we call isNonSendableType, we will get that the type
  // is non-Sendable.
  return TranslationSemantics::AssignFresh;
}

#ifdef EMIT_PROJECTION
#error "EMIT_PROJECTION already defined"
#endif

#define EMIT_PROJECTION(INST)                                                  \
  TranslationSemantics PartitionOpTranslator::visit##INST(INST *proj) {        \
    return visitProjection(proj);                                              \
  }

EMIT_PROJECTION(StructElementAddrInst)
EMIT_PROJECTION(TupleElementAddrInst)
EMIT_PROJECTION(UncheckedTakeEnumDataAddrInst)
EMIT_PROJECTION(UncheckedInPlaceEnumDataAddrInst)

#undef EMIT_PROJECTION

TranslationSemantics
PartitionOpTranslator::visitUncheckedBorrowEnumDataAddrInst(
    UncheckedBorrowEnumDataAddrInst *proj) {
  // The scratch operand is reachable only through the result.
  // That's why we only check the enum operand.
  SILValue enumAddr = proj->getEnum();

  // If the payload is Sendable but the enum is not, require the enum.
  if (SILIsolationInfo::isNonSendable(enumAddr) &&
      !SILIsolationInfo::isNonSendable(proj)) {
    translateSILRequire(proj);
    return TranslationSemantics::Special;
  }

  // Otherwise, look through to the enum. If the enum is Sendable, the payload
  // gets a fresh region.
  translateSILLookThrough(SILValue(proj), enumAddr);
  return TranslationSemantics::Special;
}

//===---
// Custom Handling
//

TranslationSemantics
PartitionOpTranslator::visitStoreBorrowInst(StoreBorrowInst *sbi) {
  // A store_borrow is an interesting instruction since we are essentially
  // temporarily binding an object value to an address... so really any uses of
  // the address, we want to consider to be uses of the parent object. So we
  // basically put source/dest into the same region, but do not consider the
  // store_borrow itself to be a require use. This prevents the store_borrow
  // from causing incorrect diagnostics.
  SILValue destValue = sbi->getDest();

  auto nonSendableDest = tryToTrackValue(destValue);
  if (!nonSendableDest || nonSendableDest->value.isSendable())
    return TranslationSemantics::Ignored;

  // In the following situations, we can perform an assign:
  //
  // 1. A store to unaliased storage.
  // 2. A store that is to an entire value.
  //
  // DISCUSSION: If we have case 2, we need to merge the regions since we
  // are not overwriting the entire region of the value. This does mean that
  // we artificially include the previous region that was stored
  // specifically in this projection... but that is better than
  // miscompiling. For memory like this, we probably need to track it on a
  // per field basis to allow for us to assign.
  if (nonSendableDest.value().value.isNoAlias() &&
      !isProjectedFromAggregate(destValue)) {
    translateSILMultiAssign(sbi->getResults(), ArrayRef<Operand *>(),
                            makeOperandRefRange(sbi->getAllOperands()),
                            RegionMergeReason::Assign, SILIsolationInfo(),
                            false /*require src*/);
  } else {
    // Stores to possibly aliased storage must be treated as merges.
    translateSILMerge(destValue, &sbi->getAllOperands()[StoreBorrowInst::Src],
                      false /*require src*/, RegionMergeReason::Assign);
  }

  return TranslationSemantics::Special;
}

TranslationSemantics
PartitionOpTranslator::visitAllocStackInst(AllocStackInst *asi) {
  // Before we do anything, see if asi is Sendable or if it is non-Sendable,
  // that it is from a var decl. In both cases, we can just return assign fresh
  // and exit early.
  if (!SILIsolationInfo::isNonSendable(asi) || asi->isFromVarDecl())
    return TranslationSemantics::AssignFresh;

  // Ok at this point we know that our value is a non-Sendable temporary.
  auto isolationInfo = SILIsolationInfo::get(asi);
  if (!bool(isolationInfo) || isolationInfo.isDisconnected()) {
    return TranslationSemantics::AssignFresh;
  }

  // Ok, we can handle this and have a valid isolation. Initialize the value.
  auto v = initializeTrackedValue(asi, isolationInfo);
  assert(v && "Only return none if we have a sendable value, but we checked "
              "that earlier!");

  // If we already had a value for this alloc_stack (which we shouldn't
  // ever)... emit an unknown pattern error.
  if (!v->second) {
    translateUnknownPatternError(asi);
    return TranslationSemantics::Special;
  }

  // NOTE: To prevent an additional reinitialization by the canned AssignFresh
  // code, we do our own assign fresh and return special.
  builder.addAssignFresh(v->first);
  return TranslationSemantics::Special;
}

TranslationSemantics
PartitionOpTranslator::visitMoveValueInst(MoveValueInst *mvi) {
  if (mvi->isFromVarDecl())
    return TranslationSemantics::AssignDirect;
  return TranslationSemantics::LookThrough;
}

TranslationSemantics
PartitionOpTranslator::visitBeginBorrowInst(BeginBorrowInst *bbi) {
  if (bbi->isFromVarDecl())
    return TranslationSemantics::AssignDirect;
  return TranslationSemantics::LookThrough;
}

/// LoadInst has two different semantics:
///
/// 1. If the load produces a non-Sendable value, we want to treat it as a
/// statically look through instruction, but we want to handle it especially in
/// the infrastructure, so we cannot mark it as such. This makes marking it as a
/// normal lookthrough instruction impossible since the routine checks that
/// invariant.
///
/// 2. If the load produces a Sendable value, we want to perform a require on
/// the address so that if we have a load from a non-Sendable base, we properly
/// require the base.
TranslationSemantics PartitionOpTranslator::visitLoadInst(LoadInst *li) {
  if (SILIsolationInfo::isSendable(li->getOperand())) {
    translateSILRequire(li->getOperand());
  }

  return TranslationSemantics::Special;
}

/// LoadBorrowInst has two different semantics:
///
/// 1. If the load produces a non-Sendable value, we want to treat it as a
/// statically look through instruction, but we want to handle it especially in
/// the infrastructure, so we cannot mark it as such. This makes marking it as a
/// normal lookthrough instruction impossible since the routine checks that
/// invariant.
///
/// 2. If the load produces a Sendable value, we want to perform a require on
/// the address so that if we have a load from a non-Sendable base, we properly
/// require the base.
TranslationSemantics
PartitionOpTranslator::visitLoadBorrowInst(LoadBorrowInst *lbi) {
  if (SILIsolationInfo::isSendable(lbi->getAddress())) {
    translateSILRequire(lbi->getAddress());
  }

  return TranslationSemantics::Special;
}

TranslationSemantics PartitionOpTranslator::visitReturnInst(ReturnInst *ri) {
  addEndOfFunctionChecksForInOutSendingParameters(ri);
  if (ri->getFunction()->getLoweredFunctionType()->hasSendingResult()) {
    return TranslationSemantics::SendingNoResult;
  }
  return TranslationSemantics::Require;
}

TranslationSemantics
PartitionOpTranslator::visitReturnBorrowInst(ReturnBorrowInst *ri) {
  addEndOfFunctionChecksForInOutSendingParameters(ri);
  if (ri->getFunction()->getLoweredFunctionType()->hasSendingResult()) {
    return TranslationSemantics::SendingNoResult;
  }
  return TranslationSemantics::Require;
}

TranslationSemantics
PartitionOpTranslator::visitRefToBridgeObjectInst(RefToBridgeObjectInst *r) {
  translateSILLookThrough(
      SILValue(r), r->getOperand(RefToBridgeObjectInst::ConvertedOperand));
  return TranslationSemantics::Special;
}

TranslationSemantics
PartitionOpTranslator::visitPackElementGetInst(PackElementGetInst *r) {
  if (!SILIsolationInfo::isNonSendable(r))
    return TranslationSemantics::Require;
  translateSILAssignDirect(SILValue(r), r->getPackOperand());
  return TranslationSemantics::Special;
}

TranslationSemantics PartitionOpTranslator::visitTuplePackElementAddrInst(
    TuplePackElementAddrInst *r) {
  if (!SILIsolationInfo::isNonSendable(r)) {
    translateSILRequire(r->getTuple());
  } else {
    translateSILAssignDirect(SILValue(r), r->getTupleOperand());
  }
  return TranslationSemantics::Special;
}

TranslationSemantics
PartitionOpTranslator::visitTuplePackExtractInst(TuplePackExtractInst *r) {
  if (!SILIsolationInfo::isNonSendable(r)) {
    translateSILRequire(r->getTuple());
  } else {
    translateSILAssignDirect(SILValue(r), r->getTupleOperand());
  }
  return TranslationSemantics::Special;
}

TranslationSemantics
PartitionOpTranslator::visitPackElementSetInst(PackElementSetInst *r) {
  // If the value we are storing is sendable, treat this as a require.
  if (!SILIsolationInfo::isNonSendable(r->getValue())) {
    return TranslationSemantics::Require;
  }

  // Otherwise, this is a store.
  translateSILStore(r->getPackOperand(), r->getValueOperand());
  return TranslationSemantics::Special;
}

TranslationSemantics
PartitionOpTranslator::visitRawPointerToRefInst(RawPointerToRefInst *r) {
  assert(isLookThroughIfOperandAndResultNonSendable(r) && "Out of sync");
  // If our result is non sendable, perform a look through.
  //
  // NOTE: From RBI perspective, RawPointer is non-Sendable, so this is really
  // just look through if operand and result non-Sendable.
  if (SILIsolationInfo::isNonSendable(r))
    return TranslationSemantics::LookThrough;

  // Otherwise to be conservative, we need to treat this as a require.
  return TranslationSemantics::Require;
}

TranslationSemantics
PartitionOpTranslator::visitRefToRawPointerInst(RefToRawPointerInst *r) {
  assert(isLookThroughIfOperandAndResultNonSendable(r) && "Out of sync");

  // If our source ref is non sendable, perform a look through.
  //
  // NOTE: From RBI perspective, RawPointer is non-Sendable, so this is really
  // just look through if operand and result non-Sendable.
  if (SILIsolationInfo::isNonSendable(r->getOperand()))
    return TranslationSemantics::LookThrough;

  // Otherwise to be conservative, we need to treat the raw pointer as a fresh
  // sendable value.
  return TranslationSemantics::AssignFresh;
}

TranslationSemantics
PartitionOpTranslator::visitMarkDependenceInst(MarkDependenceInst *mdi) {
  assert(isStaticallyLookThroughInst(mdi) && "Out of sync");

  // Nonescaping dependence isn't just a use of the base at this
  // instruction. The dependent value (e.g. a Span) keeps using the borrowed
  // storage until it dies, so put the result, value, and base in one region.
  if (mdi->isNonEscaping()) {
    translateSILMultiAssign(mdi->getResults(), ArrayRef<Operand *>(),
                            makeOperandRefRange(mdi->getAllOperands()),
                            RegionMergeReason::Assign);

    // Multi-assign deliberately ignores Sendable operands. A Sendable address
    // can still be rooted in the mutable non-Sendable capture box which a
    // sending closure transfers. Join that base too.
    auto result = tryToTrackValue(mdi);
    if (!result)
      return TranslationSemantics::Special;
    for (Operand &operand : mdi->getAllOperands()) {
      auto source = tryToTrackValue(operand.get());
      if (source && source->value.isSendable() && source->base &&
          source->base->isNonSendable()) {
        builder.addMerge(result->value, *source->base, &operand,
                         RegionMergeReason::Assign);
      }
    }
    return TranslationSemantics::Special;
  }

  translateSILLookThrough(mdi->getResults(), mdi->getValue());
  translateSILRequire(mdi->getBase());
  return TranslationSemantics::Special;
}

TranslationSemantics
PartitionOpTranslator::visitBeginDeallocRefInst(BeginDeallocRefInst *bdr) {
  assert(isStaticallyLookThroughInst(bdr) && "Out of sync");
  translateSILLookThrough(SILValue(bdr), bdr->getReference());
  translateSILRequire(bdr->getAllocation());
  return TranslationSemantics::Special;
}

TranslationSemantics PartitionOpTranslator::visitMergeIsolationRegionInst(
    MergeIsolationRegionInst *mir) {
  // But we want to require and merge the base into the result.
  translateSILMerge(mir->getAllOperands(), true /*require operands*/,
                    RegionMergeReason::Assign);
  return TranslationSemantics::Special;
}

TranslationSemantics
PartitionOpTranslator::visitPointerToAddressInst(PointerToAddressInst *ptai) {
  if (!SILIsolationInfo::isNonSendable(ptai)) {
    return TranslationSemantics::Require;
  }
  return TranslationSemantics::AssignDirect;
}

TranslationSemantics PartitionOpTranslator::visitUnconditionalCheckedCastInst(
    UnconditionalCheckedCastInst *ucci) {
  auto isolation = SILIsolationInfo::getConformanceIsolation(ucci);

  if (!isolation &&
      SILDynamicCastInst(ucci).isRCIdentityPreserving()) {
    assert(isStaticallyLookThroughInst(ucci) && "Out of sync");
    return TranslationSemantics::LookThrough;
  }

  assert(!isStaticallyLookThroughInst(ucci) && "Out of sync");
  return TranslationSemantics::AssignDirect;
}

// RefElementAddrInst is not considered to be a lookThrough since we want to
// consider the address projected from the class to be a separate value that
// is in the same region as the parent operand. The reason that we want to
// do this is to ensure that if we assign into the ref_element_addr memory,
// we do not consider writes into the struct that contains the
// ref_element_addr to be merged into.
TranslationSemantics
PartitionOpTranslator::visitRefElementAddrInst(RefElementAddrInst *reai) {
  // If our field is a Sendable type.
  if (SILIsolationInfo::isSendable(reai)) {
    // And the field is a let... then ignore it. We know that we cannot race on
    // any writes to the field.
    if (reai->getField()->isLet()) {
      REGIONBASEDISOLATION_LOG(llvm::dbgs()
                               << "    Found a let! Not tracking!\n");
      return TranslationSemantics::Ignored;
    }

    // Otherwise, we need to treat the access to the field as a require since we
    // could have a race on assignment to the class.
    return TranslationSemantics::Require;
  }

  // Ok, our field is non-Sendable.

  // See if our field has a specific isolation and our parent doesn't match that
  // explicitly. In such a case, we need to do the following:
  //
  // 1. Require the operand.
  // 2. AssignFresh the field.
  //
  // The reason why this is safe is that The field will be isolated to whatever
  // actor isolation it has at the AST level. So any time we escape it or send
  // it, we will properly get an error. Any other ref_element_addr to the same
  // field will be a different region, but that doesn't matter since they all
  // will still be isolated ot the same actor isolation meaning merges will not
  // cause problems.
  if (auto fieldIsolation = SILIsolationInfo::get(reai);
      fieldIsolation && fieldIsolation.isActorIsolated()) {
    if (auto parentIsolation = SILIsolationInfo::get(reai->getOperand());
        !parentIsolation || !parentIsolation.hasSameIsolation(fieldIsolation)) {
      // Require the Operand.
      translateSILRequire(reai->getOperand());
      translateSILAssignFresh(reai);
      return TranslationSemantics::Special;
    }
  }

  // Otherwise, we want to treat it as an assign direct.
  return TranslationSemantics::AssignDirect;
}

TranslationSemantics
PartitionOpTranslator::visitRefTailAddrInst(RefTailAddrInst *reai) {
  // If our trailing type is Sendable...
  if (!SILIsolationInfo::isNonSendable(reai)) {
    // And our ref_tail_addr is immutable... we can ignore the access since we
    // cannot race against a write to any of these fields.
    if (reai->isImmutable()) {
      REGIONBASEDISOLATION_LOG(
          llvm::dbgs()
          << "    Found an immutable Sendable ref_tail_addr! Not tracking!\n");
      return TranslationSemantics::Ignored;
    }

    // Otherwise, we need a require since the value maybe alive.
    return TranslationSemantics::Require;
  }

  // If we have a NonSendable type, treat the address as a separate Element from
  // our base value.
  return TranslationSemantics::AssignDirect;
}

/// Enum inst is handled specially since if it does not have an argument,
/// we must assign fresh. Otherwise, we must propagate.
TranslationSemantics PartitionOpTranslator::visitEnumInst(EnumInst *ei) {
  if (ei->getNumOperands() == 0)
    return TranslationSemantics::AssignFresh;
  return TranslationSemantics::AssignDirect;
}

TranslationSemantics
PartitionOpTranslator::visitSwitchEnumInst(SwitchEnumInst *inst) {
  translateSILSwitchEnum(inst);
  return TranslationSemantics::Special;
}

TranslationSemantics PartitionOpTranslator::visitTupleAddrConstructorInst(
    TupleAddrConstructorInst *inst) {
  translateSILTupleAddrConstructor(inst);
  return TranslationSemantics::Special;
}

TranslationSemantics
PartitionOpTranslator::visitPartialApplyInst(PartialApplyInst *pai) {
  translateSILPartialApply(pai);
  return TranslationSemantics::Special;
}

TranslationSemantics
PartitionOpTranslator::visitInitExistentialAddrInst(
    InitExistentialAddrInst *ieai) {
  // If the formal concrete type involves an opened archetype, the conformance
  // is abstract — derived from an existing existential that was already
  // validated at its formation site. SE-0470's dependent conformance rule
  // guarantees the associated conformance can never be more isolated than the
  // parent, so no new isolated-conformance region should be introduced.
  //
  // Instead, merge the result into the region of the opened existential (the
  // type-dependent operand) along with the primary operand (the existential
  // buffer), without passing a conformance isolation override.
  if (ieai->getFormalConcreteType()->hasOpenedExistential()) {
    translateSILMultiAssign(
        ieai->getResults(),
        ArrayRef<Operand *>(),
        makeOperandRefRange(ieai->getAllOperands()),
        RegionMergeReason::Assign);
    return TranslationSemantics::Special;
  }
  return TranslationSemantics::AssignDirect;
}

TranslationSemantics
PartitionOpTranslator::visitInitExistentialValueInst(InitExistentialValueInst *ievi) {
  if (isStaticallyLookThroughInst(ievi))
    return TranslationSemantics::LookThrough;

  if (ievi->getFormalConcreteType()->hasOpenedExistential()) {
    translateSILMultiAssign(
        ievi->getResults(),
        ArrayRef<Operand *>(),
        makeOperandRefRange(ievi->getAllOperands()),
        RegionMergeReason::Assign);
    return TranslationSemantics::Special;
  }

  return TranslationSemantics::AssignDirect;
}

TranslationSemantics
PartitionOpTranslator::visitInitExistentialRefInst(
    InitExistentialRefInst *ieri) {
  if (ieri->getFormalConcreteType()->hasOpenedExistential()) {
    translateSILMultiAssign(
        ieri->getResults(),
        ArrayRef<Operand *>(),
        makeOperandRefRange(ieri->getAllOperands()),
        RegionMergeReason::Assign);
    return TranslationSemantics::Special;
  }
  return TranslationSemantics::AssignDirect;
}

TranslationSemantics PartitionOpTranslator::visitCheckedCastAddrBranchInst(
    CheckedCastAddrBranchInst *ccabi) {
  assert(ccabi->getSuccessBB()->getNumArguments() <= 1);

  // A test_only cast has no destination operand.
  // Only the source takes part, exactly as for checked_cast_br below.
  if (!ccabi->hasDest()) {
    translateSILRequire(ccabi->getSrc());
    return TranslationSemantics::Special;
  }

  // checked_cast_addr_br does not have any arguments in its resulting
  // block. We should just use a multi-assign on its operands.
  //
  // TODO: We should be smarter and treat the success/fail branches
  // differently depending on what the result of checked_cast_addr_br
  // is. For now just keep the current behavior. It is more conservative,
  // but still correct.
  translateSILMultiAssign(ArrayRef<SILValue>(),
                          TinyPtrVector<Operand *>(&ccabi->getAllOperands()[1]),
                          TinyPtrVector<Operand *>(&ccabi->getAllOperands()[0]),
                          RegionMergeReason::Unknown,
                          SILIsolationInfo::getConformanceIsolation(ccabi));
  return TranslationSemantics::Special;
}

TranslationSemantics PartitionOpTranslator::visitCheckedCastBranchInst(
    CheckedCastBranchInst *ccabi) {
  // Just require the operand. We perform merging/etc in the destination blocks.
  translateSILRequire(ccabi->getOperand());
  return TranslationSemantics::Special;
}

//===----------------------------------------------------------------------===//
//                          MARK: Block Level Model
//===----------------------------------------------------------------------===//

BlockPartitionState::BlockPartitionState(
    SILBasicBlock *basicBlock, PartitionOpTranslator &translator,
    SendingOperandSetFactory &ptrSetFactory,
    IsolationHistory::Factory &isolationHistoryFactory,
    SendingOperandToStateMap &sendingOpToStateMap)
    : entryPartition(isolationHistoryFactory.get()),
      exitPartition(isolationHistoryFactory.get()), basicBlock(basicBlock),
      ptrSetFactory(ptrSetFactory), sendingOpToStateMap(sendingOpToStateMap) {
  translator.translateSILBasicBlock(basicBlock, blockPartitionOps);
}

bool BlockPartitionState::recomputeExitFromEntry(
    PartitionOpTranslator &translator) {
  Partition workingPartition = entryPartition;

  struct ComputeEvaluator final
      : PartitionOpEvaluatorBaseImpl<ComputeEvaluator> {
    PartitionOpTranslator &translator;

    ComputeEvaluator(Partition &workingPartition,
                     SendingOperandSetFactory &ptrSetFactory,
                     PartitionOpTranslator &translator,
                     SendingOperandToStateMap &sendingOpToStateMap)
        : PartitionOpEvaluatorBaseImpl(workingPartition, ptrSetFactory,
                                       sendingOpToStateMap),
          translator(translator) {}

    SILIsolationInfo getIsolationRegionInfo(Element elt) const {
      return translator.getValueMap().getIsolationRegion(elt);
    }

    std::optional<Element> getElement(SILValue value) const {
      auto trackableValue = translator.getValueMap().getTrackableValue(value);
      if (trackableValue.value.isSendable())
        return {};
      return trackableValue.value.getID();
    }

    SILValue getRepresentative(SILValue value) const {
      return translator.getValueMap()
          .getTrackableValue(value)
          .value.getRepresentative()
          .maybeGetValue();
    }

    RepresentativeValue getRepresentativeValue(Element element) const {
      return translator.getValueMap().getRepresentativeValue(element);
    }

    bool isClosureCaptured(Element elt, Operand *op) const {
      auto iter = translator.getValueForId(elt);
      if (!iter)
        return false;
      auto value = iter->getRepresentative().maybeGetValue();
      if (!value)
        return false;
      return translator.isClosureCaptured(value, op->getUser());
    }
  };
  ComputeEvaluator eval(workingPartition, ptrSetFactory, translator,
                        sendingOpToStateMap);
  for (const auto &partitionOp : blockPartitionOps) {
    // By calling apply without providing any error handling callbacks, errors
    // will be surpressed.  will be suppressed
    eval.apply(partitionOp);
  }
  REGIONBASEDISOLATION_LOG(llvm::dbgs() << "    Working Partition: ";
                           workingPartition.print(llvm::dbgs()));
  bool exitUpdated = !Partition::equals(exitPartition, workingPartition);
  exitPartition = workingPartition;
  REGIONBASEDISOLATION_LOG(llvm::dbgs() << "    Exit Partition: ";
                           exitPartition.print(llvm::dbgs()));
  REGIONBASEDISOLATION_LOG(llvm::dbgs() << "    Updated Partition: "
                                        << (exitUpdated ? "yes\n" : "no\n"));
  return exitUpdated;
}

void BlockPartitionState::print(llvm::raw_ostream &os) const {
  os << SEP_STR << "BlockPartitionState[needsUpdate=" << needsUpdate
     << "]\nid: ";
  basicBlock->printID(os);
  os << "entry partition: ";
  entryPartition.print(os);
  os << "exit partition: ";
  exitPartition.print(os);
  os << "instructions:\n┌──────────╼\n";
  for (const auto &op : blockPartitionOps) {
    os << "│ ";
    op.print(os, true /*extra space*/);
  }
  os << "└──────────╼\nSuccs:\n";
  for (auto succ : basicBlock->getSuccessorBlocks()) {
    os << "→";
    succ->printID(os);
  }
  os << "Preds:\n";
  for (auto pred : basicBlock->getPredecessorBlocks()) {
    os << "←";
    pred->printID(os);
  }
  os << SEP_STR;
}

//===----------------------------------------------------------------------===//
//                         MARK: Dataflow Entrypoint
//===----------------------------------------------------------------------===//

static bool canComputeRegionsForFunction(SILFunction *fn) {
  if (!fn->getASTContext().LangOpts.hasFeature(Feature::RegionBasedIsolation))
    return false;

  // If this function does not correspond to a syntactic declContext and it
  // doesn't have a parent module, don't check it since we cannot check if a
  // type is sendable.
  if (!fn->getDeclContext() && !fn->getParentModule()) {
    return false;
  }

  if (!fn->hasOwnership()) {
    REGIONBASEDISOLATION_LOG(llvm::dbgs()
                             << "Only runs on Ownership SSA, skipping!\n");
    return false;
  }

  // The sendable protocol should /always/ be available if SendNonSendable
  // is enabled. If not, there is a major bug in the compiler and we should
  // fail loudly.
  if (!fn->getASTContext().getProtocol(KnownProtocolKind::Sendable))
    return false;

  // We do not check thunks. We only emit diagnostics for user created
  // functions.
  if (fn->isThunk())
    return false;

  return true;
}

RegionAnalysisFunctionInfo::RegionAnalysisFunctionInfo(
    SILFunction *fn, PostOrderFunctionInfo *pofi)
    : allocator(), fn(fn), valueMap(fn), translator(), ptrSetFactory(allocator),
      isolationHistoryFactory(allocator, shouldEmitIsolationHistoryFor(fn)),
      sendingOperandToStateMap(isolationHistoryFactory), blockStates(),
      pofi(pofi), solved(false), supportedFunction(true) {
  // Before we do anything, make sure that we support processing this function.
  //
  // NOTE: See documentation on supportedFunction for criteria.
  if (!canComputeRegionsForFunction(fn)) {
    supportedFunction = false;
    return;
  }

  translator = new (allocator) PartitionOpTranslator(
      fn, pofi, valueMap, isolationHistoryFactory, ptrSetFactory);
  blockStates.emplace(fn, [this](SILBasicBlock *block) -> BlockPartitionState {
    return BlockPartitionState(block, *translator, ptrSetFactory,
                               isolationHistoryFactory,
                               sendingOperandToStateMap);
  });
  // Mark all blocks as needing to be updated.
  for (auto &block : *fn) {
    (*blockStates)[&block].needsUpdate = true;
  }
  // Set our entry partition to have the "entry partition".
  (*blockStates)[fn->getEntryBlock()].entryPartition =
      translator->getInitialEntryPartition();
  runDataflow();
}

RegionAnalysisFunctionInfo::~RegionAnalysisFunctionInfo() {
  // If we had a non-supported function, we didn't create a translator, so we do
  // not need to tear anything down.
  if (!supportedFunction)
    return;

  // Tear down translator before we tear down the allocator.
  translator->~PartitionOpTranslator();
}

bool RegionAnalysisFunctionInfo::isClosureCaptured(SILValue value,
                                                   Operand *op) {
  assert(supportedFunction && "Unsupported Function?!");
  return translator->isClosureCaptured(value, op->getUser());
}

namespace {

/// A minimal evaluator used only to answer whole-function summary queries
/// like RegionAnalysisFunctionInfo::wereValuesEverSent. It mirrors the real
/// isolation/closure-capture callbacks used by SendNonSendable's
/// DiagnosticEvaluator (so "sent" here matches what diagnostics would
/// report, including elision), but never emits errors.
struct SendQueryEvaluator final
    : PartitionOpEvaluatorBaseImpl<SendQueryEvaluator> {
  RegionAnalysisFunctionInfo *info;

  SendQueryEvaluator(Partition &workingPartition,
                     RegionAnalysisFunctionInfo *info,
                     SendingOperandToStateMap &operandToStateMap)
      : PartitionOpEvaluatorBaseImpl(
            workingPartition, info->getOperandSetFactory(), operandToStateMap),
        info(info) {}

  void handleError(PartitionOpError &&error) const {}

  bool isActorDerived(Element element) const {
    return info->getValueMap().getIsolationRegion(element).isActorIsolated();
  }

  bool isTaskIsolatedDerived(Element element) const {
    return info->getValueMap().getIsolationRegion(element).isTaskIsolated();
  }

  using Super::getIsolationRegionInfo;

  SILIsolationInfo getIsolationRegionInfo(Element element) const {
    return info->getValueMap().getIsolationRegion(element);
  }

  std::optional<Element> getElement(SILValue value) const {
    auto trackableValue = info->getValueMap().getTrackableValue(value);
    if (trackableValue.value.isSendable())
      return {};
    return trackableValue.value.getID();
  }

  SILValue getRepresentative(SILValue value) const {
    return info->getValueMap()
        .getTrackableValue(value)
        .value.getRepresentative()
        .maybeGetValue();
  }

  RepresentativeValue getRepresentativeValue(Element element) const {
    return info->getValueMap().getRepresentativeValue(element);
  }

  bool isClosureCaptured(Element element, Operand *op) const {
    auto value = info->getValueMap().maybeGetRepresentative(element);
    if (!value)
      return false;
    return info->isClosureCaptured(value, op);
  }
};

} // end anonymous namespace

SentValues
RegionAnalysisFunctionInfo::wereValuesEverSent(ArrayRef<SILValue> values,
                                               SILIsolationInfo isolation) {
  assert(supportedFunction && "Unsupported Function?!");
  SentValues result(values.size());

  // The cache is only valid for one isolation.
  if (!sentValuesCacheIsolation ||
      !sentValuesCacheIsolation->hasSameIsolation(isolation)) {
    sentValuesCache.clear();
    sentValuesCacheIsolation = isolation;
  }

  // First, use the answers that are already known, and find the elements of
  // the values that need to be checked.
  SmallVector<std::pair<unsigned, Element>, 4> pending;
  for (auto [index, value] : llvm::enumerate(values)) {
    if (auto iter = sentValuesCache.find(value);
        iter != sentValuesCache.end()) {
      if (iter->second != SentValueKind::NotSent)
        result.markSent(index,
                        iter->second == SentValueKind::SentOutsideIsolation);
      continue;
    }

    auto trackableValue = getValueMap().getTrackableValue(value);
    if (trackableValue.value.isSendable()) {
      sentValuesCache[value] = SentValueKind::NotSent;
      continue;
    }
    pending.push_back({unsigned(index), trackableValue.value.getID()});
  }
  if (pending.empty())
    return result;

  // A value that the function hands back to its caller through a `sending`
  // indirect result is sent as well. A `sending` direct result is sent by the
  // return itself, and an `inout sending` parameter is checked by the
  // InOutSendingAtFunctionExit operations.
  SmallVector<Element, 2> sendingIndirectResultElts;
  for (auto *arg : fn->getIndirectResults()) {
    if (!cast<SILFunctionArgument>(arg)->isSending())
      continue;
    auto argValue = getValueMap().getTrackableValue(arg);
    if (!argValue.value.isSendable())
      sendingIndirectResultElts.push_back(argValue.value.getID());
  }

  // Returns true if \p op sends its value anywhere other than to a region with
  // \p isolation.
  auto isSentOutsideIsolation = [&](Operand *op) {
    if (!isolation.hasActorIsolation())
      return true;

    // The callee of a `sending` argument can send it anywhere.
    if (auto fas = FullApplySite::isa(op->getUser())) {
      if (fas.isSending(*op))
        return true;
    }

    // So can the body of a noncopyable closure that sends a capture despite
    // sharing the closure's isolation.
    if (getSendingOperandToStateMap().get(op).sentDespiteMatchingIsolation)
      return true;

    return !SILIsolationInfo::get(op->getUser()).hasSameIsolation(isolation);
  };

  // The number of pending values that aren't known to be sent outside of
  // isolation. Those values are known to be sent as well.
  unsigned numUnknown = pending.size();
  auto markSent = [&](unsigned index, bool outsideIsolation) {
    if (outsideIsolation && !result.isSentOutsideIsolation(index))
      --numUnknown;
    result.markSent(index, outsideIsolation);
  };

  for (const auto &[block, blockState] : getRange()) {
    if (!numUnknown)
      break;
    if (!blockState.getLiveness())
      continue;

    Partition workingPartition = blockState.getEntryPartition();
    SendQueryEvaluator eval(workingPartition, this,
                            getSendingOperandToStateMap());

    // Marks the values in the region of \p outElt as sent.
    auto markSentIfInRegionOf = [&](Element outElt) {
      if (!workingPartition.isTrackingElement(outElt))
        return;
      for (auto [index, elt] : pending) {
        if (workingPartition.isTrackingElement(elt) &&
            workingPartition.areElementsInSameRegion(elt, outElt))
          markSent(index, /*outsideIsolation=*/true);
      }
    };

    for (auto &partitionOp : blockState.getPartitionOps()) {
      eval.apply(partitionOp);
      for (auto [index, elt] : pending) {
        if (result.isSentOutsideIsolation(index))
          continue;
        // The operands that sent a region only change when a value is sent,
        // or when the value's region becomes a sent region.
        if (result.isSent(index) &&
            partitionOp.getKind() != PartitionOpKind::Send)
          continue;
        auto *sentOperands = workingPartition.getSentOperandSet(elt);
        if (!sentOperands)
          continue;
        markSent(index,
                 llvm::any_of(sentOperands->data(), isSentOutsideIsolation));
      }
      // A value in the region of an `inout sending` parameter when the
      // function exits is handed back to the caller.
      if (partitionOp.getKind() == PartitionOpKind::InOutSendingAtFunctionExit)
        markSentIfInRegionOf(partitionOp.getOpArg1());
    }

    // A value that the function merges into an actor's region is sent as
    // well, since the actor can use it after the function returns.
    for (auto [index, elt] : pending) {
      if (result.isSentOutsideIsolation(index) ||
          !workingPartition.isTrackingElement(elt))
        continue;
      auto regionInfo =
          eval.getIsolationRegionInfo(workingPartition.getRegion(elt));
      if (regionInfo && regionInfo->isActorIsolated() &&
          !regionInfo->isUnsafeNonIsolated())
        markSent(index, !isolation.hasActorIsolation() ||
                            !regionInfo->hasSameIsolation(isolation));
    }

    if (!block.getTerminator()->isFunctionExiting())
      continue;
    for (auto outElt : sendingIndirectResultElts)
      markSentIfInRegionOf(outElt);
  }

  for (auto [index, elt] : pending)
    sentValuesCache[values[index]] = result[index];
  return result;
}

void RegionAnalysisFunctionInfo::runDataflow() {
  assert(!solved && "solve should only be called once");
  solved = true;

  REGIONBASEDISOLATION_LOG(llvm::dbgs() << SEP_STR << "Performing Dataflow!\n"
                                        << SEP_STR);
  REGIONBASEDISOLATION_LOG(llvm::dbgs() << "Values!\n";
                           translator->getValueMap().print(llvm::dbgs()));

  bool anyNeedUpdate = true;
  while (anyNeedUpdate) {
    anyNeedUpdate = false;

    for (auto *block : pofi->getReversePostOrder()) {
      auto &blockState = (*blockStates)[block];
      blockState.isLive = true;

      REGIONBASEDISOLATION_LOG(llvm::dbgs()
                               << "Block: bb" << block->getDebugID() << "\n");
      if (!blockState.needsUpdate) {
        REGIONBASEDISOLATION_LOG(llvm::dbgs()
                                 << "    Doesn't need update! Skipping!\n");
        continue;
      }

      // Mark this block as no longer needing an update.
      blockState.needsUpdate = false;

      // Compute the new entry partition to this block.
      Partition newEntryPartition = blockState.entryPartition;

      REGIONBASEDISOLATION_LOG(llvm::dbgs() << "    Visiting Preds!\n");

      // This loop computes the union of the exit partitions of all
      // predecessors of this block
      for (SILBasicBlock *predBlock : block->getPredecessorBlocks()) {
        BlockPartitionState &predState = (*blockStates)[predBlock];

        // Predecessors that have not been reached yet will have an empty pred
        // state... so just merge them all. Also our initial value of
        REGIONBASEDISOLATION_LOG(
            llvm::dbgs() << "    Pred. bb" << predBlock->getDebugID() << ": ";
            predState.exitPartition.print(llvm::dbgs()));
        newEntryPartition = Partition::join(newEntryPartition,
                                            predState.exitPartition, predBlock);
      }

      // Update the entry partition. We need to still try to
      // recomputeExitFromEntry before we know if we made a difference to the
      // exit partition after applying the instructions of the block.
      blockState.entryPartition = newEntryPartition;

      // recompute this block's exit partition from its (updated) entry
      // partition, and if this changed the exit partition notify all
      // successor blocks that they need to update as well
      if (blockState.recomputeExitFromEntry(*translator)) {
        for (SILBasicBlock *succBlock : block->getSuccessorBlocks()) {
          anyNeedUpdate = true;
          (*blockStates)[succBlock].needsUpdate = true;
        }
      }
    }
  }
}

//===----------------------------------------------------------------------===//
//                              Main Entry Point
//===----------------------------------------------------------------------===//

void RegionAnalysis::initialize(SILPassManager *pm) {
  poa = pm->getAnalysis<PostOrderAnalysis>();
}

SILAnalysis *swift::createRegionAnalysis(SILModule *) {
  return new RegionAnalysis();
}

//===----------------------------------------------------------------------===//
//                                MARK: Tests
//===----------------------------------------------------------------------===//

namespace swift::test {

// Arguments:
// - SILValue: value to look up isolation for.
// Dumps:
// - The inferred isolation.
static FunctionTest
    UnderlyingTrackedValue("sil_regionanalysis_underlying_tracked_value",
                            [](auto &function, auto &arguments, auto &test) {
                              RegionAnalysisValueMap valueMap(&function);
                              auto value = arguments.takeValue();
                              auto trackableValue = valueMap.getTrackableValue(value);
                              trackableValue.print(&function, llvm::outs());
                              llvm::outs() << '\n';
                            });

// Arguments:
// - SILInstruction: the instruction that we are lowering.
// Dumps:
// - The inferred isolation.
static FunctionTest PartitionOpsTest(
    "sil_regionanalysis_partitionoptranslation",
    [](auto &function, auto &arguments, auto &test) {
      llvm::BumpPtrAllocator allocator;
      IsolationHistory::Factory historyFactory(allocator, /*enabled=*/true);
      SendingOperandSetFactory ptrSetFactory(allocator);
      RegionAnalysisValueMap valueMap(&function);
      PartitionOpTranslator translator(
          &function,
          test.template getAnalysis<PostOrderAnalysis>()->get(&function),
          valueMap, historyFactory, ptrSetFactory);

      auto *valueInst = arguments.takeInstruction();
      assert(valueInst);
      std::vector<PartitionOp> blockPartitionOps;
      getPartitionOpsForInstruction(&translator, valueInst, blockPartitionOps);
      // First dump the value map.
      valueMap.print(llvm::outs());
      // Then dump the instructions.
      for (auto &partitionOp : blockPartitionOps) {
        partitionOp.print(llvm::outs());
      }
    });

// Arguments:
// - SILBasicBlock: the block that we are lowering.
// Dumps:
// - The inferred isolation.
static FunctionTest PartitionOpsBlockLoweringTest(
    "sil_regionanalysis_partitionoptranslation_block",
    [](auto &function, auto &arguments, auto &test) {
      llvm::BumpPtrAllocator allocator;
      IsolationHistory::Factory historyFactory(allocator, /*enabled=*/true);
      SendingOperandSetFactory ptrSetFactory(allocator);
      RegionAnalysisValueMap valueMap(&function);
      PartitionOpTranslator translator(
          &function,
          test.template getAnalysis<PostOrderAnalysis>()->get(&function),
          valueMap, historyFactory, ptrSetFactory);

      auto *blockInst = arguments.takeBlock();
      assert(blockInst);
      std::vector<PartitionOp> blockPartitionOps;
      getPartitionOpsForBlock(&translator, blockInst, blockPartitionOps);
      // First dump the value map.
      valueMap.print(llvm::outs());
      // Then dump the instructions.
      for (auto &partitionOp : blockPartitionOps) {
        partitionOp.print(llvm::outs());
      }
    });
} // namespace swift::test
