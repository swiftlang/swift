//===--- AddressWalker.h --------------------------------------------------===//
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
///
/// \file
///
/// This header defines a walker for SIL addresses that is guaranteed by the
/// language to be able to traverse the SIL from an address def to all of its
/// transitive uses. This is validated by the SIL optimizer.
///
//===----------------------------------------------------------------------===//

#ifndef SWIFT_SIL_ADDRESSWALKER_H
#define SWIFT_SIL_ADDRESSWALKER_H

#include "swift/Basic/Defer.h"
#include "swift/SIL/AddressUseKind.h"
#include "swift/SIL/BasicBlockDatastructures.h"
#include "swift/SIL/InstructionUtils.h"
#include "swift/SIL/OperandDatastructures.h"
#include "swift/SIL/Projection.h"
#include "swift/SIL/SILInstruction.h"
#include "swift/SIL/SILValue.h"

namespace swift {

enum class TransitiveAddressWalkerTransitiveUseVisitation : uint8_t {
  OnlyUses,
  OnlyUser,
  BothUserAndUses,
};

/// A state structure for findTransitiveUsesForAddress. Intended to be only used
/// a single time. Please always use a new one for every call to
/// findTransitiveUsesForAddress.
///
/// Validated by the SIL verifier as always being able to visit all addresses
/// derived from alloc_stack, ref_element_addr, project_box, ref_tail_addr and
/// all other address roots.
template <typename Impl>
class TransitiveAddressWalker {
  /// Whether we could tell if this address use didn't escape, did have a
  /// pointer escape, or unknown if we failed to understand something.
  AddressUseKind result = AddressUseKind::NonEscaping;
  Operand *escapingUse = nullptr;

  unsigned didInvalidate = false;

  Impl &asImpl() { return *reinterpret_cast<Impl *>(this); }
  const Impl &asImpl() const { return *reinterpret_cast<const Impl *>(this); }

protected:
  /// Customization point for visiting uses. Returns true if we should continue
  /// visiting.
  ///
  /// NOTE: Do not call this directly from within
  /// findTransitiveUsesForAddress. Please call callVisitUse. This is intended
  /// just for subclasses to override.
  bool visitUse(Operand *use) { return true; }

  /// Customization point for visiting operands that we were unable to
  /// understand. These cause us to return AddressUseKind::Unknown.
  void onError(Operand *use) {}

  using TransitiveUseVisitation =
      TransitiveAddressWalkerTransitiveUseVisitation;

  /// Customization point that causes the walker to treat a specific transitive
  /// use as an end point use.
  ///
  /// Example: Visiting a mutable or immutable open_existential_addr.
  TransitiveUseVisitation visitTransitiveUseAsEndPointUse(Operand *use) {
    return TransitiveUseVisitation::OnlyUses;
  }

  void meet(AddressUseKind other) {
    assert(!didInvalidate);
    result = swift::meet(result, other);
  }

  void recordEscape(Operand *op, AddressUseKind kind = AddressUseKind::PointerEscape) {
    meet(kind);
    escapingUse = op;
  }

private:
  /// Shim that actually calls visitUse and changes early exit.
  void callVisitUse(Operand *use) {
    assert(!didInvalidate);
    if (!asImpl().visitUse(use))
      result = AddressUseKind::Unknown;
  }

public:
  AddressUseKind walk(SILValue address);

  // If the result of walk() is not NonEscaping, this returns a non-null
  // operand that caused the escape or unknown use.
  Operand *getEscapingUse() const { return escapingUse; }
};

template <typename Impl>
inline AddressUseKind
TransitiveAddressWalker<Impl>::walk(SILValue projectedAddress) {
  assert(!didInvalidate);

  // When we exit, set the result to be invalidated so we can't use this again.
  SWIFT_DEFER { didInvalidate = true; };

  OperandWorklist worklist(projectedAddress->getFunction());
  worklist.pushResultOperandsIfNotVisited(projectedAddress);

  // Record all uses that aren't transitively followed. These are either
  // instantaneous uses of the address, or cause a pointer escape.
  auto transitiveResultUses = [&](Operand *use) {
    auto *svi = cast<SingleValueInstruction>(use->getUser());
    if (svi->use_empty()) {
      return callVisitUse(use);
    }

    auto visitation = asImpl().visitTransitiveUseAsEndPointUse(use);
    if (visitation != TransitiveUseVisitation::OnlyUses)
      callVisitUse(use);

    if (visitation == TransitiveUseVisitation::OnlyUser)
      return;

    worklist.pushResultOperandsIfNotVisited(svi);
  };

  while (!worklist.empty()) {
    if (result == AddressUseKind::Unknown)
      return AddressUseKind::Unknown;

    auto *op = worklist.pop();
    assert(op);

    // Skip type dependent operands.
    if (op->isTypeDependent())
      continue;

    // Then update the worklist with new things to find if we recognize this
    // inst and then continue. If we fail, we emit an error at the bottom of the
    // loop that we didn't recognize the user.
    auto *user = op->getUser();

    if (auto *ti = dyn_cast<TermInst>(user)) {
      switch (ti->getTermKind()) {
      case TermKind::BranchInst:
      case TermKind::CondBranchInst:
        // We could have an address phi. To be conservative, just treat this as
        // a point escape.
        recordEscape(op);
        for (auto succBlockArgList : ti->getSuccessorBlockArgumentLists()) {
          worklist.pushResultOperandsIfNotVisited(
              succBlockArgList[op->getOperandNumber()]);
        }
        continue;

      case TermKind::UnreachableInst:
      case TermKind::UnwindInst:
      case TermKind::ThrowAddrInst:
        llvm_unreachable("Should never be used");
      case TermKind::SwitchEnumInst:
      case TermKind::SwitchValueInst:
      case TermKind::DynamicMethodBranchInst:
      case TermKind::AwaitAsyncContinuationInst:
      case TermKind::CheckedCastBranchInst:
        llvm_unreachable("Never takes an address");
      // Point uses.
      case TermKind::ReturnInst:
      case TermKind::ReturnBorrowInst:
      case TermKind::ThrowInst:
      case TermKind::YieldInst:
      case TermKind::TryApplyInst:
      case TermKind::TryBeginApplyInst:
      case TermKind::SwitchEnumAddrInst:
      case TermKind::CheckedCastAddrBranchInst:
        callVisitUse(op);
        continue;
      }
    }

    if (isa<PartialApplyInst>(user)) {
      recordEscape(op, AddressUseKind::Dependent);
      callVisitUse(op);
      continue;
    }
    if (isa<AddressToPointerInst>(user)) {
      recordEscape(op);
      callVisitUse(op);
      continue;
    }
    if (auto *pesi = dyn_cast<PackElementSetInst>(user)) {
      // Storing an address into a pack escapes it: a later pack_element_get
      // can read it back out, and its uses aren't followed.
      if (op == pesi->getValueOperand())
        recordEscape(op);
      callVisitUse(op);
      continue;
    }

    // First, eliminate "end point uses" that we just need to check liveness at
    // and do not need to check transitive uses of.
    if (isa<LoadInst>(user) || isa<CopyAddrInst>(user) ||
        isa<MarkUnresolvedMoveAddrInst>(user) || isIncidentalUse(user) ||
        isa<StoreInst>(user) || isa<DestroyAddrInst>(user) ||
        isa<AssignInst>(user) || isa<LoadUnownedInst>(user) ||
        isa<StoreUnownedInst>(user) || isa<EndApplyInst>(user) ||
        isa<LoadWeakInst>(user) || isa<StoreWeakInst>(user) ||
        isa<AssignOrInitInst>(user) || isa<BeginUnpairedAccessInst>(user) ||
        isa<EndUnpairedAccessInst>(user) || isa<WitnessMethodInst>(user) ||
        isa<COMMethodInst>(user) || isa<SelectEnumAddrInst>(user) ||
        isa<InjectEnumAddrInst>(user) || isa<IsUniqueInst>(user) ||
        isa<ValueMetatypeInst>(user) || isa<DebugValueInst>(user) ||
        isa<EndBorrowInst>(user) || isa<ExplicitCopyAddrInst>(user) ||
        isa<DeallocStackInst>(user) || isa<InitBlockStorageHeaderInst>(user) ||
        isa<GetAsyncContinuationAddrInst>(user) ||
        isa<ExistentialMetatypeInst>(user) ||
        isa<DiagnoseInst>(user) ||
        isa<UncheckedRefCastAddrInst>(user) || isa<KeyPathInst>(user) ||
        isa<RetainValueAddrInst>(user) || isa<ReleaseValueAddrInst>(user) ||
        isa<PackElementGetInst>(user) ||
        isa<DeinitExistentialAddrInst>(user) || isa<LoadBorrowInst>(user) ||
        isa<TupleAddrConstructorInst>(user) || isa<DeallocPackInst>(user) ||
        isa<MergeIsolationRegionInst>(user) ||
        isa<EndCOWMutationAddrInst>(user) || isa<EndFormalScopeInst>(user) ||
        isa<MakeBorrowInst>(user) || isa<DereferenceBorrowInst>(user) ||
        isa<MakeAddrBorrowInst>(user) || isa<DereferenceAddrBorrowInst>(user) ||
        isa<InitBorrowAddrInst>(user) || isa<DereferenceBorrowAddrInst>(user)) {
      callVisitUse(op);
      continue;
    }

    if (isa<UnconditionalCheckedCastAddrInst>(user) ||
        isa<MarkFunctionEscapeInst>(user)) {
      assert(!user->hasResults());
      callVisitUse(op);
      continue;
    }

    // Then handle users that we need to look at transitive uses of.
    if (Projection::isAddressProjection(user) ||
        isa<ProjectBlockStorageInst>(user) ||
        isa<OpenExistentialAddrInst>(user) ||
        isa<InitExistentialAddrInst>(user) || isa<InitEnumDataAddrInst>(user) ||
        isa<BeginAccessInst>(user) || isa<TailAddrInst>(user) ||
        isa<IndexAddrInst>(user) || isa<StoreBorrowInst>(user) ||
        isa<UncheckedAddrCastInst>(user) ||
        isa<VectorBaseAddrInst>(user) ||
        isa<MarkUnresolvedNonCopyableValueInst>(user) ||
        isa<MarkUninitializedInst>(user) || isa<DropDeinitInst>(user) ||
        isa<ProjectBlockStorageInst>(user) || isa<UpcastInst>(user) ||
        isa<TuplePackElementAddrInst>(user) ||
        isa<CopyableToMoveOnlyWrapperAddrInst>(user) ||
        isa<MoveOnlyWrapperToCopyableAddrInst>(user)) {
      transitiveResultUses(op);
      continue;
    }

    if (auto *builtin = dyn_cast<BuiltinInst>(user)) {
      if (auto kind = builtin->getBuiltinKind()) {
        switch (*kind) {
        case BuiltinValueKind::TSanInoutAccess:
        case BuiltinValueKind::GetSplitContinuationAddr:
        case BuiltinValueKind::ResumeThrowingContinuationReturning:
        case BuiltinValueKind::ResumeNonThrowingContinuationReturning:
        case BuiltinValueKind::InitializeContinuationResult:
        case BuiltinValueKind::InitializeContinuationUnboxedError:
        case BuiltinValueKind::GenericAdd:
        case BuiltinValueKind::GenericFAdd:
        case BuiltinValueKind::GenericAnd:
        case BuiltinValueKind::GenericAShr:
        case BuiltinValueKind::GenericLShr:
        case BuiltinValueKind::GenericOr:
        case BuiltinValueKind::GenericFDiv:
        case BuiltinValueKind::GenericMul:
        case BuiltinValueKind::GenericFMul:
        case BuiltinValueKind::GenericSDiv:
        case BuiltinValueKind::GenericExactSDiv:
        case BuiltinValueKind::GenericShl:
        case BuiltinValueKind::GenericSRem:
        case BuiltinValueKind::GenericSub:
        case BuiltinValueKind::GenericFSub:
        case BuiltinValueKind::GenericUDiv:
        case BuiltinValueKind::GenericExactUDiv:
        case BuiltinValueKind::GenericURem:
        case BuiltinValueKind::GenericFRem:
        case BuiltinValueKind::GenericXor:
        case BuiltinValueKind::TaskRunInline:
        case BuiltinValueKind::ZeroInitializer:
        case BuiltinValueKind::PrepareInitialization:
        case BuiltinValueKind::GetEnumTag:
        case BuiltinValueKind::InjectEnumTag:
        case BuiltinValueKind::AddressOfRawLayout:
        case BuiltinValueKind::FlowSensitiveSelfIsolation:
        case BuiltinValueKind::FlowSensitiveDistributedSelfIsolation:
        case BuiltinValueKind::TaskLocalValuePush:
        case BuiltinValueKind::AddTaskLocalValue:
        case BuiltinValueKind::TaskPushDeadline:
        case BuiltinValueKind::TaskCancellationShieldPush:
        case BuiltinValueKind::TaskCancellationShieldPop:
          callVisitUse(op);
          continue;
        // The continuation keeps the addresses of its result and error
        // buffers, and its resumer writes the result or error there.
        case BuiltinValueKind::CreateSplitContinuation:
          recordEscape(op);
          callVisitUse(op);
          continue;
        default:
          break;
        }
      }
    }

    if (auto fas = FullApplySite::isa(user)) {
      // Visit transitive uses for borrow and mutate accessors
      if (fas.hasAddressResult()) {
        transitiveResultUses(op);
        continue;
      }
      callVisitUse(op);
      continue;
    }

    if (auto mdi = MarkDependenceInstruction(user)) {
      // TODO: continue walking the dependent value, which may not be an
      // address. See AddressUtils.swift. Until that is implemented, this must
      // be considered a pointer escape.
      if (op->get() == mdi.getBase()) {
        recordEscape(op, AddressUseKind::Dependent);
        callVisitUse(op);
        continue;
      }
      if (isa<MarkDependenceInst>(user)) {
        // If we are the value use of a forwarding markdep, look through it.
        transitiveResultUses(op);
        continue;
      }
      if (isa<MarkDependenceAddrInst>(user)) {
        // The address operand is simply a leaf use.
        callVisitUse(op);
        continue;
      }
    }

    // We were unable to recognize this user, so set AddressUseKind to unknown
    // and call onError with the specific user that caused the problem.
    asImpl().onError(op);
    return AddressUseKind::Unknown;
  }

  return result;
}

} // namespace swift

#endif
