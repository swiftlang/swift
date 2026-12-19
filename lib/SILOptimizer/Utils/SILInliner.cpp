//===--- SILInliner.cpp - Inlines SIL functions ---------------------------===//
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

#define DEBUG_TYPE "sil-inliner"

#include "swift/SILOptimizer/Utils/SILInliner.h"
#include "swift/AST/Builtins.h"
#include "swift/Basic/Defer.h"
#include "swift/SIL/MemAccessUtils.h"
#include "swift/SIL/PrettyStackTrace.h"
#include "swift/SIL/PrunedLiveness.h"
#include "swift/SIL/SILDebugScope.h"
#include "swift/SIL/SILInstruction.h"
#include "swift/SIL/TypeSubstCloner.h"
#include "swift/SILOptimizer/Utils/CFGOptUtils.h"
#include "swift/SILOptimizer/Utils/OwnershipOptUtils.h"
#include "swift/SILOptimizer/Utils/SILOptFunctionBuilder.h"
#include "llvm/ADT/STLExtras.h"

using namespace swift;

bool SILInliner::canInlineBeginApply(BeginApplyInst *BA) {
  // Don't inline if we have multiple resumption sites (i.e. end_apply or
  // abort_apply instructions).  The current implementation clones a single
  // copy of the end_apply and abort_apply paths, so it can't handle values
  // that might be live in the caller across different resumption sites.  To
  // handle this in general, we'd need to separately clone the resume/unwind
  // paths into each end/abort.
  bool hasEndApply = false, hasAbortApply = false;
  for (auto *use : BA->getEndApplyUses()) {
    auto *user = use->getUser();
    if (isa<EndApplyInst>(user)) {
      if (hasEndApply) return false;
      hasEndApply = true;
    } else if (isa<AbortApplyInst>(user)) {
      if (hasAbortApply) return false;
      hasAbortApply = true;
    } else {
      assert(isa<EndBorrowInst>(user));
    }
  }

  // Don't inline a coroutine with multiple yields.  The current
  // implementation doesn't clone code from the caller, so it can't handle
  // values that might be live in the callee across different yields.
  // To handle this in general, we'd need to clone code in the caller,
  // both between the begin_apply and the resumption site and then
  // potentially after the resumption site when there are un-mergeable
  // values alive across it.
  bool hasYield = false;
  for (auto &B : *BA->getReferencedFunctionOrNull()) {
    if (isa<YieldInst>(B.getTerminator())) {
      if (hasYield) return false;
      hasYield = true;
    }
  }
  // Note that zero yields is fine; it just means the begin_apply is
  // basically noreturn.

  return true;
}

bool SILInliner::canInlineApplySite(FullApplySite apply) {
  if (!apply.canOptimize())
    return false;

  if (auto BA = dyn_cast<BeginApplyInst>(apply))
    return canInlineBeginApply(BA);

  // FIXME: Support inlining of borrow accessors with reborrows.
  if (auto *ai = dyn_cast<ApplyInst>(apply)) {
    auto borrow = BorrowedValue(ai);
    if (borrow && borrow.hasReborrow()) {
      return false;
    }
  }

  // TODO: Inline try_begin_apply.
  if (isa<TryBeginApplyInst>(apply)) {
    return false;
  }

  return true;
}

namespace {

/// Clones the inlined unwind path of a coroutine that, after an abort, reaches
/// code that its resume path also reaches.  The copy leaves through the
/// abort_apply's continuation instead of the end_apply's.
class InlinedUnwindPathCloner : public SILCloner<InlinedUnwindPathCloner> {
  friend class SILCloner<InlinedUnwindPathCloner>;
  friend class SILInstructionVisitor<InlinedUnwindPathCloner>;

  SILBasicBlock *EndApplyReturnBB;
  SILBasicBlock *AbortApplyReturnBB;

public:
  InlinedUnwindPathCloner(SILFunction &F, SILBasicBlock *endApplyReturnBB,
                          SILBasicBlock *abortApplyReturnBB)
      : SILCloner(F), EndApplyReturnBB(endApplyReturnBB),
        AbortApplyReturnBB(abortApplyReturnBB) {}

  SILBasicBlock *clone(SILBasicBlock *unwindEntryBB) {
    cloneReachableBlocks(unwindEntryBB, {EndApplyReturnBB, AbortApplyReturnBB});
    return remapBasicBlock(unwindEntryBB);
  }

protected:
  SILBasicBlock *remapBasicBlock(SILBasicBlock *BB) {
    if (BB == EndApplyReturnBB)
      return AbortApplyReturnBB;
    return SILCloner::remapBasicBlock(BB);
  }

  /// Values defined outside the cloned region are used as they are.
  SILValue getMappedValue(SILValue value) {
    SILBasicBlock *parent = value->getParentBlock();
    if (!parent || !isBlockCloned(parent))
      return value;
    return SILCloner::getMappedValue(value);
  }
};

/// Utility class for rewiring control-flow of inlined begin_apply functions.
class BeginApplySite {
  SILBuilder *Builder;
  BeginApplyInst *BeginApply;
  bool HasYield = false;

  EndApplyInst *EndApply = nullptr;
  SILBasicBlock *EndApplyBB = nullptr;
  SILBasicBlock *EndApplyReturnBB = nullptr;

  AbortApplyInst *AbortApply = nullptr;
  SILBasicBlock *AbortApplyBB = nullptr;
  SILBasicBlock *AbortApplyReturnBB = nullptr;
  // The inlined unwind successor of the callee's yield.
  SILBasicBlock *UnwindEntryBB = nullptr;

  SmallVector<EndBorrowInst *, 2> EndBorrows;

  // begin_borrow instructions introduced for owned values yielded @guaranteed.
  // These need their borrow scopes completed when the coroutine is ended via
  // end_borrow (rather than end_apply/abort_apply), because processTerminator
  // does not emit end_borrow for them in that case.
  SmallVector<BeginBorrowInst *, 2> guaranteedYields;

public:
  BeginApplySite(BeginApplyInst *BeginApply, SILBuilder *Builder)
      : Builder(Builder), BeginApply(BeginApply) {}

  static std::optional<BeginApplySite> get(FullApplySite AI,
                                           SILBuilder *Builder) {
    auto *BeginApply = dyn_cast<BeginApplyInst>(AI);
    if (!BeginApply)
      return std::nullopt;
    return BeginApplySite(BeginApply, Builder);
  }

  bool needCompleteValues() const { return !EndBorrows.empty(); }

  void preprocess(SILBasicBlock *returnToBB,
                  SmallVectorImpl<SILInstruction *> &endBorrowInsertPts) {
    SmallVector<EndApplyInst *, 1> endApplyInsts;
    SmallVector<AbortApplyInst *, 1> abortApplyInsts;
    BeginApply->getCoroutineEndPoints(endApplyInsts, abortApplyInsts,
                                      &EndBorrows);
    while (!endApplyInsts.empty()) {
      auto *endApply = endApplyInsts.pop_back_val();
      collectEndApply(endApply);
      endBorrowInsertPts.push_back(&*std::next(endApply->getIterator()));
    }
    while (!abortApplyInsts.empty()) {
      auto *abortApply = abortApplyInsts.pop_back_val();
      collectAbortApply(abortApply);
      endBorrowInsertPts.push_back(&*std::next(abortApply->getIterator()));
    }
    for (auto *eb : EndBorrows) {
      endBorrowInsertPts.push_back(&*std::next(eb->getIterator()));
    }

    // We may have a mark_dependence/mark_dependence_addr on the coroutine's
    // token. This is needed to represent lifetime dependence on values created
    // within the coroutine. Delete such mark_dependence instructions since the
    // dependencies on values created within the coroutine will be exposed after
    // inlining.
    if (BeginApply->getCalleeFunction()
            ->getLoweredFunctionType()
            ->hasLifetimeDependencies()) {
      SmallVector<SILInstruction *> toDelete;
      for (auto *tokenUser : BeginApply->getTokenResult()->getUsers()) {
        auto mdi = MarkDependenceInstruction(tokenUser);
        if (!mdi) {
          continue;
        }
        if (auto *valueMDI = dyn_cast<MarkDependenceInst>(*mdi)) {
          valueMDI->replaceAllUsesWith(valueMDI->getValue());
        }
        toDelete.push_back(*mdi);
      }

      for (auto *inst : toDelete) {
        inst->eraseFromParent();
      }
    }
  }

  // Split the basic block before the end/abort_apply. We will insert code
  // to jump to the resume/unwind blocks depending on the integer token
  // later. And the inlined resume/unwind return blocks will jump back to
  // the merge blocks.
  void collectEndApply(EndApplyInst *End) {
    assert(!EndApply);
    EndApply = End;
    EndApplyBB = EndApply->getParent();
    EndApplyReturnBB = EndApplyBB->split(SILBasicBlock::iterator(EndApply));
  }
  void collectAbortApply(AbortApplyInst *Abort) {
    assert(!AbortApply);
    AbortApply = Abort;
    AbortApplyBB = AbortApply->getParent();
    AbortApplyReturnBB = AbortApplyBB->split(SILBasicBlock::iterator(Abort));
  }

  /// Perform special processing for the given terminator if necessary.
  /// \p termLoc is the terminator's location, remapped into the caller.
  ///
  /// \return false to use the normal inlining logic
  bool processTerminator(
      TermInst *terminator, SILLocation termLoc, SILBasicBlock *returnToBB,
      llvm::function_ref<SILBasicBlock *(SILBasicBlock *)> remapBlock,
      llvm::function_ref<SILValue(SILValue)> getMappedValue) {
    // A yield branches to the begin_apply return block passing the yielded
    // results as branch arguments. Collect the yields target block for
    // resuming later. Pass an integer token to the begin_apply return block
    // to mark the yield we came from.
    if (auto *yield = dyn_cast<YieldInst>(terminator)) {
      assert(!HasYield);
      HasYield = true;

      // Pairwise replace the yielded values of the BeginApply with the
      // values that were yielded.
      auto calleeYields = yield->getYieldedValues();
      auto callerYields = BeginApply->getYieldedValues();
      assert(calleeYields.size() == callerYields.size());
      for (auto i : indices(calleeYields)) {
        auto remappedYield = getMappedValue(calleeYields[i]);
        // When owned values are yielded @guaranteed, the mapped value must be
        // borrowed and the result be substituted in place of the originally
        // yielded value.  Otherwise, there could be uses of the original value
        // which require an @guaranteed operand into which we'd be attempting to
        // substitute an @owned operand.
        if (calleeYields[i]->getOwnershipKind() == OwnershipKind::Owned &&
            !yield->getOperandRef(i).isConsuming() &&
            Builder->getFunction().hasOwnership()) {
          auto *bbi = Builder->createBeginBorrow(termLoc, remappedYield);
          guaranteedYields.push_back(bbi);
          remappedYield = bbi;
        }
        callerYields[i]->replaceAllUsesWith(remappedYield);
      }
      Builder->createBranch(termLoc, returnToBB);

      // Add branches at the resumption sites to the resume/unwind block.
      // These take the location and scope of the instruction they replace.
      if (EndApply) {
        SILBuilder endBuilder(EndApplyBB, Builder->getBuilderContext(),
                              EndApply->getDebugScope());
        auto resumeBB = remapBlock(yield->getResumeBB());
        for (auto *bbi : guaranteedYields) {
          endBuilder.createEndBorrow(EndApply->getLoc(), bbi);
        }
        endBuilder.createBranch(EndApply->getLoc(), resumeBB);
      }
      if (AbortApply) {
        SILBuilder abortBuilder(AbortApplyBB, Builder->getBuilderContext(),
                                AbortApply->getDebugScope());
        auto unwindBB = remapBlock(yield->getUnwindBB());
        UnwindEntryBB = unwindBB;
        for (auto *bbi : guaranteedYields) {
          abortBuilder.createEndBorrow(AbortApply->getLoc(), bbi);
        }
        abortBuilder.createBranch(AbortApply->getLoc(), unwindBB);
      }
      return true;
    }

    // 'return' and 'unwind' instructions turn into branches to the
    // end_apply/abort_apply return blocks, respectively.  If those blocks
    // are null, it's because there weren't any of the corresponding
    // instructions in the caller.  That means this entire path is
    // unreachable.
    //
    // A coroutine that runs to completion even when aborted reaches 'return'
    // from its unwind path too.  If the caller only aborts, that is the only
    // way to reach a 'return'.  If the caller can do either, complete()
    // separates the paths.
    if (isa<ReturnInst>(terminator) || isa<UnwindInst>(terminator)) {
      ReturnInst *retInst = dyn_cast<ReturnInst>(terminator);
      auto *returnBB = retInst ? EndApplyReturnBB : AbortApplyReturnBB;
      if (retInst && !EndApplyReturnBB)
        returnBB = AbortApplyReturnBB;
      if (retInst && EndApply)
        EndApply->replaceAllUsesWith(getMappedValue(retInst->getOperand()));
      if (returnBB) {
        Builder->createBranch(termLoc, returnBB);
      } else {
        Builder->createUnreachable(termLoc);
      }

      return true;
    }

    assert(!isa<ThrowInst>(terminator) &&
           "Unexpected throw instruction in yield_once function");

    // Otherwise, we just map the instruction normally.
    return false;
  }

  /// Collect the inlined blocks reachable from \p entryBB without passing
  /// through the end_apply or abort_apply continuations.  Returns whether the
  /// end_apply's continuation is reachable.
  bool collectInlinedRegion(SILBasicBlock *entryBB,
                            SmallPtrSetImpl<SILBasicBlock *> &region) {
    SmallVector<SILBasicBlock *, 8> worklist{entryBB};
    region.insert(entryBB);
    bool reachesEndApply = false;
    while (!worklist.empty()) {
      auto *bb = worklist.pop_back_val();
      for (auto *succ : bb->getSuccessorBlocks()) {
        if (succ == EndApplyReturnBB) {
          reachesEndApply = true;
          continue;
        }
        if (succ == AbortApplyReturnBB)
          continue;
        if (region.insert(succ).second)
          worklist.push_back(succ);
      }
    }
    return reachesEndApply;
  }

  /// If the inlined unwind path reaches the end_apply's continuation (because
  /// the callee runs to completion even when aborted), give the unwind path
  /// its own copy of that code, which continues after the abort_apply.
  void separateUnwindPath() {
    SmallPtrSet<SILBasicBlock *, 8> unwindPath;
    if (!collectInlinedRegion(UnwindEntryBB, unwindPath))
      return;

    auto *originalUnwindEntryBB = UnwindEntryBB;
    InlinedUnwindPathCloner cloner(*EndApplyBB->getParent(), EndApplyReturnBB,
                                   AbortApplyReturnBB);
    UnwindEntryBB = cloner.clone(originalUnwindEntryBB);
    auto *abortBranch = cast<BranchInst>(AbortApplyBB->getTerminator());
    SILBuilderWithScope(abortBranch)
        .createBranch(abortBranch->getLoc(), UnwindEntryBB);
    abortBranch->eraseFromParent();

    // Remove what is no longer reachable of the original unwind path.  Some of
    // it may still be reachable: where it joins the resume path, or from code
    // before the yield (e.g. a shared trap).
    SmallVector<SILBasicBlock *, 8> worklist{originalUnwindEntryBB};
    while (!worklist.empty()) {
      auto *bb = worklist.pop_back_val();
      if (!unwindPath.count(bb) || !bb->pred_empty())
        continue;
      unwindPath.erase(bb);
      SmallVector<SILBasicBlock *, 4> succs(bb->getSuccessorBlocks().begin(),
                                            bb->getSuccessorBlocks().end());
      bb->removeDeadBlock();
      worklist.append(succs.begin(), succs.end());
    }
  }

  /// Complete the begin_apply-specific inlining work. Delete vestiges of the
  /// apply site except the callee value. Return a valid iterator after the
  /// original begin_apply.
  void complete(ArrayRef<SILValue> valuesToComplete, SILPassManager *pm) {
    // If there was no yield in the coroutine, then control never reaches
    // the end of the begin_apply, so all the downstream code is unreachable.
    // Make sure the function is well-formed, since we otherwise rely on
    // having visited a yield instruction.
    if (!HasYield) {
      // Make sure the split resumption blocks have terminators.
      if (EndApplyBB) {
        SILBuilder(EndApplyBB, Builder->getBuilderContext(),
                   EndApply->getDebugScope())
            .createUnreachable(EndApply->getLoc());
      }
      if (AbortApplyBB) {
        SILBuilder(AbortApplyBB, Builder->getBuilderContext(),
                   AbortApply->getDebugScope())
            .createUnreachable(AbortApply->getLoc());
      }

      // Replace all the yielded values in the callee with undef.
      for (auto calleeYield : BeginApply->getYieldedValues()) {
        calleeYield->replaceAllUsesWith(SILUndef::get(calleeYield));
      }

      if (EndApply)
        EndApply->replaceAllUsesWith(SILUndef::get(EndApply));
    }

    // Remove the resumption sites.
    if (EndApply) {
      // All potential users of end_apply should've been replaced above. The
      // only case where we might end with more users is when end_apply itself
      // is unreachable. Make sure the function is well-formed and replace the
      // results with undef.
      if (!EndApply->use_empty())
        EndApply->replaceAllUsesWith(SILUndef::get(EndApply));

      EndApply->eraseFromParent();
    }

    if (AbortApply)
      AbortApply->eraseFromParent();

    if (auto allocation = BeginApply->getCalleeAllocationResult()) {
      SmallVector<SILInstruction *, 4> users(allocation->getUsers());
      for (auto *user : users) {
        auto *dsi = cast<DeallocStackInst>(user);
        dsi->eraseFromParent();
      }
    }

    llvm::SmallVector<SILInstruction *, 2> endBorrowInsts;
    for (EndBorrowInst *endBorrow : EndBorrows) {
      endBorrowInsts.push_back(endBorrow);
    }

    // Complete lifetimes of all inlined values at the point where the `begin_apply`
    // is ended with an `end_borrow`.
    // See `SILInlineCloner::valuesToComplete`.
    //
    // guaranteedYields (begin_borrow instructions for owned values yielded
    // @guaranteed) are appended after all cloned values. completeLifetimes
    // processes the list in reverse, so guaranteedYields are completed first
    // (inserting end_borrow just before the dead-end point), and the owned
    // bases are completed second (inserting destroy_value [dead_end] after the
    // end_borrows).  This preserves the required borrow-before-destroy order.
    llvm::SmallVector<SILValue, 32> allValuesToComplete(valuesToComplete.begin(),
                                                        valuesToComplete.end());
    for (auto *bbi : guaranteedYields)
      allValuesToComplete.push_back(bbi);

    completeLifetimes(pm, ArrayRef(allValuesToComplete), ArrayRef(endBorrowInsts));

    for (EndBorrowInst *endBorrow : EndBorrows) {
      endBorrow->eraseFromParent();
    }

    // Done last, after lifetime completion, so that no value it removes is
    // still waiting to be completed.  The copy it makes is complete already.
    if (HasYield && EndApply && AbortApply)
      separateUnwindPath();

    assert(!BeginApply->hasUsesOfAnyResult());
  }
};

} // end anonymous namespace

namespace swift {
class SILInlineCloner
    : public TypeSubstCloner<SILInlineCloner> {
  friend class SILInstructionVisitor<SILInlineCloner>;
  friend class SILCloner<SILInlineCloner>;
  using SuperTy = TypeSubstCloner<SILInlineCloner>;
  using InlineKind = SILInliner::InlineKind;

  SILOptFunctionBuilder &FuncBuilder;
  InlineKind IKind;

  // The original, noninlined apply site. These become invalid after fixUp,
  // which is called as the last step in SILCloner::cloneFunctionBody.
  FullApplySite Apply;
  std::optional<BeginApplySite> BeginApply;

  InstructionDeleter &deleter;

  /// The location representing the inlined instructions.
  ///
  /// This location wraps the call site AST node that is being inlined.
  /// Alternatively, it can be the SIL file location of the call site (in case
  /// of SIL-to-SIL transformations).
  SILLocation Loc;
  const SILDebugScope *CallSiteScope = nullptr;
  llvm::SmallDenseMap<const SILDebugScope *, const SILDebugScope *, 8>
      InlinedScopeCache;

  // If an inlined `begin_apply` has some `end_borrow` scope-ending uses, all
  // values of the inlined function must be completed, because such an
  // `end_borrow` is effectively like an `unreachable` which cuts off the
  // control flow at the `yield`. In other words: the continuation of the co-
  // routine is not executed and we need to complete lifetimes which begin
  // before the yield.
  llvm::SmallVector<SILValue, 16> valuesToComplete;

  // The borrow scopes that enclose the inlined result of a borrow accessor,
  // ordered from inner to outer.
  SmallVector<SILValue, 4> resultEnclosingScopes;

  // The caller's uses of the address result of a borrow or mutate accessor,
  // after which the inliner ends resultEnclosingScopes.
  SmallVector<Operand *, 8> addressResultUses;

  // Block in the original caller serving as the successor of the inlined
  // control path.
  SILBasicBlock *ReturnToBB = nullptr;

public:
  SILInlineCloner(SILFunction *CalleeFunction, FullApplySite Apply,
                  SILOptFunctionBuilder &FuncBuilder, InlineKind IKind,
                  SubstitutionMap ApplySubs, InstructionDeleter &deleter);

  SILFunction *getCalleeFunction() const { return &Original; }

  /// Collects the uses of the address result after which the inliner ends the
  /// scope of self or the callee's return_borrow scopes. Returns false if the
  /// result escapes.
  bool findScopedAddressResultUses();

  void cloneInline(ArrayRef<SILValue> AppliedArgs);

protected:
  void mapValue(SILValue origValue, SILValue mappedValue) {
    if (BeginApply.has_value() && BeginApply->needCompleteValues() &&
        (mappedValue->getOwnershipKind() != OwnershipKind::None ||
         isa<BeginAccessInst>(mappedValue) ||
         isa<StoreBorrowInst>(mappedValue))) {
      valuesToComplete.push_back(mappedValue);
    }
    SuperTy::mapValue(origValue, mappedValue);
  }

  SILValue borrowFunctionArgument(SILValue callArg, unsigned index);
  SILValue moveFunctionArgument(SILValue callArg, unsigned index);

  void visitDebugValueInst(DebugValueInst *Inst);
  void visitHopToExecutorInst(HopToExecutorInst *Inst);

  void visitTerminator(SILBasicBlock *BB);

  /// This hook is called after either of the top-level visitors:
  /// cloneReachableBlocks or cloneSILFunction.
  ///
  /// After `preFixUp` is called `commonFixUp` will be called.
  void preFixUp(SILFunction *calleeFunction);

  /// After postFixUp, the SIL must be valid and semantically equivalent to the
  /// SIL before cloning.
  void postFixUp(SILFunction *calleeFunction);

  /// Replace the borrow scope of an inlined borrow accessor's result with the
  /// scopes enclosing the callee's returned value.
  void fixupBorrowAccessorGuaranteedResult();

  /// End the scopes enclosing the address result of an inlined borrow or mutate
  /// accessor after the caller's uses of the result.
  void fixupBorrowMutateAccessorAddressResult();

  const SILDebugScope *getOrCreateInlineScope(const SILDebugScope *DS);

  void postProcess(SILInstruction *Orig, SILInstruction *Cloned) {
    // We just updated the debug scope information. Intentionally
    // don't call SILClonerWithScopes<SILInlineCloner>::postProcess().
    SILCloner<SILInlineCloner>::postProcess(Orig, Cloned);
  }

  SILLocation remapLocation(SILLocation InLoc) {
    // For performance inlining return the original location.
    if (IKind == InlineKind::PerformanceInline ||
        IKind == InlineKind::InlineAlwaysInline)
      return InLoc;
    // Inlined location wraps the call site that is being inlined, regardless of
    // the input location.
    return Loc;
  }

  const SILDebugScope *remapScope(const SILDebugScope *DS) {
    if (IKind == InlineKind::MandatoryInline)
      // Transparent functions are absorbed into the call
      // site. No soup, err, debugging for you!
      return CallSiteScope;
    else
      // Create an inlined version of the scope.
      return getOrCreateInlineScope(DS);
  }
};
} // namespace swift

SILBasicBlock *
SILInliner::inlineFunction(SILFunction *calleeFunction, FullApplySite apply,
                           ArrayRef<SILValue> appliedArgs) {
  PrettyStackTraceSILFunction calleeTraceRAII("inlining", calleeFunction);
  PrettyStackTraceSILFunction callerTraceRAII("...into", apply.getFunction());
  assert(canInlineApplySite(apply)
         && "Asked to inline function that is unable to be inlined?!");

  SILInlineCloner cloner(calleeFunction, apply, FuncBuilder, IKind, ApplySubs,
                         deleter);
  if (!cloner.findScopedAddressResultUses()) {
    return nullptr;
  }
  cloner.cloneInline(appliedArgs);
  return cloner.getLastClonedBB();
}

SILBasicBlock *
SILInliner::inlineFullApply(FullApplySite apply,
                            SILInliner::InlineKind inlineKind,
                            SILOptFunctionBuilder &funcBuilder,
                            InstructionDeleter &deleter) {
  assert(apply.canOptimize());
  assert(!apply.getFunction()->hasOwnership() ||
         apply.getReferencedFunctionOrNull()->hasOwnership());

  SmallVector<SILValue, 8> appliedArgs;
  for (const auto arg : apply.getArguments())
    appliedArgs.push_back(arg);

  SILInliner Inliner(funcBuilder, deleter, inlineKind, apply.getSubstitutionMap());
  return Inliner.inlineFunction(apply.getReferencedFunctionOrNull(), apply,
                                appliedArgs);
}

static SILLocation selectLoc(bool mandatory, SILLocation orig) {
  // Compute the SILLocation which should be used by all the inlined
  // instructions.
  if (mandatory)
    return MandatoryInlinedLocation(orig);
  else {
    return InlinedLocation(orig);
  }
}

SILInlineCloner::SILInlineCloner(SILFunction *calleeFunction,
                                 FullApplySite apply,
                                 SILOptFunctionBuilder &funcBuilder,
                                 InlineKind inlineKind,
                                 SubstitutionMap applySubs,
                                 InstructionDeleter &deleter)
    : SuperTy(*apply.getFunction(), *calleeFunction, applySubs,
              /*DT=*/nullptr, /*Inlining=*/true),
      FuncBuilder(funcBuilder), IKind(inlineKind), Apply(apply),
      deleter(deleter), Loc(selectLoc(inlineKind == InlineKind::MandatoryInline,
                                      apply.getLoc())) {

  SILFunction &F = getBuilder().getFunction();
  assert(apply.getFunction() && apply.getFunction() == &F
         && "Inliner called on apply instruction in wrong function?");
  assert(((calleeFunction->getRepresentation()
               != SILFunctionTypeRepresentation::ObjCMethod
           && calleeFunction->getRepresentation()
                  != SILFunctionTypeRepresentation::CFunctionPointer)
          || IKind == InlineKind::PerformanceInline)
         && "Cannot inline Objective-C methods or C functions in mandatory "
            "inlining");

  auto applyScope = apply.getDebugScope();
  // FIXME: Turn this into an assertion instead.
  if (!applyScope)
    applyScope = apply.getFunction()->getDebugScope();

  if (IKind == InlineKind::MandatoryInline) {
    // Mandatory inlining: every instruction inherits scope/location
    // from the call site.
    CallSiteScope = applyScope;
  } else {
    // Performance inlining. Construct a proper inline scope pointing
    // back to the call site.
    CallSiteScope = new (F.getModule()) SILDebugScope(
        apply.getLoc(), nullptr, applyScope, applyScope->InlinedCallSite);
  }
  assert(CallSiteScope && "call site has no scope");
  assert(CallSiteScope->getParentFunction() == &F);

  // Set up the coroutine-specific inliner if applicable.
  BeginApply = BeginApplySite::get(apply, &getBuilder());
}

// Clone the entire callee function into the caller function at the apply site.
// Delete the original apply and all dead arguments except the callee.
void SILInlineCloner::cloneInline(ArrayRef<SILValue> AppliedArgs) {
  assert(getCalleeFunction()->getArguments().size() == AppliedArgs.size()
         && "Unexpected number of callee arguments.");

  getBuilder().setInsertionPoint(Apply.getInstruction());

  SmallVector<SILValue, 4> entryArgs;
  entryArgs.reserve(AppliedArgs.size());

  auto calleeConv = getCalleeFunction()->getConventions();
  SmallBitVector borrowedArgs(AppliedArgs.size());
  SmallBitVector copiedArgs(AppliedArgs.size());
  SmallBitVector inCxxArgs(AppliedArgs.size());
  if (!Apply->getFunction()->hasOwnership()) {

    for (auto p : llvm::enumerate(AppliedArgs)) {
      SILValue callArg = p.value();
      entryArgs.push_back(callArg);
    }
  } else {
    for (auto p : llvm::enumerate(AppliedArgs)) {
      SILValue callArg = p.value();
      SWIFT_DEFER { entryArgs.push_back(callArg); };
      unsigned idx = p.index();
      if (idx >= calleeConv.getSILArgIndexOfFirstParam()) {
        auto paramInfo = calleeConv.getParamInfoForSILArg(idx);
        // An @in_cxx argument is destroyed by the caller after the call.
        if (paramInfo.getConvention() == ParameterConvention::Indirect_In_CXX) {
          inCxxArgs[idx] = true;
        }

        if (callArg->getType().isAddress()) {
          // If lexical lifetimes are enabled, any alloc_stacks in the caller
          // that are passed to the callee being inlined (except mutating
          // exclusive accesses) need to be promoted to be lexical.  Otherwise,
          // destroy_addrs could be hoisted through the body of the newly
          // inlined function without regard to the deinit barriers it contains.
          //
          // TODO: [begin_borrow_addr] Instead of marking the alloc_stack as a
          //       whole lexical, just mark the inlined range lexical via
          //       begin_borrow_addr [lexical]/end_borrow_addr just as is done
          //       with values.
          auto &module = Apply.getFunction()->getModule();
          auto enableLexicalLifetimes =
              module.getASTContext().SILOpts.supportsLexicalLifetimes(module);
          if (!enableLexicalLifetimes)
            continue;

          if (!Original.isDeinitBarrier())
            continue;

          // Exclusive mutating accesses don't entail a lexical scope.
          if (paramInfo.getConvention() == ParameterConvention::Indirect_Inout)
            continue;

          auto storage = AccessStorageWithBase::compute(callArg);
          if (auto *asi = dyn_cast_or_null<AllocStackInst>(storage.base))
            asi->setIsLexical();
        } else {
          // Insert begin/end borrow for guaranteed arguments.
          if (paramInfo.isGuaranteedInCaller()) {
            if (SILValue newValue = borrowFunctionArgument(callArg, idx)) {
              callArg = newValue;
              borrowedArgs[idx] = true;
            }
          } else if (paramInfo.isConsumedInCaller()) {
            if (SILValue newValue = moveFunctionArgument(callArg, idx)) {
              callArg = newValue;
            }
          }
        }
      }
    }
  }

  // Create the return block and set ReturnToBB for use in visitTerminator
  // callbacks.
  SILBasicBlock *callerBlock = Apply.getParent();
  SmallVector<SILInstruction *, 1> endBorrowInsertPts;

  switch (Apply.getKind()) {
  case FullApplySiteKind::ApplyInst: {
    auto *AI = dyn_cast<ApplyInst>(Apply);

    // Split the BB and do NOT create a branch between the old and new
    // BBs; we will create the appropriate terminator manually later.
    ReturnToBB =
        callerBlock->split(std::next(Apply.getInstruction()->getIterator()));
    endBorrowInsertPts.push_back(&*ReturnToBB->begin());

    auto resultOwnership = OwnershipKind::Owned;

    if (AI->hasGuaranteedResult()) {
      resultOwnership = AI->getOwnershipKind();
    } else if (AI->hasAddressResult()) {
      resultOwnership = OwnershipKind::None;
    }

    // Create an argument on the return-to BB representing the returned value.
    auto *retArg =
        ReturnToBB->createPhiArgument(AI->getType(), resultOwnership);
    // Replace all uses of the ApplyInst with the new argument.
    AI->replaceAllUsesWith(retArg);
    break;
  }
  case FullApplySiteKind::BeginApplyInst: {
    ReturnToBB =
        callerBlock->split(std::next(Apply.getInstruction()->getIterator()));
    // For begin_apply, we insert the end_borrow in the end_apply, abort_apply
    // blocks to ensure that our borrowed values live over both the body and
    // resume block of our coroutine.
    BeginApply->preprocess(ReturnToBB, endBorrowInsertPts);
    break;
  }
  case FullApplySiteKind::TryApplyInst: {
    auto *tai = cast<TryApplyInst>(Apply);
    ReturnToBB = tai->getNormalBB();
    endBorrowInsertPts.push_back(&*ReturnToBB->begin());
    endBorrowInsertPts.push_back(&*tai->getErrorBB()->begin());
    break;
  }
  case FullApplySiteKind::TryBeginApplyInst:
    llvm_unreachable("try_begin_apply cannot be inlined");
  }

  // Then insert end_borrow in our end borrow block and in the throw
  // block if we have one.
  if (borrowedArgs.any()) {
    // The scope of a borrow accessor's result is nested in the borrow scope of
    // its self argument, so self is ended with the result, as the outermost
    // enclosing scope. The address result of a borrow or mutate accessor is an
    // interior pointer of its object self, so the same applies.
    std::optional<unsigned> selfIndex;
    if (auto *ai = dyn_cast<ApplyInst>(Apply.getInstruction())) {
      if (auto *selfOperand = ai->getSelfObjectOfBorrowMutateAccessorResult()) {
        selfIndex = Apply.getAppliedArgIndex(*selfOperand);
      }
    }
    for (unsigned i : indices(AppliedArgs)) {
      if (!borrowedArgs.test(i)) {
        continue;
      }
      if (i == selfIndex) {
        resultEnclosingScopes.push_back(entryArgs[i]);
        continue;
      }
      for (auto *insertPt : endBorrowInsertPts) {
        SILBuilderWithScope returnBuilder(insertPt, getBuilder());
        returnBuilder.createEndBorrow(Apply.getArgumentLoc(i), entryArgs[i]);
      }
    }
  }

  if (inCxxArgs.any()) {
    for (unsigned i : indices(AppliedArgs)) {
      if (!inCxxArgs.test(i)) {
        continue;
      }

      for (auto *insertPt : endBorrowInsertPts) {
        SILBuilderWithScope returnBuilder(insertPt->getParent()->begin(),
                                          getBuilder());
        returnBuilder.emitDestroyOperation(Apply.getArgumentLoc(i),
                                           entryArgs[i]);
      }
    }
  }

  // Visit original BBs in depth-first preorder, starting with the
  // entry block, cloning all instructions and terminators.
  cloneFunctionBody(getCalleeFunction(), callerBlock, entryArgs);

  // For non-throwing applies, the inlined body now unconditionally branches to
  // the returned-to-code, which was previously part of the call site's basic
  // block. We could trivially merge these blocks now, however, this would be
  // quadratic: O(num-calls-in-block * num-instructions-in-block). Also,
  // guaranteeing that caller instructions following the inlined call are in a
  // separate block gives the inliner control over revisiting only the inlined
  // instructions.
  //
  // Once all calls in a function are inlined, unconditional branches are
  // eliminated by mergeBlocks.
}

void SILInlineCloner::visitTerminator(SILBasicBlock *BB) {
  TermInst *Terminator = BB->getTerminator();
  // Coroutine terminators need special handling.
  if (BeginApply) {
    if (BeginApply->processTerminator(
            Terminator, getOpLocation(Terminator->getLoc()), ReturnToBB,
            [=](SILBasicBlock *Block) -> SILBasicBlock * {
              return this->remapBasicBlock(Block);
            },
            [=](SILValue Val) -> SILValue {
              return this->getMappedValue(Val);
            }))
      return;
  }

  // Modify return terminators to branch to the return-to BB, rather
  // than trying to clone the ReturnInst.
  if (auto *RI = dyn_cast<ReturnInst>(Terminator)) {
    auto returnedValue = getMappedValue(RI->getOperand());
    getBuilder().createBranch(getOpLocation(RI->getLoc()), ReturnToBB,
                              returnedValue);
    return;
  }

  // Handle return_borrow terminators: branch to the return-to BB with the
  // mapped return value, and collect the mapped enclosing values so we can
  // insert end_borrow for them at the result's lifetime boundary.
  if (auto *RBI = dyn_cast<ReturnBorrowInst>(Terminator)) {
    auto returnedValue = getMappedValue(RBI->getReturnValue());
    // Collect the mapped enclosing values.
    SmallVector<SILValue, 4> calleeScopes;
    for (auto enclosingValue : RBI->getEnclosingValues()) {
      calleeScopes.push_back(getMappedValue(enclosingValue));
    }
    resultEnclosingScopes.insert(resultEnclosingScopes.begin(),
                                 calleeScopes.begin(), calleeScopes.end());
    getBuilder().createBranch(getOpLocation(RBI->getLoc()), ReturnToBB,
                              returnedValue);
    return;
  }

  // Modify throw terminators to branch to the error-return BB, rather than
  // trying to clone the ThrowInst.
  if (auto *TI = dyn_cast<ThrowInst>(Terminator)) {
    SILLocation Loc = getOpLocation(TI->getLoc());
    switch (Apply.getKind()) {
    case FullApplySiteKind::ApplyInst:
      assert(cast<ApplyInst>(Apply)->isNonThrowing()
             && "apply of a function with error result must be non-throwing");
      getBuilder().createUnreachable(Loc);
      return;
    case FullApplySiteKind::BeginApplyInst:
      assert(cast<BeginApplyInst>(Apply)->isNonThrowing()
             && "apply of a function with error result must be non-throwing");
      getBuilder().createUnreachable(Loc);
      return;
    case FullApplySiteKind::TryBeginApplyInst:
      llvm_unreachable("try_begin_apply cannot be inlined");
    case FullApplySiteKind::TryApplyInst:
      auto tryAI = cast<TryApplyInst>(Apply);
      auto returnedValue = getMappedValue(TI->getOperand());
      getBuilder().createBranch(Loc, tryAI->getErrorBB(), returnedValue);
      return;
    }
  }

  // Modify throw_addr terminators to branch to the error-return BB, rather than
  // trying to clone the ThrowAddrInst.
  if (auto *TAI = dyn_cast<ThrowAddrInst>(Terminator)) {
    SILLocation Loc = getOpLocation(TAI->getLoc());
    switch (Apply.getKind()) {
    case FullApplySiteKind::ApplyInst:
      assert(cast<ApplyInst>(Apply)->isNonThrowing()
             && "apply of a function with error result must be non-throwing");
      getBuilder().createUnreachable(Loc);
      return;
    case FullApplySiteKind::BeginApplyInst:
      assert(cast<BeginApplyInst>(Apply)->isNonThrowing()
             && "apply of a function with error result must be non-throwing");
      getBuilder().createUnreachable(Loc);
      return;
    case FullApplySiteKind::TryBeginApplyInst:
      llvm_unreachable("try_begin_apply cannot be inlined");
    case FullApplySiteKind::TryApplyInst:
      auto tryAI = cast<TryApplyInst>(Apply);
      getBuilder().createBranch(Loc, tryAI->getErrorBB());
      return;
    }
  }

  // Otherwise use normal visitor, which clones the existing instruction
  // but remaps basic blocks and values.
  visit(Terminator);
}

void SILInlineCloner::preFixUp(SILFunction *calleeFunction) {
  // "Completing" the BeginApply only fixes the end of the apply scope. The
  // begin_apply itself lingers.
  if (BeginApply)
    BeginApply->complete(valuesToComplete, &FuncBuilder.getPassManager());

  auto *ai = dyn_cast<ApplyInst>(Apply.getInstruction());
  if (ai && BorrowedValue(ai)) {
    fixupBorrowAccessorGuaranteedResult();
  } else if (ai && ai->hasAddressResult() && !resultEnclosingScopes.empty()) {
    fixupBorrowMutateAccessorAddressResult();
  }
}

///  After inlining the borrow accessor, fixup the enclosing scopes specified
///  by the callee's return_borrow and the scope inserted for self:
///    - At each end_borrow of the result, end the enclosing scopes.
///    - If the caller returns the result in a return_borrow, update the
///    return_borrow's enclosing scopes.
///    - If the caller uses the result in the enclosing scopes of a
///    return_borrow, replace the result with enclosing scopes.
void SILInlineCloner::fixupBorrowAccessorGuaranteedResult() {
  assert(ReturnToBB && "Expected ReturnToBB for borrow accessor inlining");
  auto *resultArg = cast<SILPhiArgument>(ReturnToBB->getArgument(0));
  if (ReturnToBB->pred_empty()) {
    // The callee does not return, so the uses of the result are unreachable.
    return;
  }
  auto *returnBB = ReturnToBB->getSinglePredecessorBlock();
  ASSERT(returnBB && "a function has a single return block");
  auto *returnBranch = cast<BranchInst>(returnBB->getTerminator());
  SILValue calleeReturnValue = returnBranch->getArg(0);

  SmallVector<EndBorrowInst *, 4> callerEndBorrows;
  ReturnBorrowInst *callerReturnBorrow = nullptr;
  for (auto *use : resultArg->getConsumingUses()) {
    auto *user = use->getUser();
    if (auto *endBorrow = dyn_cast<EndBorrowInst>(user)) {
      callerEndBorrows.push_back(endBorrow);
      continue;
    }
    ASSERT(!callerReturnBorrow);
    callerReturnBorrow = cast<ReturnBorrowInst>(user);
  }

  // End the callee's enclosing scopes at the caller's end_borrows of the
  // result.
  for (SILValue scope : resultEnclosingScopes) {
    for (auto *endBorrow : callerEndBorrows) {
      SILBuilderWithScope(endBorrow, getBuilder())
          .createEndBorrow(endBorrow->getLoc(), scope);
    }
  }

  // Delete the caller's end_borrows of the borrow accessor result.
  for (auto *endBorrow : callerEndBorrows) {
    endBorrow->eraseFromParent();
  }

  // When the caller has a return_borrow, replace the inlined callee's result in
  // its return_borrow scopes with the callee's enclosing scopes, and a returned
  // result with the callee's returned value.
  if (callerReturnBorrow) {
    SmallVector<SILValue, 4> newEnclosingValues;
    for (SILValue value : callerReturnBorrow->getEnclosingValues()) {
      if (value == resultArg) {
        newEnclosingValues.append(resultEnclosingScopes.begin(),
                                  resultEnclosingScopes.end());
        continue;
      }
      newEnclosingValues.push_back(value);
    }

    SILValue callerReturnValue = callerReturnBorrow->getReturnValue();
    SILBuilderWithScope builder(callerReturnBorrow, getBuilder());
    builder.createReturnBorrow(
        callerReturnBorrow->getLoc(),
        callerReturnValue == resultArg ? calleeReturnValue : callerReturnValue,
        newEnclosingValues);
    callerReturnBorrow->eraseFromParent();
  }

  // Remove the result phi.
  resultArg->replaceAllUsesWith(calleeReturnValue);
  erasePhiArgument(ReturnToBB, 0, /*cleanupDeadPhiOps=*/false);
}

/// After inlining a borrow or mutate accessor with an address result, end the
/// scopes enclosing the result: the scopes of the callee's return_borrow and
/// the borrow inserted for an owned object self.
///    - If the caller returns the result in a return_borrow, add the scopes to
///    the return_borrow's enclosing scopes.
///    - If the caller returns the result in a return, replace it with a
///    return_borrow from the scopes.
///    - Otherwise, end the scopes after the last uses of the result.
void SILInlineCloner::fixupBorrowMutateAccessorAddressResult() {
  assert(ReturnToBB && "Expected ReturnToBB for accessor inlining");
  auto *resultArg = cast<SILPhiArgument>(ReturnToBB->getArgument(0));
  if (ReturnToBB->pred_empty()) {
    // The callee does not return, so the uses of the result are unreachable.
    return;
  }
  auto *returnBB = ReturnToBB->getSinglePredecessorBlock();
  ASSERT(returnBB && "a function has a single return block");
  auto *returnBranch = cast<BranchInst>(returnBB->getTerminator());
  SILValue calleeResult = returnBranch->getArg(0);

  ReturnBorrowInst *callerReturnBorrow = nullptr;
  ReturnInst *callerReturn = nullptr;
  for (auto *use : addressResultUses) {
    if (auto *rbi = dyn_cast<ReturnBorrowInst>(use->getUser())) {
      callerReturnBorrow = rbi;
      break;
    }
    if (auto *ri = dyn_cast<ReturnInst>(use->getUser())) {
      callerReturn = ri;
      break;
    }
  }

  if (callerReturnBorrow) {
    // An address result is not an enclosing value. The callee's scopes are
    // nested in the caller's scopes.
    SmallVector<SILValue, 4> enclosingValues(resultEnclosingScopes);
    llvm::append_range(enclosingValues,
                       callerReturnBorrow->getEnclosingValues());
    SILBuilderWithScope builder(callerReturnBorrow, getBuilder());
    builder.createReturnBorrow(callerReturnBorrow->getLoc(),
                               callerReturnBorrow->getReturnValue(),
                               enclosingValues);
    callerReturnBorrow->eraseFromParent();
  } else if (callerReturn) {
    SILBuilderWithScope builder(callerReturn, getBuilder());
    builder.createReturnBorrow(callerReturn->getLoc(),
                               callerReturn->getOperand(),
                               resultEnclosingScopes);
    callerReturn->eraseFromParent();
  } else {
    // End the scopes, inner first, at the liveness boundary.
    SmallVector<SILBasicBlock *, 8> discoveredBlocks;
    SSAPrunedLiveness liveness(Apply.getFunction(), &discoveredBlocks);
    liveness.initializeDef(resultArg);
    for (auto *use : addressResultUses) {
      liveness.updateForUse(use->getUser(), /*lifetimeEnding*/ false);
    }
    PrunedLivenessBoundary boundary;
    liveness.computeBoundary(boundary);
    boundary.visitInsertionPoints([&](SILBasicBlock::iterator insertPt) {
      SILBuilderWithScope builder(insertPt, getBuilder());
      for (SILValue scope : resultEnclosingScopes) {
        builder.createEndBorrow(RegularLocation::getAutoGeneratedLocation(),
                                scope);
      }
    });
  }

  // Remove the result phi.
  resultArg->replaceAllUsesWith(calleeResult);
  erasePhiArgument(ReturnToBB, 0, /*cleanupDeadPhiOps=*/false);
}

void SILInlineCloner::postFixUp(SILFunction *calleeFunction) {
  deleter.getCallbacks().notifyWillBeDeleted(Apply.getInstruction());
  deleter.forceDelete(Apply.getInstruction());
}

namespace {

enum class Scope : uint8_t {
  None,
  Bare,
  Lexical,
};
Scope scopeForArgument(Scope nonlexicalScope, SILValue callArg, unsigned index,
                       SILFunction *caller, SILFunction *callee) {
  if (!caller->hasOwnership()) {
    // The function isn't in OSSA.  Borrows/moves are not meaningful.
    return Scope::None;
  }

  auto &mod = caller->getModule();
  auto enableLexicalLifetimes =
      mod.getASTContext().SILOpts.supportsLexicalLifetimes(mod);
  SILFunctionArgument *argument =
      cast<SILFunctionArgument>(callee->getEntryBlock()->getArgument(index));
  if (!enableLexicalLifetimes) {
    // Lexical lifetimes are disabled.  Use the non-lexical scope:
    // - for borrows, do an ownership conversion.
    // - for moves, do nothing.
    return nonlexicalScope;
  }
  if (!argument->getLifetime().isLexical()) {
    // The same applies if lexical lifetimes are enabled but the function
    // argument is not lexical.  There is no lexical lifetime to maintain.  Use
    // the non-lexical scope.
    return nonlexicalScope;
  }
  // Lexical lifetimes are enabled and the function argument is lexical.
  // During inlining, we need to ensure that the lifetime is maintained.
  if (callArg->isLexical()) {
    // The caller's value is already lexical.  It will maintain the lifetime of
    // the argument.  Just do an ownership conversion if needed.
    return nonlexicalScope;
  }

  // Use non-lexical scope for functions returning @guaranteed results.
  // TODO: Represent the SILFunctionArgument of borrow accessors as non-lexical
  // during SILGen.
  if (callee->getConventions().hasGuaranteedResult()) {
    return nonlexicalScope;
  }

  // Lexical lifetimes are enabled, the function argument's lifetime is
  // lexical, but the caller's value is not lexical.  Extra care is required to
  // maintain the function argument's lifetime.  We need to add a lexical
  // scope.
  return Scope::Lexical;
}

/// The borrow scope which the inliner introduces for a guaranteed argument.
///
/// The "minimal" borrow scope:  Guaranteed values are valid operands to some
/// instructions that owned values are not.  If the caller's value is owned, it
/// must be converted (via a "bare" begin_borrow) to a guaranteed value so that
/// it can be used in place of the original guaranteed value in the
/// instructions that are being inlined.
Scope borrowScopeForArgument(SILValue callArg, unsigned index,
                             SILFunction *caller, SILFunction *callee) {
  auto scopeForOwnership = callArg->getOwnershipKind() == OwnershipKind::Owned
                               ? Scope::Bare
                               : Scope::None;
  return scopeForArgument(scopeForOwnership, callArg, index, caller, callee);
}

} // anonymous namespace

bool SILInlineCloner::findScopedAddressResultUses() {
  auto *ai = dyn_cast<ApplyInst>(Apply.getInstruction());
  if (!ai || !ai->hasAddressResult()) {
    return true;
  }
  SILFunction *callee = getCalleeFunction();
  bool hasSelfScope = false;
  if (auto *self = ai->getSelfObjectOfAddressBorrowMutateAccessorResult()) {
    hasSelfScope =
        borrowScopeForArgument(self->get(), Apply.getAppliedArgIndex(*self),
                               ai->getFunction(), callee) != Scope::None;
  }
  auto returnBB = callee->findReturnBB();
  bool hasCalleeScopes = false;
  if (returnBB != callee->end()) {
    if (auto *rbi = dyn_cast<ReturnBorrowInst>(returnBB->getTerminator())) {
      hasCalleeScopes = !rbi->getEnclosingValues().empty();
    }
  }
  if (!hasSelfScope && !hasCalleeScopes) {
    return true;
  }
  return findTransitiveUsesForAddress(ai, &addressResultUses) ==
         AddressUseKind::NonEscaping;
}

SILValue SILInlineCloner::borrowFunctionArgument(SILValue callArg,
                                                 unsigned index) {
  auto scope = borrowScopeForArgument(callArg, index, Apply.getFunction(),
                                      getCalleeFunction());
  IsLexical_t isLexical;
  switch (scope) {
  case Scope::None:
    return SILValue();
  case Scope::Bare:
    isLexical = IsNotLexical;
    break;
  case Scope::Lexical:
    isLexical = IsLexical;
    break;
  }
  SILBuilderWithScope beginBuilder(Apply.getInstruction(), getBuilder());
  return beginBuilder.createBeginBorrow(Apply.getArgumentLoc(index), callArg,
                                        isLexical);
}

SILValue SILInlineCloner::moveFunctionArgument(SILValue callArg,
                                               unsigned index) {
  auto scope = scopeForArgument(Scope::None, callArg, index,
                                Apply.getFunction(), getCalleeFunction());
  IsLexical_t isLexical;
  switch (scope) {
  case Scope::None:
    return SILValue();
  case Scope::Bare:
    assert(false && "Non-lexical move produced during inlining!?");
    isLexical = IsNotLexical;
    break;
  case Scope::Lexical:
    isLexical = IsLexical;
    break;
  }
  SILBuilderWithScope beginBuilder(Apply.getInstruction(), getBuilder());
  return beginBuilder.createMoveValue(Apply.getArgumentLoc(index), callArg,
                                      isLexical);
}

void SILInlineCloner::visitDebugValueInst(DebugValueInst *Inst) {
  // The mandatory inliner drops debug_value instructions when inlining, as if
  // it were a "nodebug" function in C.
  if (IKind == InlineKind::MandatoryInline) return;

  return SILCloner<SILInlineCloner>::visitDebugValueInst(Inst);
}

void SILInlineCloner::visitHopToExecutorInst(HopToExecutorInst *Inst) {
  // Drop hop_to_executor in non async functions.
  if (!Apply.getFunction()->isAsync()) {
    assert(Apply.isNonAsync());
    return;
  }

  return SILCloner<SILInlineCloner>::visitHopToExecutorInst(Inst);
}

const SILDebugScope *
SILInlineCloner::getOrCreateInlineScope(const SILDebugScope *CalleeScope) {
  if (!CalleeScope)
    return CallSiteScope;
  auto it = InlinedScopeCache.find(CalleeScope);
  if (it != InlinedScopeCache.end())
    return it->second;

  auto &M = getBuilder().getModule();
  auto InlinedAt =
      getOrCreateInlineScope(CalleeScope->InlinedCallSite);

  auto *ParentFunction = dyn_cast<SILFunction *>(CalleeScope->Parent);
  if (ParentFunction)
    ParentFunction = remapParentFunction(
        FuncBuilder, M, ParentFunction, SubsMap,
        getCalleeFunction()->getLoweredFunctionType()
                           ->getInvocationGenericSignature(),
        ForInlining);

  auto *ParentScope = dyn_cast<const SILDebugScope *>(CalleeScope->Parent);
  auto *InlinedScope = new (M) SILDebugScope(
      CalleeScope->Loc, ParentFunction,
      ParentScope ? getOrCreateInlineScope(ParentScope) : nullptr, InlinedAt);
  InlinedScopeCache.insert({CalleeScope, InlinedScope});
  return InlinedScope;
}

//===----------------------------------------------------------------------===//
//                                 Cost Model
//===----------------------------------------------------------------------===//

static InlineCost getEnforcementCost(SILAccessEnforcement enforcement) {
  switch (enforcement) {
  case SILAccessEnforcement::Unknown:
    llvm_unreachable("evaluating cost of access with unknown enforcement?");
  case SILAccessEnforcement::Dynamic:
    return InlineCost::Expensive;
  case SILAccessEnforcement::Static:
  case SILAccessEnforcement::Unsafe:
  case SILAccessEnforcement::Signed:
    return InlineCost::Free;
  }
  llvm_unreachable("bad enforcement");
}

/// For now just assume that every SIL instruction is one to one with an LLVM
/// instruction. This is of course very much so not true.
InlineCost swift::instructionInlineCost(SILInstruction &I) {
  switch (I.getKind()) {
  case SILInstructionKind::DestroyValueInst: {
    auto *dvi = cast<DestroyValueInst>(&I);
    // Neither a destroy in a dead-end block nor the destroy of a non-escaping
    // closure (which is not reference counted) generates code.
    if (dvi->isDeadEnd() ||
        isa<ConvertEscapeToNoEscapeInst>(dvi->getOperand()))
      return InlineCost::Free;
    return InlineCost::Expensive;
  }
  case SILInstructionKind::LoadBorrowInst:
    // A `load_borrow` with a value hint is replaced by the hinted value when
    // lowering ownership.
    if (cast<LoadBorrowInst>(&I)->hasValueHint())
      return InlineCost::Free;
    return InlineCost::Expensive;
  case SILInstructionKind::IntegerLiteralInst:
  case SILInstructionKind::FloatLiteralInst:
  case SILInstructionKind::DebugValueInst:
  case SILInstructionKind::DebugStepInst:
  case SILInstructionKind::StringLiteralInst:
  case SILInstructionKind::FixLifetimeInst:
  case SILInstructionKind::EndBorrowInst:
  case SILInstructionKind::BeginBorrowInst:
  case SILInstructionKind::BorrowedFromInst:
  case SILInstructionKind::MarkDependenceInst:
  case SILInstructionKind::MarkDependenceAddrInst:
  case SILInstructionKind::MergeIsolationRegionInst:
  case SILInstructionKind::PreviousDynamicFunctionRefInst:
  case SILInstructionKind::DynamicFunctionRefInst:
  case SILInstructionKind::FunctionRefInst:
  case SILInstructionKind::AllocGlobalInst:
  case SILInstructionKind::GlobalAddrInst:
  case SILInstructionKind::BaseAddrForOffsetInst:
  case SILInstructionKind::EndLifetimeInst:
  case SILInstructionKind::ExtendLifetimeInst:
  case SILInstructionKind::DiagnoseInst:
  case SILInstructionKind::UncheckedOwnershipConversionInst:
  case SILInstructionKind::BindMemoryInst:
  case SILInstructionKind::RebindMemoryInst:
  case SILInstructionKind::MoveValueInst:
  case SILInstructionKind::DropDeinitInst:
  case SILInstructionKind::MarkUnresolvedNonCopyableValueInst:
  case SILInstructionKind::MarkUnresolvedReferenceBindingInst:
  case SILInstructionKind::CopyableToMoveOnlyWrapperValueInst:
  case SILInstructionKind::MoveOnlyWrapperToCopyableValueInst:
  case SILInstructionKind::SpecifyTestInst:
  case SILInstructionKind::MoveOnlyWrapperToCopyableAddrInst:
  case SILInstructionKind::CopyableToMoveOnlyWrapperAddrInst:
  case SILInstructionKind::ValueToAddressInst:
  case SILInstructionKind::MoveOnlyWrapperToCopyableBoxInst:
  case SILInstructionKind::IgnoredUseInst:
  case SILInstructionKind::ImplicitActorToOpaqueIsolationCastInst:
  case SILInstructionKind::UncheckedOwnershipInst:
  case SILInstructionKind::MakeBorrowInst:
  case SILInstructionKind::DereferenceBorrowInst:
  case SILInstructionKind::MakeAddrBorrowInst:
  case SILInstructionKind::DereferenceAddrBorrowInst:
  case SILInstructionKind::InitBorrowAddrInst:
  case SILInstructionKind::DereferenceBorrowAddrInst:
    return InlineCost::Free;

  // Typed GEPs are free.
  case SILInstructionKind::TupleElementAddrInst:
  case SILInstructionKind::StructElementAddrInst:
  case SILInstructionKind::ProjectBlockStorageInst:
    return InlineCost::Free;

  // tuple_pack_element_addr is just a GEP, but getting the offset
  // can require accessing metadata, so conservatively treat it as
  // expensive.
  case SILInstructionKind::TuplePackExtractInst:
  case SILInstructionKind::TuplePackElementAddrInst:
    return InlineCost::Expensive;

  // pack_length and type_value is just a few adds, which is close enough to
  // free.
  case SILInstructionKind::PackLengthInst:
  case SILInstructionKind::TypeValueInst:
    return InlineCost::Free;

  // dynamic_pack_index is free.  The other pack-indexing instructions
  // are just adds of values that should be trivially dynamically
  // available; that's cheap enough to still consider free under the
  // same principle as typed GEPs.
  case SILInstructionKind::DynamicPackIndexInst:
  case SILInstructionKind::PackPackIndexInst:
  case SILInstructionKind::ScalarPackIndexInst:
    return InlineCost::Free;

  // Pack element get/set are a GEP plus a load/store.
  // Cheap, but not free.
  case SILInstructionKind::PackElementGetInst:
  case SILInstructionKind::PackElementSetInst:
    return InlineCost::Expensive;

  // Aggregates are exploded at the IR level; these are effectively no-ops.
  case SILInstructionKind::TupleInst:
  case SILInstructionKind::StructInst:
  case SILInstructionKind::StructExtractInst:
  case SILInstructionKind::TupleExtractInst:
  case SILInstructionKind::DestructureStructInst:
  case SILInstructionKind::DestructureTupleInst:
    return InlineCost::Free;

  // Unchecked casts are free.
  case SILInstructionKind::AddressToPointerInst:
  case SILInstructionKind::PointerToAddressInst:

  case SILInstructionKind::UncheckedRefCastInst:
  case SILInstructionKind::UncheckedRefCastAddrInst:
  case SILInstructionKind::UncheckedAddrCastInst:
  case SILInstructionKind::UncheckedTrivialBitCastInst:
  case SILInstructionKind::UncheckedBitwiseCastInst:
  case SILInstructionKind::UncheckedValueCastInst:

  case SILInstructionKind::RawPointerToRefInst:
  case SILInstructionKind::RefToRawPointerInst:

  case SILInstructionKind::UpcastInst:
  case SILInstructionKind::EndInitLetRefInst:

  case SILInstructionKind::ThinToThickFunctionInst:
  case SILInstructionKind::ConvertFunctionInst:
  case SILInstructionKind::ConvertEscapeToNoEscapeInst:

  case SILInstructionKind::BridgeObjectToWordInst:
    return InlineCost::Free;

  // Access instructions are free unless we're dynamically enforcing them.
  case SILInstructionKind::BeginAccessInst:
    return getEnforcementCost(cast<BeginAccessInst>(I).getEnforcement());
  case SILInstructionKind::EndAccessInst:
    return getEnforcementCost(cast<EndAccessInst>(I).getBeginAccess()
                                                   ->getEnforcement());
  case SILInstructionKind::BeginUnpairedAccessInst:
    return getEnforcementCost(cast<BeginUnpairedAccessInst>(I)
                                .getEnforcement());
  case SILInstructionKind::EndUnpairedAccessInst:
    return getEnforcementCost(cast<EndUnpairedAccessInst>(I)
                                .getEnforcement());

  // TODO: These are free if the metatype is for a Swift class.
  case SILInstructionKind::ThickToObjCMetatypeInst:
  case SILInstructionKind::ObjCToThickMetatypeInst:
    return InlineCost::Expensive;

  // TODO: Bridge object conversions imply a masking operation that should be
  // "hella cheap" but not really expensive.
  case SILInstructionKind::BridgeObjectToRefInst:
  case SILInstructionKind::RefToBridgeObjectInst:
  case SILInstructionKind::ClassifyBridgeObjectInst:
  case SILInstructionKind::ValueToBridgeObjectInst:
    return InlineCost::Expensive;

  case SILInstructionKind::MetatypeInst:
    // Thin metatypes are always free.
    if (cast<MetatypeInst>(I).getType().castTo<MetatypeType>()
          ->getRepresentation() == MetatypeRepresentation::Thin)
      return InlineCost::Free;
    // TODO: Thick metatypes are free if they don't require generic or lazy
    // instantiation.
    return InlineCost::Expensive;

  // Protocol descriptor references are free.
  case SILInstructionKind::ObjCProtocolInst:
    return InlineCost::Free;

  // Metatype-to-object conversions are free.
  case SILInstructionKind::ObjCExistentialMetatypeToObjectInst:
  case SILInstructionKind::ObjCMetatypeToObjectInst:
    return InlineCost::Free;

  // Return and unreachable are free.
  case SILInstructionKind::UnreachableInst:
  case SILInstructionKind::ReturnInst:
  case SILInstructionKind::ReturnBorrowInst:
  case SILInstructionKind::ThrowInst:
  case SILInstructionKind::ThrowAddrInst:
  case SILInstructionKind::UnwindInst:
  case SILInstructionKind::YieldInst:
  case SILInstructionKind::EndCOWMutationInst:
  case SILInstructionKind::EndCOWMutationAddrInst:
  case SILInstructionKind::EndFormalScopeInst:
    return InlineCost::Free;

  // Turning the task reference into a continuation should be basically free.
  // TODO(async): make sure this is true.
  case SILInstructionKind::GetAsyncContinuationAddrInst:
  case SILInstructionKind::GetAsyncContinuationInst:
    return InlineCost::Free;

  // Unconditional branch is free in empty blocks.
  // `end_borrow`s don't generate any code. Therefore a block which only
  // contains `end_borrow`s is considered as empty.
  case SILInstructionKind::BranchInst:
    return std::all_of(I.getParent()->begin(), I.getIterator(),
                       [](SILInstruction &inst) {
                         return isa<EndBorrowInst>(&inst);
                       })
      ? InlineCost::Free : InlineCost::Expensive;

  case SILInstructionKind::AbortApplyInst:
  case SILInstructionKind::ApplyInst:
  case SILInstructionKind::TryApplyInst:
  case SILInstructionKind::TryBeginApplyInst:
  case SILInstructionKind::AllocBoxInst:
  case SILInstructionKind::AllocExistentialBoxInst:
  case SILInstructionKind::AllocRefInst:
  case SILInstructionKind::AllocRefDynamicInst:
  case SILInstructionKind::AllocStackInst:
  case SILInstructionKind::AllocPackInst:
  case SILInstructionKind::AllocPackMetadataInst:
  case SILInstructionKind::BeginApplyInst:
  case SILInstructionKind::ValueMetatypeInst:
  case SILInstructionKind::WitnessMethodInst:
  case SILInstructionKind::AssignInst:
  case SILInstructionKind::AssignOrInitInst:
  case SILInstructionKind::CheckedCastBranchInst:
  case SILInstructionKind::CheckedCastAddrBranchInst:
  case SILInstructionKind::ClassMethodInst:
  case SILInstructionKind::ObjCMethodInst:
  case SILInstructionKind::COMMethodInst:
  case SILInstructionKind::CondBranchInst:
  case SILInstructionKind::CondFailInst:
  case SILInstructionKind::CopyBlockInst:
  case SILInstructionKind::CopyBlockWithoutEscapingInst:
  case SILInstructionKind::CopyAddrInst:
  case SILInstructionKind::ExplicitCopyAddrInst:
  case SILInstructionKind::TupleAddrConstructorInst:
  case SILInstructionKind::MarkUnresolvedMoveAddrInst:
  case SILInstructionKind::RetainValueInst:
  case SILInstructionKind::RetainValueAddrInst:
  case SILInstructionKind::UnmanagedRetainValueInst:
  case SILInstructionKind::CopyValueInst:
  case SILInstructionKind::ExplicitCopyValueInst:
  case SILInstructionKind::DeallocBoxInst:
  case SILInstructionKind::DeallocExistentialBoxInst:
  case SILInstructionKind::DeallocStackRefInst:
  case SILInstructionKind::DeallocRefInst:
  case SILInstructionKind::DeallocPartialRefInst:
  case SILInstructionKind::DeallocStackInst:
  case SILInstructionKind::DeallocPackInst:
  case SILInstructionKind::DeallocPackMetadataInst:
  case SILInstructionKind::DeinitExistentialAddrInst:
  case SILInstructionKind::DeinitExistentialValueInst:
  case SILInstructionKind::DestroyAddrInst:
  case SILInstructionKind::EndApplyInst:
  case SILInstructionKind::ProjectBoxInst:
  case SILInstructionKind::ProjectExistentialBoxInst:
  case SILInstructionKind::ReleaseValueInst:
  case SILInstructionKind::ReleaseValueAddrInst:
  case SILInstructionKind::UnmanagedReleaseValueInst:
  case SILInstructionKind::AutoreleaseValueInst:
  case SILInstructionKind::UnmanagedAutoreleaseValueInst:
  case SILInstructionKind::DynamicMethodBranchInst:
  case SILInstructionKind::EnumInst:
  case SILInstructionKind::IndexAddrInst:
  case SILInstructionKind::VectorBaseAddrInst:
  case SILInstructionKind::TailAddrInst:
  case SILInstructionKind::IndexRawPointerInst:
  case SILInstructionKind::InitEnumDataAddrInst:
  case SILInstructionKind::InitExistentialAddrInst:
  case SILInstructionKind::InitExistentialValueInst:
  case SILInstructionKind::InitExistentialMetatypeInst:
  case SILInstructionKind::InitExistentialRefInst:
  case SILInstructionKind::InjectEnumAddrInst:
  case SILInstructionKind::LoadInst:
  case SILInstructionKind::OpenExistentialAddrInst:
  case SILInstructionKind::OpenExistentialBoxInst:
  case SILInstructionKind::OpenExistentialBoxValueInst:
  case SILInstructionKind::OpenExistentialMetatypeInst:
  case SILInstructionKind::OpenExistentialRefInst:
  case SILInstructionKind::OpenCOMExistentialInst:
  case SILInstructionKind::OpenExistentialValueInst:
  case SILInstructionKind::OpenPackElementInst:
  case SILInstructionKind::PartialApplyInst:
  case SILInstructionKind::ThunkInst:
  case SILInstructionKind::ExistentialMetatypeInst:
  case SILInstructionKind::RefElementAddrInst:
  case SILInstructionKind::RefTailAddrInst:
  case SILInstructionKind::StoreInst:
  case SILInstructionKind::StoreBorrowInst:
  case SILInstructionKind::StrongReleaseInst:
  case SILInstructionKind::BeginDeallocRefInst:
  case SILInstructionKind::StrongRetainInst:
  case SILInstructionKind::SuperMethodInst:
  case SILInstructionKind::ObjCSuperMethodInst:
  case SILInstructionKind::SwitchEnumAddrInst:
  case SILInstructionKind::SwitchEnumInst:
  case SILInstructionKind::SwitchValueInst:
  case SILInstructionKind::UncheckedEnumDataInst:
  case SILInstructionKind::UncheckedTakeEnumDataAddrInst:
  case SILInstructionKind::UncheckedInPlaceEnumDataAddrInst:
  case SILInstructionKind::UncheckedBorrowEnumDataAddrInst:
  case SILInstructionKind::UnconditionalCheckedCastInst:
  case SILInstructionKind::UnconditionalCheckedCastAddrInst:
  case SILInstructionKind::DestroyNotEscapedClosureInst:
  case SILInstructionKind::IsUniqueInst:
  case SILInstructionKind::BeginCOWMutationInst:
  case SILInstructionKind::InitBlockStorageHeaderInst:
  case SILInstructionKind::SelectEnumAddrInst:
  case SILInstructionKind::SelectEnumInst:
  case SILInstructionKind::KeyPathInst:
  case SILInstructionKind::GlobalValueInst:
  case SILInstructionKind::DifferentiableFunctionInst:
  case SILInstructionKind::LinearFunctionInst:
  case SILInstructionKind::DifferentiableFunctionExtractInst:
  case SILInstructionKind::LinearFunctionExtractInst:
  case SILInstructionKind::DifferentiabilityWitnessFunctionInst:
  case SILInstructionKind::IncrementProfilerCounterInst:
  case SILInstructionKind::AwaitAsyncContinuationInst:
  case SILInstructionKind::HopToExecutorInst:
  case SILInstructionKind::ExtractExecutorInst:
  case SILInstructionKind::FunctionExtractIsolationInst:
  case SILInstructionKind::HasSymbolInst:
  case SILInstructionKind::UnownedCopyValueInst:
  case SILInstructionKind::WeakCopyValueInst:
#define COMMON_ALWAYS_OR_SOMETIMES_LOADABLE_CHECKED_REF_STORAGE(Name)          \
  case SILInstructionKind::Name##ToRefInst:                                    \
  case SILInstructionKind::RefTo##Name##Inst:                                  \
  case SILInstructionKind::StrongCopy##Name##ValueInst:
#define NEVER_LOADABLE_CHECKED_REF_STORAGE(Name, ...)                          \
  case SILInstructionKind::Load##Name##Inst:                                   \
  case SILInstructionKind::Store##Name##Inst:                                  \
  case SILInstructionKind::StrongCopy##Name##ValueInst:
#define ALWAYS_LOADABLE_CHECKED_REF_STORAGE(Name, ...)                         \
  COMMON_ALWAYS_OR_SOMETIMES_LOADABLE_CHECKED_REF_STORAGE(Name)                \
  case SILInstructionKind::Name##RetainInst:                                   \
  case SILInstructionKind::Name##ReleaseInst:                                  \
  case SILInstructionKind::StrongRetain##Name##Inst:
#define SOMETIMES_LOADABLE_CHECKED_REF_STORAGE(Name, ...)                      \
  case SILInstructionKind::Load##Name##Inst:                                   \
  case SILInstructionKind::Store##Name##Inst:                                  \
    ALWAYS_LOADABLE_CHECKED_REF_STORAGE(Name, "...")
#define UNCHECKED_REF_STORAGE(Name, ...) \
  COMMON_ALWAYS_OR_SOMETIMES_LOADABLE_CHECKED_REF_STORAGE(Name)
#include "swift/AST/ReferenceStorage.def"
#undef COMMON_ALWAYS_OR_SOMETIMES_LOADABLE_CHECKED_REF_STORAGE
    return InlineCost::Expensive;

  case SILInstructionKind::BuiltinInst: {
    auto *BI = cast<BuiltinInst>(&I);
    // Expect intrinsics are 'free' instructions.
    if (BI->getIntrinsicInfo().ID == llvm::Intrinsic::expect)
      return InlineCost::Free;
    if (BI->getBuiltinInfo().ID == BuiltinValueKind::OnFastPath)
      return InlineCost::Free;

    return InlineCost::Expensive;
  }
  case SILInstructionKind::MarkFunctionEscapeInst:
  case SILInstructionKind::MarkUninitializedInst:
    llvm_unreachable("not valid in canonical sil");
  case SILInstructionKind::ObjectInst:
  case SILInstructionKind::VectorInst:
    llvm_unreachable("not valid in a function");
  }

  llvm_unreachable("Unhandled ValueKind in switch.");
}
