//===--- PartialApplyCombiner.cpp -----------------------------------------===//
//
// This source file is part of the Swift.org open source project
//
// Copyright (c) 2014 - 2019 Apple Inc. and the Swift project authors
// Licensed under Apache License v2.0 with Runtime Library Exception
//
// See https://swift.org/LICENSE.txt for license information
// See https://swift.org/CONTRIBUTORS.txt for the list of Swift project authors
//
//===----------------------------------------------------------------------===//

#include "swift/SIL/SILValue.h"
#include "swift/SIL/ScopedAddressUtils.h"
#include "swift/SILOptimizer/Utils/InstOptUtils.h"
#include "swift/SILOptimizer/Utils/OwnershipOptUtils.h"
#include "swift/SILOptimizer/Utils/ValueLifetime.h"

using namespace swift;

namespace {

// Helper class performing the apply{partial_apply(x,y)}(z) -> apply(z,x,y)
// peephole.
class PartialApplyCombiner {
  // partial_apply which is being processed.
  PartialApplyInst *pai;

  // Mapping from the original argument of partial_apply to
  // the temporary containing its copy.
  llvm::DenseMap<SILValue, SILValue> argToTmpCopy;

  SILBuilderContext &builderCtxt;

  InstModCallbacks &callbacks;

  bool copyArgsToTemporaries(ArrayRef<FullApplySite> applies);

  void processSingleApply(FullApplySite ai, bool deletesClosure);

  void combineCallsOfConsumedClosure(ArrayRef<FullApplySite> applies,
                                     ArrayRef<SILInstruction *> closureUses);

public:
  PartialApplyCombiner(PartialApplyInst *pai, SILBuilderContext &builderCtxt,
                       InstModCallbacks &callbacks)
      : pai(pai), builderCtxt(builderCtxt), callbacks(callbacks) {}

  bool combine();
};

} // end anonymous namespace

/// Returns true if the capture \p argOp of \p pai is moved into a combined
/// apply instead of being copied: a move-only capture that the callee consumes,
/// of an on-stack closure in a function without ownership. The calls of an
/// escaping closure, or of a closure in an OSSA function, aren't combined if
/// they'd need a copy of such a capture (see copyArgsToTemporaries()).
static bool isTransferredCapture(PartialApplyInst *pai, Operand &argOp) {
  return !pai->getFunction()->hasOwnership() && pai->isOnStack() &&
         argOp.get()->getType().isMoveOnly() &&
         ApplySite(pai)
             .getArgumentConvention(argOp)
             .isOwnedConventionInCaller();
}

/// Returns true if any capture of \p pai is moved into a combined apply. See
/// isTransferredCapture().
static bool hasTransferredCapture(PartialApplyInst *pai) {
  return llvm::any_of(pai->getArgumentOperands(), [&](Operand &argOp) {
    return isTransferredCapture(pai, argOp);
  });
}

/// Copy the original arguments of the partial_apply into newly created
/// temporaries and use these temporaries instead of the original arguments
/// afterwards.
///
/// This is done to "extend" the life-time of original partial_apply arguments,
/// as they may be destroyed/deallocated before the last use by one of the
/// apply instructions.
bool PartialApplyCombiner::copyArgsToTemporaries(
    ArrayRef<FullApplySite> applies) {
  SmallVector<Operand *, 8> argsToHandle;

  // Find args that need extension for a non-stack partial_apply
  // A partial_apply [stack]'s argument are not owned by the partial_apply and
  // therefore their lifetime must outlive any uses.
  if (!pai->isOnStack()) {
    getConsumedPartialApplyArgs(pai, argsToHandle,
                                /*includeTrivialAddrArgs*/ true);
  } else if (pai->isNoncopyable()) {
    // A noncopyable on-stack closure can own (consume)
    // captures, so they have to be copied when possible.
    for (Operand &argOp : pai->getArgumentOperands()) {
      // A transferred capture is moved into the combined apply instead (see
      // processSingleApply()).
      if (isCaptureOwnedByOnStackClosure(argOp) &&
          !isTransferredCapture(pai, argOp))
        argsToHandle.push_back(&argOp);

      // Forming the closure moved the value at a context-owned address out of
      // its memory, so there is nothing to copy to extend its lifetime.
      if (ApplySite(pai).hasContextOwnedAddressArgument(argOp))
        return false;
    }
  }

  // Compute the set of endpoints, which will be used to insert destroys of
  // temporaries.
  SmallVector<Operand *, 16> paiUses;

  // Of course we must include all apply instructions which we want to optimize.
  for (FullApplySite ai : applies) {
    paiUses.push_back(ai.getCalleeOperand());
  }

  SmallVector<StoreBorrowInst *, 8> storeBorrowsToHandle;
  for (auto arg : pai->getArguments()) {
    if (auto *sbi = dyn_cast<StoreBorrowInst>(arg)) {
      storeBorrowsToHandle.push_back(sbi);
    }
  }

  if (argsToHandle.empty() && storeBorrowsToHandle.empty()) {
    return true;
  }
  // Also include all destroys in the liverange for the arguments.
  // This is needed for later processing in tryDeleteDeadClosure: in case the
  // pai gets dead after this optimization, tryDeleteDeadClosure relies on
  // that we already copied the pai arguments to extend their lifetimes until
  // the pai is finally destroyed.
  collectDestroys(pai, paiUses);

  ValueLifetimeAnalysis vla(pai,
                            llvm::ArrayRef(paiUses.begin(), paiUses.end()));
  ValueLifetimeAnalysis::Frontier partialApplyFrontier;

  // Computing the frontier may fail if the frontier is located on a critical
  // edge which we may not split.
  if (!vla.computeFrontier(partialApplyFrontier,
                           ValueLifetimeAnalysis::DontModifyCFG)) {
    return false;
  }

  // We must not introduce copies for move only types.
  // TODO: in OSSA, instead of bailing, it's possible to keep the arguments
  //       alive without the need of copies.
  for (Operand *argOp : argsToHandle) {
    if (argOp->get()->getType().isMoveOnly())
      return false;
  }

  // Try to extend the store_borrows before inserting any copies, because a
  // store_borrow of a move-only type which cannot be extended must not be
  // copied either. Extending a store_borrow fails e.g. if it has no end_borrow
  // because it ends in a dead-end block.
  SmallVector<StoreBorrowInst *, 8> storeBorrowsToCopy;
  for (auto *storeBorrow : storeBorrowsToHandle) {
    if (extendStoreBorrow(storeBorrow, paiUses, callbacks))
      continue;
    if (storeBorrow->getType().isMoveOnly())
      return false;
    storeBorrowsToCopy.push_back(storeBorrow);
  }

  for (Operand *argOp : argsToHandle) {
    SILValue arg = argOp->get();
    SILValue tmp = arg;
    SILBuilderWithScope builder(pai, builderCtxt);
    if (arg->getType().isObject()) {
      tmp = builder.emitCopyValueOperation(pai->getLoc(), arg);
    } else {
      // Copy address-arguments into a stack-allocated temporary.
      tmp = builder.createAllocStack(pai->getLoc(), arg->getType());
      builder.createCopyAddr(pai->getLoc(), arg, tmp, IsTake_t::IsNotTake,
                             IsInitialization_t::IsInitialization);
    }
    argToTmpCopy.insert(std::make_pair(arg, tmp));

    // Destroy the argument value (either as SSA value or in the stack-
    // allocated temporary) at the end of the partial_apply's lifetime.
    endLifetimeAtFrontier(tmp, partialApplyFrontier, builderCtxt, callbacks);
  }

  for (auto *storeBorrow : storeBorrowsToCopy) {
    SILBuilderWithScope builder(pai, builderCtxt);
    // Copy address-arguments into a stack-allocated temporary.
    auto *asi = builder.createAllocStack(pai->getLoc(), storeBorrow->getType());
    builder.createCopyAddr(pai->getLoc(), storeBorrow, asi, IsTake_t::IsNotTake,
                           IsInitialization_t::IsInitialization);
    argToTmpCopy.insert(std::make_pair(storeBorrow, asi));

    // Destroy the argument value (either as SSA value or in the stack-
    // allocated temporary) at the end of the partial_apply's lifetime.
    endLifetimeAtFrontier(asi, partialApplyFrontier, builderCtxt, callbacks);
  }
  return true;
}

/// Process an apply instruction which uses a partial_apply
/// as its callee.
/// If \p deletesClosure is true, `pai` is deleted after its calls are combined
/// (see isClosureConsumedByCall()), so the captures need no copies, and
/// `pai` isn't destroyed after the new apply.
void PartialApplyCombiner::processSingleApply(FullApplySite paiAI,
                                              bool deletesClosure) {
  // The arguments of the final apply instruction.
  SmallVector<SILValue, 8> argList;
  // First, add the arguments of ther original ApplyInst args.
  for (auto Op : paiAI.getArguments())
    argList.push_back(Op);

  SILBuilderWithScope builder(paiAI.getInstruction(), builderCtxt);

  // The thunk that implements the partial apply calls the closure function
  // that expects all arguments to be consumed by the function. However, the
  // captured arguments are not arguments of *this* apply, so they are not
  // pre-incremented. When we combine the partial_apply and this apply into
  // a new apply we need to retain all of the closure non-address type
  // arguments.
  auto destroyloc = RegularLocation::getAutoGeneratedLocation();
  SmallVector<AllocStackInst *, 2> argCopies;
  auto paramInfo = pai->getSubstCalleeType()->getParameters();
  auto partialApplyArgs = pai->getArguments();
  for (unsigned i : indices(partialApplyArgs)) {
    SILValue arg = partialApplyArgs[i];
    if (argToTmpCopy.count(arg))
      arg = argToTmpCopy.lookup(arg);

    // A transferred capture is moved into the combined apply instead of being
    // copied. Unless `pai` is deleted here, combine() severs it from `pai` and
    // deletes `pai` once every apply is combined.
    //
    // In OSSA, a move-only capture without ownership, such as a
    // thin_to_thick_function, can't be copied, but it doesn't need to be.
    bool isMoveOnlyWithoutOwnership =
        pai->getFunction()->hasOwnership() && arg->getType().isObject() &&
        arg->getType().isMoveOnly() &&
        arg->getOwnershipKind() == OwnershipKind::None;
    if (paramInfo[paramInfo.size() - partialApplyArgs.size() + i]
            .isConsumedInCaller() &&
        !deletesClosure && !isMoveOnlyWithoutOwnership &&
        !isTransferredCapture(pai, pai->getArgumentOperands()[i])) {
      if (arg->getType().isAddress()) {
        // Copy the argument as the callee may consume it.
        auto *ASI = builder.createAllocStack(pai->getLoc(), arg->getType());
        builder.createCopyAddr(pai->getLoc(), arg, ASI, IsTake_t::IsNotTake,
                               IsInitialization_t::IsInitialization);
        argCopies.push_back(ASI);
        arg = ASI;
      } else {
        arg = builder.emitCopyValueOperation(pai->getLoc(), arg);
      }
    }
    // Add the argument of the partial_apply.
    argList.push_back(arg);
  }

  SILValue callee = pai->getCallee();
  // Apply might consume pai not directly, but after some conversions. If
  // destroy_value would be needed, it must consume effective callee of AI.
  SILValue effectiveCallee = paiAI.getCallee();
  SubstitutionMap subs = pai->getSubstitutionMap();

  FullApplySite newAI;
  if (auto *tai = dyn_cast<TryApplyInst>(paiAI)) {
    newAI = builder.createTryApply(paiAI.getLoc(), callee, subs, argList,
                                   tai->getNormalBB(), tai->getErrorBB(),
                                   tai->getApplyOptions());
  } else if (auto *bai = dyn_cast<BeginApplyInst>(paiAI)) {
    auto *newBAI = builder.createBeginApply(paiAI.getLoc(), callee, subs,
                                            argList, bai->getApplyOptions());
    callbacks.replaceAllInstUsesPairwiseWith(bai, newBAI);
    newAI = newBAI;
  } else if (auto *tbai = dyn_cast<TryBeginApplyInst>(paiAI)) {
    newAI = builder.createTryBeginApply(paiAI.getLoc(), callee, subs, argList,
                                        tbai->getNormalBB(), tbai->getErrorBB(),
                                        tbai->getApplyOptions());
  } else {
    auto *apply = cast<ApplyInst>(paiAI);
    auto *newApply = builder.createApply(paiAI.getLoc(), callee, subs, argList,
                                         apply->getApplyOptions());
    callbacks.replaceValueUsesWith(apply, newApply);
    newAI = newApply;
  }
  // Delete the old apply before inserting code after the new one, so that a
  // new try_apply is the only predecessor of its successors.
  callbacks.deleteInst(paiAI.getInstruction());

  // After the new apply, destroy the partial_apply if the old apply consumed
  // it, and deallocate the copies of consumed address arguments.
  //
  // FIXME: The partial_apply of a begin_apply or try_begin_apply isn't
  // destroyed (rdar://192326109).
  bool destroyClosure = !deletesClosure && !pai->hasCalleeGuaranteedContext() &&
                        !isa<BeginApplyInst, TryBeginApplyInst>(newAI);
  if (!destroyClosure && argCopies.empty())
    return;
  newAI.insertAfterApplication([&](SILBuilder &builder) {
    if (destroyClosure)
      builder.emitDestroyValueOperation(destroyloc, effectiveCallee);
    for (auto *argCopy : llvm::reverse(argCopies))
      builder.createDeallocStack(destroyloc, argCopy);
  });
}

/// Combines the calls \p applies of `pai`, which its call consumes, and deletes
/// `pai`. \p closureUses holds the other uses of `pai`. See
/// isClosureConsumedByCall().
void PartialApplyCombiner::combineCallsOfConsumedClosure(
    ArrayRef<FullApplySite> applies, ArrayRef<SILInstruction *> closureUses) {
  makeCapturesOwnedByClosureLexical(pai, callbacks);
  moveContextOwnedAddressCaptures(pai, applies, closureUses, callbacks);
  for (FullApplySite ai : applies) {
    destroyUnconsumedCapturesAfterCall(pai, ai, callbacks);
    processSingleApply(ai, /*deletesClosure=*/true);
  }
  deleteClosureOfReplacedCalls(pai, closureUses, callbacks);
}

/// Adds the uses of all struct_extracts of field `fieldIdx` of `si` to
/// `worklist`, looking through ownership instructions.
static void collectStructExtractUses(StructInst *si, unsigned fieldIdx,
                                     SmallVectorImpl<Operand *> &worklist) {
  SmallVector<SILValue, 4> structValues;
  structValues.push_back(si);
  while (!structValues.empty()) {
    for (Operand *use : structValues.pop_back_val()->getUses()) {
      SILInstruction *user = use->getUser();
      if (isa<UncheckedOwnershipInst>(user) || isa<BeginBorrowInst>(user)) {
        structValues.push_back(cast<SingleValueInstruction>(user));
      } else if (auto *sei = dyn_cast<StructExtractInst>(user)) {
        if (sei->getFieldIndex() == fieldIdx)
          llvm::copy(sei->getUses(), std::back_inserter(worklist));
      }
    }
  }
}

/// Perform the apply{partial_apply(x,y)}(z) -> apply(z,x,y) peephole
/// by iterating over all uses of the partial_apply and searching
/// for the pattern to transform.
bool PartialApplyCombiner::combine() {
  // We need to model @unowned_inner_pointer better before we can do the
  // peephole here.
  if (llvm::any_of(pai->getSubstCalleeType()->getResults(),
                   [](SILResultInfo resultInfo) {
                     return resultInfo.getConvention() ==
                            ResultConvention::UnownedInnerPointer;
                   })) {
    return false;
  }

  // Iterate over all uses of the partial_apply
  // and look for applies that use it as a callee.

  // Worklist of operands.
  SmallVector<Operand *, 8> worklist(pai->getUses());
  SmallVector<FullApplySite, 4> foundApplySites;

  while (!worklist.empty()) {
    auto *use = worklist.pop_back_val();
    auto *user = use->getUser();

    // Recurse through ownership instructions.
    if (isa<CopyValueInst>(user) || isa<BeginBorrowInst>(user) ||
        isa<MoveValueInst>(user)) {
      for (auto *ownershipUse : cast<SingleValueInstruction>(user)->getUses())
        worklist.push_back(ownershipUse);
      continue;
    }

    // Recurse through conversions.
    if (auto *cfi = dyn_cast<ConvertEscapeToNoEscapeInst>(user)) {
      // TODO: Handle argument conversion. All the code in this file needs to be
      // cleaned up and generalized. The argument conversion handling in
      // optimizeApplyOfConvertFunctionInst should apply to any combine
      // involving an apply, not just a specific pattern.
      //
      // For now, just handle conversion to @noescape, which is irrelevant for
      // direct application of the closure.
      auto convertCalleeTy = cfi->getType().castTo<SILFunctionType>();
      auto escapingCalleeTy = convertCalleeTy->getWithExtInfo(
          convertCalleeTy->getExtInfo().withNoEscape(false));
      assert(use->get()->getType().castTo<SILFunctionType>() ==
             escapingCalleeTy);
      (void)escapingCalleeTy;
      llvm::copy(cfi->getUses(), std::back_inserter(worklist));
      continue;
    }

    // Look through a `convert_function` which only changes the representation of
    // the function type, e.g. from a substituted to an unsubstituted function type.
    // In this case the lowered parameter and result types are identical and the
    // apply's arguments can be passed directly to the partial_apply's callee.
    if (auto *cvt = dyn_cast<ConvertFunctionInst>(user)) {
      if (!cvt->withoutActuallyEscaping()) {
        auto &mod = cvt->getModule();
        auto fromTy = use->get()->getType().castTo<SILFunctionType>();
        auto toTy = cvt->getType().castTo<SILFunctionType>();
        if (fromTy->getUnsubstitutedType(mod) == toTy->getUnsubstitutedType(mod))
          llvm::copy(cvt->getUses(), std::back_inserter(worklist));
      }
      continue;
    }

    // Look through mark_dependence users of partial_apply [stack].
    if (auto *mdi = dyn_cast<MarkDependenceInst>(user)) {
      if (mdi->getValue() == use->get() &&
          mdi->getValue()->getType().is<SILFunctionType>() &&
          mdi->getValue()->getType().castTo<SILFunctionType>()->isNoEscape()) {
        llvm::copy(mdi->getUses(), std::back_inserter(worklist));
      }
      continue;
    }

    // Look through a struct which wraps the closure if the closure is extracted
    // from the struct again, e.g. via a value hint chain created by RLE:
    //   %s = struct $S (%pai)
    //   %u = unchecked_ownership %s, forwarding: @none
    //   %e = struct_extract %u, #S.closure
    //   %l = load_borrow %addr, value_hint %e
    //   apply %l()
    if (auto *si = dyn_cast<StructInst>(user)) {
      collectStructExtractUses(si, use->getOperandNumber(), worklist);
      continue;
    }

    // The value hint of a load_borrow is the loaded value.
    if (auto *lbi = dyn_cast<LoadBorrowInst>(user)) {
      if (use->getOperandNumber() == 1)
        llvm::copy(lbi->getUses(), std::back_inserter(worklist));
      continue;
    }

    // If this use of a partial_apply is not
    // an apply which uses it as a callee, bail.
    auto ai = FullApplySite::isa(user);
    if (!ai)
      continue;

    if (ai.getCallee() != use->get())
      continue;

    // We cannot handle generic apply yet. Bail.
    if (ai.hasSubstitutions())
      continue;

    foundApplySites.push_back(ai);
  }

  if (foundApplySites.empty())
    return false;

  if (isClosureConsumedByCall(pai)) {
    SmallVector<SILInstruction *, 8> closureUses;
    if (canReplaceCallsOfConsumedClosure(pai, foundApplySites, closureUses)) {
      combineCallsOfConsumedClosure(foundApplySites, closureUses);
      return true;
    }
    // Otherwise, the closure outlives the combined calls, which need copies
    // of its captures.
    if (!canCopyCapturesOfConsumedClosure(pai))
      return false;
  }

  // A combined call doesn't call the closure, so an exactly-once closure traps
  // when it's destroyed afterwards. And a transferred capture is moved into the
  // combined calls, so a call that isn't combined now, such as one that's still
  // behind a conversion, would be combined later without it. Either way, the
  // closure has to be deleted instead, which requires that its other uses go
  // away with it.
  bool transfersCapture = hasTransferredCapture(pai);
  if (pai->getFunctionType()->isCalledOnce() || transfersCapture) {
    SmallPtrSet<SILInstruction *, 4> combinedApplies;
    for (FullApplySite ai : foundApplySites)
      combinedApplies.insert(ai.getInstruction());
    if (!canDeleteDeadClosure(pai, [&](SILInstruction *user) {
          return combinedApplies.contains(user);
        }))
      return false;
  }

  if (!copyArgsToTemporaries(foundApplySites))
    return false;

  for (FullApplySite ai : foundApplySites) {
    processSingleApply(ai, /*deletesClosure=*/false);
  }

  if (!transfersCapture)
    return true;

  // Sever each transferred capture from `pai`, so that deleting `pai` doesn't
  // destroy it again, and delete `pai`, so that nothing can use it with an
  // undef capture. This waits until every apply is combined, because each of
  // them needs the capture.
  for (Operand &argOp : pai->getArgumentOperands()) {
    if (isTransferredCapture(pai, argOp))
      argOp.set(SILUndef::get(argOp.get()));
  }
  bool deleted = tryDeleteDeadClosure(pai, callbacks,
                                      /*needKeepArgsAlive=*/false);
  ASSERT(deleted && "the closure's other uses were checked above");
  return true;
}

//===----------------------------------------------------------------------===//
//                            Top Level Entrypoint
//===----------------------------------------------------------------------===//

bool swift::tryOptimizeApplyOfPartialApply(PartialApplyInst *pai,
                                           SILBuilderContext &builderCtxt,
                                           InstModCallbacks callbacks) {
  PartialApplyCombiner combiner(pai, builderCtxt, callbacks);
  return combiner.combine();
}
