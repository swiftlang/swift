//===--- MoveOnlyDiagnostics.cpp ------------------------------------------===//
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

#define DEBUG_TYPE "sil-move-only-checker"

#include "MoveOnlyDiagnostics.h"

#include "swift/AST/Attr.h"
#include "swift/AST/ClangModuleLoader.h"
#include "swift/AST/Decl.h"
#include "swift/AST/DiagnosticsSIL.h"
#include "swift/AST/Stmt.h"
#include "swift/ClangImporter/ClangImporter.h"
#include "swift/SIL/ApplySite.h"
#include "swift/SIL/BasicBlockDatastructures.h"
#include "swift/SIL/DebugUtils.h"
#include "swift/SIL/FieldSensitivePrunedLiveness.h"
#include "swift/SIL/SILArgument.h"
#include "swift/SIL/SILInstruction.h"
#include "swift/SILOptimizer/Utils/VariableNameUtils.h"
#include "clang/AST/DeclCXX.h"
#include "llvm/Support/Debug.h"

#include "MoveOnlyTypeUtils.h"
#include "MoveOnlyUtils.h"
using namespace swift;
using namespace swift::siloptimizer;

static llvm::cl::opt<bool> SilentlyEmitDiagnostics(
    "move-only-diagnostics-silently-emit-diagnostics",
    llvm::cl::desc(
        "For testing purposes, emit the diagnostic silently so we can "
        "filecheck the result of emitting an error from the move checkers"),
    llvm::cl::init(false));

//===----------------------------------------------------------------------===//
//                              MARK: Utilities
//===----------------------------------------------------------------------===//

template <typename... T, typename... U>
static void diagnose(ASTContext &context, SILInstruction *inst, Diag<T...> diag,
                     U &&...args) {
  // See if the consuming use is an owned moveonly_to_copyable whose only
  // user is a return. In that case, use the return loc instead. We do this
  // b/c it is illegal to put a return value location on a non-return value
  // instruction... so we have to hack around this slightly.
  auto loc = inst->getLoc();
  if (auto *mtc = dyn_cast<MoveOnlyWrapperToCopyableValueInst>(inst)) {
    if (auto *ri = mtc->getSingleUserOfType<ReturnInst>()) {
      loc = ri->getLoc();
    }
  }

  // If for testing reasons we want to return that we emitted an error but not
  // emit the actual error itself, return early.
  if (SilentlyEmitDiagnostics)
    return;

  auto sourceLoc = loc.getSourceLoc();
  auto diagKind = context.Diags.declaredDiagnosticKindFor(diag.ID);
  // Do not emit notes on invalid source locations.
  if (!sourceLoc && diagKind == DiagnosticKind::Note) {
    return;
  }
  context.Diags.diagnose(sourceLoc, diag, std::forward<U>(args)...);
}

template <typename... T, typename... U>
static void diagnose(ASTContext &context, SourceLoc loc, Diag<T...> diag,
                     U &&...args) {
  // If for testing reasons we want to return that we emitted an error but not
  // emit the actual error itself, return early.
  if (SilentlyEmitDiagnostics)
    return;

  context.Diags.diagnose(loc, diag, std::forward<U>(args)...);
}

/// If \p value is only used as the callee of a call, return that call.
static FullApplySite getCallOfCallee(SILValue value) {
  auto *user = getSingleNonDebugUser(value);
  if (!user)
    return FullApplySite();
  auto apply = FullApplySite::isa(user);
  if (!apply || apply.getCallee() != value)
    return FullApplySite();
  return apply;
}

/// If \p user consumes \p markedValue, or a function value projected from it,
/// by calling it, return the type of the function that it calls. Looks through
/// a copy or a load whose only use is the callee of the call, and through a
/// destructure, which the object checker forms to call a stored function value
/// of a borrowed aggregate.
static CanSILFunctionType
getConsumingCalleeType(MarkUnresolvedNonCopyableValueInst *markedValue,
                       SILInstruction *user) {
  FullApplySite apply;
  if (isa<CopyValueInst, LoadInst>(user)) {
    apply = getCallOfCallee(cast<SingleValueInstruction>(user));
  } else if (isa<DestructureStructInst, DestructureTupleInst>(user)) {
    // Every other element must only be destroyed, so that the call is the
    // only reason for the destructure.
    for (auto result : user->getResults()) {
      if (auto call = getCallOfCallee(result)) {
        if (apply)
          return CanSILFunctionType();
        apply = call;
        continue;
      }
      if (!result->getType().isTrivial(*user->getFunction()) &&
          !llvm::all_of(getNonDebugUses(result), [](Operand *use) {
            return isa<DestroyValueInst>(use->getUser());
          }))
        return CanSILFunctionType();
    }
  } else if ((apply = FullApplySite::isa(user))) {
    // The consumed value must be the callee. If the callee is the marked
    // value, a consumed argument must be some other value. Otherwise, the call
    // only consumes the callee if it consumes no argument.
    auto isMarkedValue = [&](SILValue value) {
      return lookThroughOwnershipInsts(value) == markedValue;
    };
    bool calleeIsMarkedValue = isMarkedValue(apply.getCallee());
    for (auto &op : apply.getArgumentOperands()) {
      if (!apply.getArgumentConvention(op).isOwnedConventionInCaller())
        continue;
      if (!calleeIsMarkedValue || isMarkedValue(op.get()))
        return CanSILFunctionType();
    }
  }
  if (!apply)
    return CanSILFunctionType();

  auto calleeTy = apply.getCallee()->getType().getAs<SILFunctionType>();
  if (!calleeTy || !calleeTy->isCallConsuming())
    return CanSILFunctionType();
  return calleeTy;
}

/// Emit \p note at \p user, which consumes \p markedValue. If \p user consumes
/// it by calling a function, emit \p callNote instead, which explains that
/// the call consumes the function.
static void diagnoseConsumingUse(
    ASTContext &context, MarkUnresolvedNonCopyableValueInst *markedValue,
    SILInstruction *user,
    Diag<> note = diag::sil_movechecking_consuming_use_here,
    Diag<StringRef> callNote = diag::sil_movechecking_consumed_by_call_here) {
  if (auto calleeTy = getConsumingCalleeType(markedValue, user)) {
    diagnose(
        context, user, callNote,
        getExecutionSemanticsAttrSpelling(*calleeTy->getExecutionSemantics()));
    return;
  }
  diagnose(context, user, note);
}

/// Returns true if \p user consumes \p markedValue itself by calling it, as
/// opposed to consuming a value that is projected from it.
static bool isCallOfMarkedValue(MarkUnresolvedNonCopyableValueInst *markedValue,
                                SILInstruction *user) {
  auto calleeTy = getConsumingCalleeType(markedValue, user);
  if (!calleeTy)
    return false;
  auto markedTy = markedValue->getType().getObjectType();
  return markedTy.getASTType() == calleeTy;
}

/// Emit an error that \p markedValue is consumed by both \p firstUser and
/// \p secondUser. If both of them call \p markedValue, say that it is called
/// more than once instead.
static void diagnoseConsumedMoreThanOnce(
    ASTContext &context, MarkUnresolvedNonCopyableValueInst *markedValue,
    StringRef varName, SILInstruction *firstUser, SILInstruction *secondUser) {
  if (isCallOfMarkedValue(markedValue, firstUser) &&
      isCallOfMarkedValue(markedValue, secondUser)) {
    diagnose(context, markedValue,
             diag::sil_movechecking_value_called_more_than_once, varName);
    diagnose(context, firstUser, diag::sil_movechecking_called_here);
    diagnose(context, secondUser, diag::sil_movechecking_called_again_here);
    return;
  }

  diagnose(context, markedValue,
           diag::sil_movechecking_owned_value_consumed_more_than_once, varName);
  diagnoseConsumingUse(context, markedValue, firstUser);
  diagnoseConsumingUse(context, markedValue, secondUser,
                       diag::sil_movechecking_consumed_again_here,
                       diag::sil_movechecking_consumed_again_by_call_here);
}

/// Emit an error that \p markedValue is consumed by \p user in a loop, with
/// \p consumedNote at \p user if \p user doesn't call \p markedValue.
static void diagnoseConsumedInALoop(
    ASTContext &context, MarkUnresolvedNonCopyableValueInst *markedValue,
    StringRef varName, SILInstruction *user, Diag<> consumedNote) {
  if (isCallOfMarkedValue(markedValue, user)) {
    diagnose(context, markedValue,
             diag::sil_movechecking_value_called_in_a_loop, varName);
    diagnose(context, user, diag::sil_movechecking_called_in_loop_here);
    return;
  }
  diagnose(context, markedValue,
           diag::sil_movechecking_value_consumed_in_a_loop, varName);
  diagnose(context, user, consumedNote);
}

static void getVariableNameForValue(MarkUnresolvedNonCopyableValueInst *mmci,
                                    SmallString<64> &resultingString) {
  VariableNameInferrer inferrer(mmci->getFunction(), resultingString);
  if (inferrer.tryInferNameFromUses(mmci))
    return;
  // A field of a copyable struct may be projected from a temporary or another
  // unnamed value, in which case the field is named on its own.
  if (auto *sea = noncopyable::getFieldOfCopyableStruct(
          stripAccessMarkers(mmci->getOperand()))) {
    if (!inferrer.inferByWalkingUsesToDefsReturningRoot(mmci->getOperand()))
      resultingString += sea->getField()->getName().str();
    return;
  }
  inferrer.inferByWalkingUsesToDefs(mmci->getOperand());
}

//===----------------------------------------------------------------------===//
//                           MARK: Misc Diagnostics
//===----------------------------------------------------------------------===//

void DiagnosticEmitter::emitCheckerDoesntUnderstandDiagnostic(
    MarkUnresolvedNonCopyableValueInst *markedValue) {
  // If we failed to canonicalize ownership, there was something in the SIL
  // that copy propagation did not understand. Emit a we did not understand
  // error.
  if (markedValue->getType().isMoveOnlyWrapped()) {
    diagnose(
        fn->getASTContext(), markedValue,
        diag::sil_movechecking_not_understand_consumable_and_assignable);
  } else {
    diagnose(fn->getASTContext(), markedValue,
             diag::sil_movechecking_not_understand_moveonly);
  }
  registerDiagnosticEmitted(markedValue);
  emittedCheckerDoesntUnderstandDiagnostic = true;
}

void DiagnosticEmitter::emitCheckedMissedCopyError(SILInstruction *copyInst) {
  diagnose(copyInst->getFunction()->getASTContext(), copyInst,
           diag::sil_movechecking_bug_missed_copy);
}

void DiagnosticEmitter::emitReinitAfterDiscardError(SILInstruction *badReinit,
                                                    SILInstruction *discard) {
  assert(isa<DropDeinitInst>(discard));
  assert(badReinit->getLoc() && "missing loc!");
  assert(discard->getLoc() && "missing loc!");

  diagnose(badReinit->getFunction()->getASTContext(),
           badReinit,
           diag::sil_movechecking_reinit_after_discard);

  diagnose(discard->getFunction()->getASTContext(), discard,
           diag::sil_movechecking_discard_self_here);
}

void DiagnosticEmitter::emitMissingConsumeInDiscardingContext(
    SILInstruction *leftoverDestroy,
    SILInstruction *discard) {
  assert(isa<DropDeinitInst>(discard));

  // A good location is one that has some connection with the original source
  // and corresponds to an exit of the function.
  auto hasGoodLocation = [](SILInstruction *si) -> bool {
    if (!si)
      return false;

    SILLocation loc = si->getLoc();
    if (loc.isNull())
      return false;

    switch (loc.getKind()) {
    case SILLocation::ReturnKind:
    case SILLocation::ImplicitReturnKind:
      return true;

    case SILLocation::RegularKind: {
      Decl *decl = loc.getAsASTNode<Decl>();
      if (decl && isa<AbstractFunctionDecl>(decl)) {
        // Having the function itself as a location results in a location at the
        // first line of the function.  Find another location.
        return false;
      }
      Stmt *stmt = loc.getAsASTNode<Stmt>();
      if (!stmt)
        return true; // For non-statements, assume it is exiting the func.

      // Prefer statements that can possibly lead to an exit of the function.
      // This is determined by whether the statement causes an exit of a
      // lexical scope; so a 'break' counts but not a 'continue'.
      switch (stmt->getKind()) {
      case StmtKind::Throw:
      case StmtKind::Return:
      case StmtKind::Yield:
      case StmtKind::Break:
      case StmtKind::Then:
      case StmtKind::Fail:
      case StmtKind::PoundAssert:
        return true;

      case StmtKind::Continue:
      case StmtKind::Brace:
      case StmtKind::Defer:
      case StmtKind::If:
      case StmtKind::Guard:
      case StmtKind::While:
      case StmtKind::Do:
      case StmtKind::DoCatch:
      case StmtKind::RepeatWhile:
      case StmtKind::ForEach:
      case StmtKind::Switch:
      case StmtKind::Case:
      case StmtKind::Fallthrough:
      case StmtKind::Discard:
      case StmtKind::Opaque:
        return false;
      };
    }

    case SILLocation::InlinedKind:
    case SILLocation::MandatoryInlinedKind:
    case SILLocation::CleanupKind:
    case SILLocation::ArtificialUnreachableKind:
      return false;
    }
    llvm_unreachable("covered switch");
  };

  // An instruction corresponding to the logical place where the value is
  // destroyed. Ideally an exit point of the function reachable from here or
  // some relevant statement.
  SILInstruction *destroyPoint = leftoverDestroy;
  if (!hasGoodLocation(destroyPoint)) {
    // Search for a nearby function exit reachable from this destroy. We do this
    // because the move checker may have injected or hoisted an existing
    // destroy from leaf blocks to some earlier point. For example, if 'd'
    // represents a destroy of self, then we may have this CFG:
    //
    //        before:      after:
    //           .          d
    //          / \        / \
    //         d   d      .   .
    //
    BasicBlockWorkqueue bfsWorklist = {destroyPoint->getParent()};
    while (auto *bb = bfsWorklist.pop()) {
      TermInst *term = bb->getTerminator();

      // Looking for a block that exits the function or terminates the program.
      if (term->isFunctionExiting() || term->isProgramTerminating()) {
        SILInstruction *candidate = term;

        // Walk backwards until we find an instruction with any source location.
        // Sometimes a terminator like 'unreachable' may not have one, but one
        // of the preceding instructions will.
        while (candidate && candidate->getLoc().isNull())
          candidate = candidate->getPreviousInstruction();

        if (candidate && candidate->getLoc()) {
          destroyPoint = candidate;
          break;
        }
      }

      for (auto *nextBB : term->getSuccessorBlocks())
        bfsWorklist.pushIfNotVisited(nextBB);
    }
  }

  assert(destroyPoint->getLoc() && "missing loc!");
  assert(discard->getLoc() && "missing loc!");

  diagnose(leftoverDestroy->getFunction()->getASTContext(),
           destroyPoint,
           diag::sil_movechecking_discard_missing_consume_self);

  diagnose(discard->getFunction()->getASTContext(), discard,
            diag::sil_movechecking_discard_self_here);
}

//===----------------------------------------------------------------------===//
//                          MARK: Object Diagnostics
//===----------------------------------------------------------------------===//

void DiagnosticEmitter::emitObjectGuaranteedDiagnostic(
    MarkUnresolvedNonCopyableValueInst *markedValue) {
  auto &astContext = fn->getASTContext();
  SmallString<64> varName;
  getVariableNameForValue(markedValue, varName);

  // See if we have any closure capture uses and emit a better diagnostic.
  if (getCanonicalizer().hasPartialApplyConsumingUse()) {
    diagnose(astContext, markedValue,
             diag::sil_movechecking_borrowed_parameter_captured_by_closure,
             varName);
    emitObjectDiagnosticsForPartialApplyUses(varName);
    registerDiagnosticEmitted(markedValue);
  }

  // If we do not have any non-partial apply consuming uses... just exit early.
  if (!getCanonicalizer().hasNonPartialApplyConsumingUse())
    return;

  registerDiagnosticEmitted(markedValue);

  // Check if this value is closure captured. In such a case, emit a special
  // error.
  if (auto *fArg = dyn_cast<SILFunctionArgument>(
          lookThroughCopyValueInsts(markedValue->getOperand()))) {
    if (fArg->isClosureCapture()) {
      diagnose(astContext, markedValue,
               diag::sil_movechecking_capture_consumed,
               varName);
      emitObjectDiagnosticsForGuaranteedUses(
          markedValue, true /*ignore partial apply uses*/);
      registerDiagnosticEmitted(markedValue);
      return;
    }
  }

  // If every consume is a call of the borrowed function value, say so.
  auto isCall = [&](SILInstruction *user) {
    return OSSACanonicalizer::isPartialApplyUser(user) ||
           isCallOfMarkedValue(markedValue, user);
  };
  if (llvm::all_of(getCanonicalizer().consumingUsesNeedingCopy, isCall) &&
      llvm::all_of(getCanonicalizer().consumingBoundaryUsers, isCall)) {
    diagnose(astContext, markedValue,
             diag::sil_movechecking_guaranteed_value_called, varName);
  } else {
    diagnose(astContext, markedValue,
             diag::sil_movechecking_guaranteed_value_consumed, varName);
  }

  emitObjectDiagnosticsForGuaranteedUses(markedValue,
                                         true /*ignore partial apply uses*/);
}

void DiagnosticEmitter::emitObjectOwnedDiagnostic(
    MarkUnresolvedNonCopyableValueInst *markedValue) {
  registerDiagnosticEmitted(markedValue);

  auto &astContext = fn->getASTContext();
  SmallString<64> varName;
  getVariableNameForValue(markedValue, varName);

  // Ok we know that we are going to emit an error. Lets use a little more
  // compile time to emit a nice error.
  InstructionSet consumingUserSet(markedValue->getFunction());
  InstructionSet nonConsumingUserSet(markedValue->getFunction());
  llvm::SmallDenseMap<SILBasicBlock *, SILInstruction *, 8>
      consumingBlockToUserMap;
  llvm::SmallDenseMap<SILBasicBlock *, SILInstruction *, 8>
      nonConsumingBlockToUserMap;

  // NOTE: We use all lifetime ending and non-lifetime ending users to ensure
  // that we properly identify cases where the actual boundary use is in a loop
  // further down the loop nest from our original use. In such a case, it will
  // not be identified as part of the boundary and instead we will identify a
  // boundary edge which does not provide us with something that we want to
  // error upon.
  for (auto *user : getCanonicalizer().canonicalizer.getLifetimeEndingUsers()) {
    consumingUserSet.insert(user);
    consumingBlockToUserMap.try_emplace(user->getParent(), user);
  }
  for (auto *user :
       getCanonicalizer().canonicalizer.getNonLifetimeEndingUsers()) {
    nonConsumingUserSet.insert(user);
    nonConsumingBlockToUserMap.try_emplace(user->getParent(), user);
  }

  // Now for each consuming use that needs a copy...
  for (auto *user : getCanonicalizer().consumingUsesNeedingCopy) {
    // First search from user to the end of the block for one of our boundary
    // uses and if it is in the block, emit an error and continue.
    bool foundSingleBlockError = false;
    for (auto ii = std::next(user->getIterator()),
              ie = user->getParent()->end();
         ii != ie; ++ii) {
      if (consumingUserSet.contains(&*ii)) {
        foundSingleBlockError = true;
        diagnoseConsumedMoreThanOnce(astContext, markedValue, varName, user,
                                     &*ii);
        break;
      }

      if (nonConsumingUserSet.contains(&*ii)) {
        foundSingleBlockError = true;
        diagnose(astContext, markedValue,
                 diag::sil_movechecking_value_used_after_consume, varName);
        diagnoseConsumingUse(astContext, markedValue, user);
        diagnose(astContext, &*ii,
                 diag::sil_movechecking_nonconsuming_use_here);
        break;
      }
    }

    // If we found a single block error for this user, continue.
    if (foundSingleBlockError)
      continue;

    // Otherwise, the reason why the consuming use needs to be copied is in a
    // successor block. Lets go look for that user.
    BasicBlockWorklist worklist(markedValue->getFunction());
    for (auto *succBlock : user->getParent()->getSuccessorBlocks())
      worklist.push(succBlock);
    while (auto *nextBlock = worklist.pop()) {
      // First, check if we are visiting the same block as our user block. In
      // such a case, we found a consuming use within a loop.
      if (nextBlock == user->getParent()) {
        diagnoseConsumedInALoop(astContext, markedValue, varName, user,
                                diag::sil_movechecking_consumed_in_loop_here);
        break;
      }

      {
        auto iter = consumingBlockToUserMap.find(nextBlock);
        if (iter != consumingBlockToUserMap.end()) {
          // We found it... emit the error and break.
          diagnoseConsumedMoreThanOnce(astContext, markedValue, varName, user,
                                       iter->second);
          break;
        }
      }

      {
        auto iter = nonConsumingBlockToUserMap.find(nextBlock);
        if (iter != nonConsumingBlockToUserMap.end()) {
          // We found it... emit the error and break.
          diagnose(astContext, markedValue,
                   diag::sil_movechecking_value_used_after_consume, varName);
          diagnoseConsumingUse(astContext, markedValue, user);
          diagnose(astContext, iter->second,
                   diag::sil_movechecking_nonconsuming_use_here);
          break;
        }
      }

      // If we didn't break, keep walking successors we haven't seen yet.
      for (auto *succBlock : nextBlock->getSuccessorBlocks()) {
        worklist.pushIfNotVisited(succBlock);
      }
    }
  }
}

void DiagnosticEmitter::emitObjectDiagnosticsForGuaranteedUses(
    MarkUnresolvedNonCopyableValueInst *markedValue,
    bool ignorePartialApplyUses) const {
  auto &astContext = fn->getASTContext();

  for (auto *consumingUser : getCanonicalizer().consumingUsesNeedingCopy) {
    if (ignorePartialApplyUses &&
        OSSACanonicalizer::isPartialApplyUser(consumingUser))
      continue;
    diagnoseConsumingUse(astContext, markedValue, consumingUser);
  }

  for (auto *user : getCanonicalizer().consumingBoundaryUsers) {
    if (ignorePartialApplyUses && OSSACanonicalizer::isPartialApplyUser(user))
      continue;

    diagnoseConsumingUse(astContext, markedValue, user);
  }
}

void DiagnosticEmitter::emitObjectDiagnosticsForPartialApplyUses(
    StringRef capturedVarName) const {
  auto &astContext = fn->getASTContext();

  for (auto *user : getCanonicalizer().consumingUsesNeedingCopy) {
    if (!OSSACanonicalizer::isPartialApplyUser(user))
      continue;
    diagnose(astContext,
             user,
             diag::sil_movechecking_consuming_closure_use_here,
             capturedVarName);
  }

  for (auto *user : getCanonicalizer().consumingBoundaryUsers) {
    if (!OSSACanonicalizer::isPartialApplyUser(user))
      continue;

    diagnose(astContext,
             user,
             diag::sil_movechecking_consuming_closure_use_here,
             capturedVarName);
  }
}

//===----------------------------------------------------------------------===//
//                         MARK: Address Diagnostics
//===----------------------------------------------------------------------===//

static bool isClosureCapture(MarkUnresolvedNonCopyableValueInst *markedValue) {
  SILValue val = markedValue->getOperand();

  // Sometimes we've mark-must-check'd a begin_access.
  val = stripAccessMarkers(val);

  // look past any project-box
  if (auto *pbi = dyn_cast<ProjectBoxInst>(val))
    val = pbi->getOperand();

  if (auto *fArg = dyn_cast<SILFunctionArgument>(val))
    return fArg->isClosureCapture();

  return false;
}

void DiagnosticEmitter::emitAddressExclusivityHazardDiagnostic(
    MarkUnresolvedNonCopyableValueInst *markedValue,
    SILInstruction *consumingUser) {
  if (!useWithDiagnostic.insert(consumingUser).second)
    return;
  registerDiagnosticEmitted(markedValue);

  auto &astContext = markedValue->getFunction()->getASTContext();
  SmallString<64> varName;
  getVariableNameForValue(markedValue, varName);

  LLVM_DEBUG(llvm::dbgs() << "Emitting error for exclusivity!\n");
  LLVM_DEBUG(llvm::dbgs() << "    Mark: " << *markedValue);
  LLVM_DEBUG(llvm::dbgs() << "    Consuming use: " << *consumingUser);

  diagnose(astContext, markedValue,
           diag::sil_movechecking_bug_exclusivity_violation, varName);
  diagnose(astContext, consumingUser,
           diag::sil_movechecking_consuming_use_here);
}

void DiagnosticEmitter::emitAddressDiagnostic(
    MarkUnresolvedNonCopyableValueInst *markedValue,
    SILInstruction *lastLiveUser, SILInstruction *violatingUser,
    bool isUseConsuming, std::optional<ScopeRequiringFinalInit> scopeKind) {
  if (!useWithDiagnostic.insert(violatingUser).second)
    return;
  registerDiagnosticEmitted(markedValue);

  auto &astContext = markedValue->getFunction()->getASTContext();
  SmallString<64> varName;
  getVariableNameForValue(markedValue, varName);

  LLVM_DEBUG(llvm::dbgs() << "Emitting error!\n");
  LLVM_DEBUG(llvm::dbgs() << "    Mark: " << *markedValue);
  LLVM_DEBUG(llvm::dbgs() << "    Last Live Use: " << *lastLiveUser);
  LLVM_DEBUG(llvm::dbgs() << "    Last Live Use Is Consuming? "
                          << (isUseConsuming ? "yes" : "no") << '\n');
  LLVM_DEBUG(llvm::dbgs() << "    Violating Use: " << *violatingUser);

  // If our liveness use is the same as our violating use, then we know that we
  // had a loop. Give a better diagnostic.
  if (lastLiveUser == violatingUser) {
    diagnoseConsumedInALoop(astContext, markedValue, varName, violatingUser,
                            diag::sil_movechecking_consuming_use_here);
    return;
  }

  if (scopeKind.has_value()) {
    switch (scopeKind.value()) {
    case ScopeRequiringFinalInit::InoutArgument:
      diagnose(astContext, markedValue,
               diag::sil_movechecking_not_reinitialized_before_end_of_function,
               varName, isClosureCapture(markedValue));
      break;
    case ScopeRequiringFinalInit::Coroutine:
      diagnose(astContext, markedValue,
               diag::sil_movechecking_not_reinitialized_before_end_of_coroutine,
               varName);
      break;
    case ScopeRequiringFinalInit::ModifyMemoryAccess:
      diagnose(astContext, markedValue,
               diag::sil_movechecking_not_reinitialized_before_end_of_access,
               varName, isClosureCapture(markedValue));
      break;
    }
    diagnoseConsumingUse(astContext, markedValue, violatingUser);
    return;
  }

  // In a `deinit`, the `self` value is implicitly consumed, marked by an
  // implicit `drop_deinit` instruction. In this situation, it isn't helpful to
  // point at the `drop_deinit` itself as a "consuming use" as if the developer
  // had written it, so instead explain the limitation more directly.
  auto violatingLoc = violatingUser->getLoc();
  if (violatingLoc.isImplicit()) {
    auto violatingParam = violatingLoc.getAsASTNode<ParamDecl>();
    if (isa<DropDeinitInst>(violatingUser)
        && violatingParam
        && violatingParam->isSelfParameter()
        && isa<DestructorDecl>(violatingParam->getDeclContext())) {
      diagnose(astContext, lastLiveUser,
               isUseConsuming
                 ? diag::sil_movechecking_consume_entire_self_in_deinit
                 : diag::sil_movechecking_mutate_entire_self_in_deinit,
               violatingParam->getTypeInContext());
      return;
    }
  }

  // First if we are consuming emit an error for no implicit copy semantics.
  if (isUseConsuming) {
    diagnoseConsumedMoreThanOnce(astContext, markedValue, varName,
                                 violatingUser, lastLiveUser);
    return;
  }

  // Otherwise, use the "used after consuming use" error.
  diagnose(astContext, markedValue,
           diag::sil_movechecking_value_used_after_consume, varName);
  diagnoseConsumingUse(astContext, markedValue, violatingUser);
  diagnose(astContext, lastLiveUser,
           diag::sil_movechecking_nonconsuming_use_here);
}

void DiagnosticEmitter::emitInOutEndOfFunctionDiagnostic(
    MarkUnresolvedNonCopyableValueInst *markedValue,
    SILInstruction *violatingUser) {
  if (!useWithDiagnostic.insert(violatingUser).second)
    return;
  registerDiagnosticEmitted(markedValue);

  assert(cast<SILFunctionArgument>(markedValue->getOperand())
             ->getArgumentConvention()
             .isInoutConvention() &&
         "Expected markedValue to be on an inout");

  auto &astContext = markedValue->getFunction()->getASTContext();
  SmallString<64> varName;
  getVariableNameForValue(markedValue, varName);

  LLVM_DEBUG(llvm::dbgs() << "Emitting inout error error!\n");
  LLVM_DEBUG(llvm::dbgs() << "    Mark: " << *markedValue);
  LLVM_DEBUG(llvm::dbgs() << "    Violating Use: " << *violatingUser);

  // Otherwise, we need to do no implicit copy semantics. If our last use was
  // consuming message:
  diagnose(
      astContext, markedValue,
      diag::sil_movechecking_not_reinitialized_before_end_of_function,
      varName, isClosureCapture(markedValue));
  diagnoseConsumingUse(astContext, markedValue, violatingUser);
}

void DiagnosticEmitter::emitAddressDiagnosticNoCopy(
    MarkUnresolvedNonCopyableValueInst *markedValue,
    SILInstruction *consumingUser) {
  if (!useWithDiagnostic.insert(consumingUser).second)
    return;

  auto &astContext = markedValue->getFunction()->getASTContext();
  SmallString<64> varName;
  getVariableNameForValue(markedValue, varName);

  LLVM_DEBUG(llvm::dbgs() << "Emitting no copy error!\n");
  LLVM_DEBUG(llvm::dbgs() << "    Mark: " << *markedValue);
  LLVM_DEBUG(llvm::dbgs() << "    Consuming Use: " << *consumingUser);

  // Otherwise, we need to do no implicit copy semantics. If our last use was
  // consuming message:
  diagnose(astContext, markedValue,
           isCallOfMarkedValue(markedValue, consumingUser)
               ? diag::sil_movechecking_guaranteed_value_called
               : diag::sil_movechecking_guaranteed_value_consumed,
           varName);
  diagnoseConsumingUse(astContext, markedValue, consumingUser);
  registerDiagnosticEmitted(markedValue);
}

void DiagnosticEmitter::emitObjectDestructureNeededWithinBorrowBoundary(
    MarkUnresolvedNonCopyableValueInst *markedValue,
    SILInstruction *destructureNeedingUser,
    TypeTreeLeafTypeRange destructureSpan,
    FieldSensitivePrunedLivenessBoundary &boundary) {
  if (!useWithDiagnostic.insert(destructureNeedingUser).second)
    return;

  auto &astContext = markedValue->getFunction()->getASTContext();
  SmallString<64> varName;
  getVariableNameForValue(markedValue, varName);

  LLVM_DEBUG(llvm::dbgs() << "Emitting destructure can't be created error!\n");
  LLVM_DEBUG(llvm::dbgs() << "    Mark: " << *markedValue);
  LLVM_DEBUG(llvm::dbgs() << "    Destructure Needing Use: "
                          << *destructureNeedingUser);

  diagnose(astContext, markedValue,
           diag::sil_movechecking_use_after_partial_consume, varName);
  diagnose(astContext, destructureNeedingUser,
           diag::sil_movechecking_partial_consume_here);

  // Only emit errors for last users that overlap with our needed destructure
  // bits.
  for (auto pair : boundary.getLastUsers()) {
    if (llvm::any_of(destructureSpan.getRange(),
                     [&](unsigned index) { return pair.second.test(index); })) {
      LLVM_DEBUG(llvm::dbgs()
                 << "    Destructure Boundary Use: " << *pair.first);
      diagnose(astContext, pair.first, diag::sil_movechecking_nonconsuming_use_here);
    }
  }
  registerDiagnosticEmitted(markedValue);
}

void DiagnosticEmitter::emitObjectInstConsumesValueTwice(
    MarkUnresolvedNonCopyableValueInst *markedValue, Operand *firstUse,
    Operand *secondUse) {
  assert(firstUse->getUser() == secondUse->getUser());
  assert(firstUse->isConsuming());
  assert(secondUse->isConsuming());

  LLVM_DEBUG(llvm::dbgs() << "Emitting object consumes value twice error!\n");
  LLVM_DEBUG(llvm::dbgs() << "    Mark: " << *markedValue);
  LLVM_DEBUG(llvm::dbgs() << "    User: " << *firstUse->getUser());
  LLVM_DEBUG(llvm::dbgs() << "    First Conflicting Operand: "
                          << firstUse->getOperandNumber() << '\n');
  LLVM_DEBUG(llvm::dbgs() << "    Second Conflicting Operand: "
                          << secondUse->getOperandNumber() << '\n');

  auto &astContext = markedValue->getModule().getASTContext();
  SmallString<64> varName;
  getVariableNameForValue(markedValue, varName);
  diagnose(astContext, markedValue,
           diag::sil_movechecking_owned_value_consumed_more_than_once,
           varName);
  diagnose(astContext, firstUse->getUser(),
           diag::sil_movechecking_two_consuming_uses_here);
  registerDiagnosticEmitted(markedValue);
}

void DiagnosticEmitter::emitObjectInstConsumesAndUsesValue(
    MarkUnresolvedNonCopyableValueInst *markedValue, Operand *consumingUse,
    Operand *nonConsumingUse) {
  assert(consumingUse->getUser() == nonConsumingUse->getUser());
  assert(consumingUse->isConsuming());
  assert(!nonConsumingUse->isConsuming());

  LLVM_DEBUG(llvm::dbgs() << "Emitting object consumeed and used error!\n");
  LLVM_DEBUG(llvm::dbgs() << "    Mark: " << *markedValue);
  LLVM_DEBUG(llvm::dbgs() << "    User: " << *consumingUse->getUser());
  LLVM_DEBUG(llvm::dbgs() << "    Consuming Operand: "
                          << consumingUse->getOperandNumber() << '\n');
  LLVM_DEBUG(llvm::dbgs() << "    Non Consuming Operand: "
                          << nonConsumingUse->getOperandNumber() << '\n');

  auto &astContext = markedValue->getModule().getASTContext();
  SmallString<64> varName;
  getVariableNameForValue(markedValue, varName);
  diagnose(astContext, markedValue,
           diag::sil_movechecking_owned_value_consumed_and_used_at_same_time,
           varName);
  diagnose(astContext, consumingUse->getUser(),
           diag::sil_movechecking_consuming_and_non_consuming_uses_here);
  registerDiagnosticEmitted(markedValue);
}

void DiagnosticEmitter::emitAddressInstConsumesAndUsesValue(
    MarkUnresolvedNonCopyableValueInst *markedValue, SILInstruction *user) {
  LLVM_DEBUG(llvm::dbgs() << "Emitting address consumed and used error!\n");
  LLVM_DEBUG(llvm::dbgs() << "    Mark: " << *markedValue);
  LLVM_DEBUG(llvm::dbgs() << "    User: " << *user);

  auto &astContext = markedValue->getModule().getASTContext();
  SmallString<64> varName;
  getVariableNameForValue(markedValue, varName);
  diagnose(astContext, markedValue,
           diag::sil_movechecking_owned_value_consumed_and_used_at_same_time,
           varName);
  diagnose(astContext, user,
           diag::sil_movechecking_consuming_and_non_consuming_uses_here);
  registerDiagnosticEmitted(markedValue);
}

bool DiagnosticEmitter::emitGlobalOrClassFieldLoadedAndConsumed(
    MarkUnresolvedNonCopyableValueInst *markedValue) {
  SmallString<64> varName;
  getVariableNameForValue(markedValue, varName);

  SILValue operand = stripAccessMarkers(markedValue->getOperand());

  // is it a class?
  if (isa<RefElementAddrInst>(operand)) {
    diagnose(markedValue->getModule().getASTContext(),
             markedValue,
             diag::sil_movechecking_notconsumable_but_assignable_was_consumed,
             varName, /*class*/ 0);
    registerDiagnosticEmitted(markedValue);
    return true;
  }

  // is it a field of a copyable struct?
  if (noncopyable::getFieldOfCopyableStruct(operand)) {
    diagnose(markedValue->getModule().getASTContext(), markedValue,
             diag::sil_movechecking_notconsumable_but_assignable_was_consumed,
             varName, /*copyable struct*/ 2);
    registerDiagnosticEmitted(markedValue);
    return true;
  }

  // is it a global? A lazily initialized global (or a static property) is
  // reached through its addressor rather than a global_addr.
  bool isGlobal = isa<GlobalAddrInst>(operand);
  if (auto *ptrToAddr = dyn_cast<PointerToAddressInst>(operand))
    if (auto *apply = dyn_cast<ApplyInst>(ptrToAddr->getOperand()))
      if (auto *callee = apply->getReferencedFunctionOrNull())
        isGlobal = callee->isGlobalInit();
  if (isGlobal) {
    diagnose(markedValue->getModule().getASTContext(),
             markedValue,
             diag::sil_movechecking_notconsumable_but_assignable_was_consumed,
             varName, /*global*/ 1);
    registerDiagnosticEmitted(markedValue);
    return true;
  }

  return false;
}

void DiagnosticEmitter::emitNonConsumableStorageConsumed(
    MarkUnresolvedNonCopyableValueInst *markedValue) {
  if (!emitGlobalOrClassFieldLoadedAndConsumed(markedValue))
    emitAddressEscapingClosureCaptureLoadedAndConsumed(markedValue);
}

void DiagnosticEmitter::emitAddressEscapingClosureCaptureLoadedAndConsumed(
    MarkUnresolvedNonCopyableValueInst *markedValue) {
  SmallString<64> varName;
  getVariableNameForValue(markedValue, varName);
  diagnose(markedValue->getModule().getASTContext(),
           markedValue,
           diag::sil_movechecking_capture_consumed,
           varName);
  registerDiagnosticEmitted(markedValue);
}

void DiagnosticEmitter::emitPromotedBoxArgumentError(
    MarkUnresolvedNonCopyableValueInst *markedValue, SILFunctionArgument *arg) {
  auto &astContext = fn->getASTContext();
  SmallString<64> varName;
  getVariableNameForValue(markedValue, varName);

  registerDiagnosticEmitted(markedValue);

  // diagnose consume of capture within a closure
  diagnose(astContext,
           arg->getDecl()->getLoc(),
           diag::sil_movechecking_capture_consumed,
           varName);

  // Now for each consuming use that needs a copy...
  for (auto *user : getCanonicalizer().consumingUsesNeedingCopy) {
    diagnoseConsumingUse(astContext, markedValue, user);
  }

  for (auto *user : getCanonicalizer().consumingBoundaryUsers) {
    diagnoseConsumingUse(astContext, markedValue, user);
  }
}

void DiagnosticEmitter::emitCannotPartiallyMutateError(
    MarkUnresolvedNonCopyableValueInst *address, PartialMutationError error,
    SILInstruction *user, TypeTreeLeafTypeRange usedBits,
    PartialMutation kind) {

  TypeOffsetSizePair pair(usedBits);

  SmallString<128> pathString;
  auto rootType = address->getType();
  if (error.type != rootType) {
    llvm::raw_svector_ostream os(pathString);
    auto *fn = address->getFunction();
    pair.constructPathString(error.type, {rootType, fn}, rootType, fn, os);
  }

  auto &astContext = fn->getASTContext();

  SmallString<64> varName;
  getVariableNameForValue(address, varName);

  if (!pathString.empty())
    varName.append(pathString);

  switch (error) {
  case PartialMutationError::Kind::FeatureDisabled: {
    auto feature = partialMutationFeature(error.getKind());
    assert(feature);
    assert(!astContext.LangOpts.hasFeature(*feature));

    switch (kind) {
    case PartialMutation::Kind::Consume:
      diagnose(astContext, user, diag::sil_movechecking_cannot_destructure,
               varName);
      break;
    case PartialMutation::Kind::Reinit:
      diagnose(astContext, user, diag::sil_movechecking_cannot_partially_reinit,
               varName);
      diagnose(astContext, &kind.getEarlierConsumingUse(),
               diag::sil_movechecking_consuming_use_here);
      break;
    }
    registerDiagnosticEmitted(address);
    return;
  }
  case PartialMutationError::Kind::HasDeinit: {
    auto diagnostic = [&]() {
      switch (kind) {
      case PartialMutation::Kind::Consume:
        return diag::sil_movechecking_cannot_destructure_has_deinit;
      case PartialMutation::Kind::Reinit:
        return diag::sil_movechecking_cannot_partially_reinit_has_deinit;
      }
      llvm_unreachable("covered switch");
    }();
    diagnose(astContext, user, diagnostic, varName);
    registerDiagnosticEmitted(address);
    auto &nominal = error.getDeinitingNominal();
    SourceLoc deinitLoc;
    if (auto *deinit = nominal.getValueTypeDestructor()) {
      deinitLoc = deinit->getLoc(/*SerializedOK=*/false);
    } else if (auto *record = dyn_cast_or_null<clang::CXXRecordDecl>(
                   nominal.getClangDecl())) {
      if (auto *destructor = importer::findNonTrivialDestructor(record))
        deinitLoc = astContext.getClangModuleLoader()->importSourceLocation(
            destructor->getLocation());
    }
    if (!deinitLoc)
      return;
    astContext.Diags.diagnose(deinitLoc, diag::sil_movechecking_deinit_here);
    return;
  }
  case PartialMutationError::Kind::NonfrozenImportedType: {
    auto &nominal = error.getNonfrozenImportedNominal();
    auto diagnostic = [&]() {
      switch (kind) {
      case PartialMutation::Kind::Consume:
        return diag::sil_movechecking_cannot_destructure_imported_nonfrozen;
      case PartialMutation::Kind::Reinit:
        return diag::sil_movechecking_cannot_partially_reinit_nonfrozen;
      }
      llvm_unreachable("covered switch");
    }();
    diagnose(astContext, user, diagnostic, varName,
             nominal.getDeclaredInterfaceType(), nominal.getModuleContext());
    registerDiagnosticEmitted(address);
    return;
  }
  case PartialMutationError::Kind::NonfrozenUsableFromInlineType: {
    auto &nominal = error.getNonfrozenUsableFromInlineNominal();
    auto diagnostic = [&]() {
      switch (kind) {
      case PartialMutation::Kind::Consume:
        return diag::
            sil_movechecking_cannot_destructure_exported_usableFromInline_alwaysEmitIntoClient;
      case PartialMutation::Kind::Reinit:
        return diag::
            sil_movechecking_cannot_partially_reinit_exported_usableFromInline_alwaysEmitIntoClient;
      }
      llvm_unreachable("covered switch");
    }();
    diagnose(astContext, user, diagnostic, varName,
             nominal.getDeclaredInterfaceType());
    registerDiagnosticEmitted(address);
    return;
  }
  case PartialMutationError::Kind::ConsumeDuringDeinit: {
    astContext.Diags.diagnose(user->getLoc().getSourceLoc(),
                              diag::sil_movechecking_consume_during_deinit);
    return;
  }
  }
  llvm_unreachable("unhandled case");
}
