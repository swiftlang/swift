//===--- LoopUnroll.cpp - Loop unrolling ----------------------------------===//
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

#define DEBUG_TYPE "sil-loopunroll"


#include "swift/SIL/DebugUtils.h"
#include "swift/SIL/PatternMatch.h"
#include "swift/SIL/SILCloner.h"
#include "swift/SILOptimizer/Analysis/DeadEndBlocksAnalysis.h"
#include "swift/SILOptimizer/Analysis/DominanceAnalysis.h"
#include "swift/SILOptimizer/Analysis/IsSelfRecursiveAnalysis.h"
#include "swift/SILOptimizer/Analysis/LoopAnalysis.h"
#include "swift/SILOptimizer/PassManager/Passes.h"
#include "swift/SILOptimizer/PassManager/Transforms.h"
#include "swift/SILOptimizer/Utils/BasicBlockOptUtils.h"
#include "swift/SILOptimizer/Utils/CFGOptUtils.h"
#include "swift/SILOptimizer/Utils/LoopUtils.h"
#include "swift/SILOptimizer/Utils/OwnershipOptUtils.h"
#include "swift/SILOptimizer/Utils/PerformanceInlinerUtils.h"
#include "swift/SILOptimizer/Utils/SILInliner.h"
#include "swift/SILOptimizer/Utils/SILSSAUpdater.h"

using namespace swift;
using namespace swift::PatternMatch;

using llvm::MapVector;


namespace {

/// Clone the basic blocks in a loop.
///
/// Currently invalidates the DomTree.
class LoopCloner : public SILCloner<LoopCloner> {
  SILLoop *Loop;

  friend class SILInstructionVisitor<LoopCloner>;
  friend class SILCloner<LoopCloner>;

public:
  LoopCloner(SILLoop *Loop)
      : SILCloner<LoopCloner>(*Loop->getHeader()->getParent()), Loop(Loop),
        mustCloneScopes(false), scopeCloner(*Loop->getHeader()->getParent()) {

    // If any debug info-carrying instructions use a @pack_element type that was
    // opened inside the loop, we must clone the debug scopes. Otherwise, two
    // instances of the same variable (with the same scope, location and name)
    // from different iterations of the loop could have different types, after
    // the @pack_element type is replaced with the appropriate concrete type for
    // each iteration. This could cause a verification error.
    for (SILBasicBlock *BB : Loop->getBlocks()) {
      for (auto &inst : *BB) {
        if (auto opei = dyn_cast<OpenPackElementInst>(&inst)) {
          for (SILInstruction *user : opei->getUsers()) {
            DebugVarCarryingInst debugVarCarryingInst(user);
            if (debugVarCarryingInst.getKind() !=
                DebugVarCarryingInst::Kind::Invalid) {
              mustCloneScopes = true;
            }
          }
        }
      }
    }
  }

  /// Clone the basic blocks in the loop.
  void cloneLoop();

  void sinkAddressProjections();

  // Update SSA helper.
  void collectLoopLiveOutValues(
      MapVector<SILValue, SmallVector<SILValue, 8>> &LoopLiveOutValues);

protected:
  // SILCloner CRTP override.
  SILValue getMappedValue(SILValue V) {
    // Values defined outside the cloned region are used directly. The
    // exception is the arguments of the blocks the cloner creates when it
    // splits exit edges, which are mapped to the cloned block's arguments.
    if (auto *BB = V->getParentBlock()) {
      if (!Loop->contains(BB) && !ValueMap.count(V))
        return V;
    }
    return SILCloner<LoopCloner>::getMappedValue(V);
  }
  // SILCloner CRTP override.
  void postProcess(SILInstruction *Orig, SILInstruction *Cloned) {
    SILCloner<LoopCloner>::postProcess(Orig, Cloned);
  }

private:
  bool mustCloneScopes;
  ScopeCloner scopeCloner;
  const SILDebugScope *remapScope(const SILDebugScope *DS) {
    if (mustCloneScopes)
      return scopeCloner.getOrCreateClonedScope(DS);
    return SILCloner<LoopCloner>::remapScope(DS);
  }
};

} // end anonymous namespace

void LoopCloner::sinkAddressProjections() {
  SinkAddressProjections sinkProj;
  for (auto *bb : Loop->getBlocks()) {
    for (auto &inst : *bb) {
      for (auto res : inst.getResults()) {
        if (!res->getType().isAddress()) {
          continue;
        }
        for (auto use : res->getUses()) {
          auto *user = use->getUser();
          if (Loop->contains(user)) {
            continue;
          }
          bool canSink = sinkProj.analyzeAddressProjections(&inst);
          assert(canSink);
          sinkProj.cloneProjections();
        }
      }
    }
  }
}

void LoopCloner::cloneLoop() {
  SmallVector<SILBasicBlock *, 16> ExitBlocks;
  Loop->getExitBlocks(ExitBlocks);

  sinkAddressProjections();
  // Clone the entire loop.
  cloneReachableBlocks(Loop->getHeader(), ExitBlocks,
                       /*insertAfter*/Loop->getLoopLatch());
}

namespace {

/// A loop exit which is taken after a known number of iterations.
struct CountedLoopExit {
  /// The block which conditionally branches out of the loop. It dominates the
  /// latch, so it executes on every iteration of the loop.
  SILBasicBlock *ExitingBlock;

  /// Whether ExitingBlock exits the loop through the true or false successor
  /// of its `cond_br`.
  bool ExitsOnTrue;

  /// The number of times ExitingBlock executes if no other exit is taken. The
  /// last time, it exits the loop. This is the number of copies of the loop
  /// body needed to fully unroll the loop.
  uint64_t TripCount;
};

} // end anonymous namespace

static std::optional<CountedLoopExit> getMaxLoopTripCountBoundedByExitingBlock(
    SILLoop *Loop, SILBasicBlock *Preheader, SILBasicBlock *Header,
    SILBasicBlock *Latch, SILBasicBlock *Exiting) {

  // Get the loop exit condition.
  auto *CondBr = dyn_cast<CondBranchInst>(Exiting->getTerminator());
  if (!CondBr)
    return std::nullopt;

  // Match an add 1 or sub 1 recurrence.

  auto *Cmp = dyn_cast<BuiltinInst>(CondBr->getCondition());
  if (!Cmp)
    return std::nullopt;

  // Only accept integer comparison builtins.
  auto CmpBuiltinKind = Cmp->getBuiltinInfo().ID;
  switch (CmpBuiltinKind) {
  case BuiltinValueKind::ICMP_EQ:
  case BuiltinValueKind::ICMP_NE:
  case BuiltinValueKind::ICMP_SGE:
  case BuiltinValueKind::ICMP_SGT:
  case BuiltinValueKind::ICMP_SLE:
  case BuiltinValueKind::ICMP_SLT:
    break;
  default:
    return std::nullopt;
  }

  SILValue RecNext = Cmp->getArguments()[0];
  SILPhiArgument *RecArg;

  // Extra iterations implied by the structure of the loop.
  uint64_t Adjust = 0;
  auto *RecNextArg = dyn_cast<SILPhiArgument>(RecNext);
  if (RecNextArg) {
    // The exit condition may compare the header argument itself, i.e. the
    // value before the increment, instead of the incremented value. The "add 1"
    // pattern may occur later in the loop, and be passed as a Phi value from
    // the latch to the header.
    if (RecNextArg->getParent() != Header)
      return std::nullopt;

    auto IncomingFromLatch = RecNextArg->getIncomingPhiValue(Latch);
    if (!IncomingFromLatch)
      return std::nullopt;
    RecNext = IncomingFromLatch;

    // Comparing the value before the increment takes one more iteration to
    // reach the exit value.
    Adjust += 1;
  }

  // Whether the loop counter is incremented on each iteration. If not, it is
  // decremented on each iteration.
  bool stepWithAdd;
  // Match signed add/sub with overflow, unsigned add/sub with overflow and
  // add/sub without overflow.
  if (match(RecNext, m_TupleExtractOperation(
                         m_ApplyInst(BuiltinValueKind::SAddOver,
                                     m_SILPhiArgument(RecArg), m_One()),
                         0)) ||
      match(RecNext, m_TupleExtractOperation(
                         m_ApplyInst(BuiltinValueKind::UAddOver,
                                     m_SILPhiArgument(RecArg), m_One()),
                         0)) ||
      match(RecNext, m_ApplyInst(BuiltinValueKind::Add,
                                 m_SILPhiArgument(RecArg), m_One()))) {
    stepWithAdd = true;
  } else if (match(RecNext, m_TupleExtractOperation(
                                m_ApplyInst(BuiltinValueKind::SSubOver,
                                            m_SILPhiArgument(RecArg), m_One()),
                                0)) ||
             match(RecNext, m_TupleExtractOperation(
                                m_ApplyInst(BuiltinValueKind::USubOver,
                                            m_SILPhiArgument(RecArg), m_One()),
                                0)) ||
             match(RecNext, m_ApplyInst(BuiltinValueKind::Sub,
                                        m_SILPhiArgument(RecArg), m_One()))) {
    stepWithAdd = false;
  } else {
    return std::nullopt;
  }

  if (RecArg->getParent() != Header)
    return std::nullopt;

  // Whether the loop exit condition implies the loop will have an extra
  // iteration, given the direction of iteration.
  bool InequalityAdjust = false;

  // Identify the exit block and account for extra iterations due to the branch
  // condition's boundary cases. When stepping with sub, the handling of
  // "greater" and "less" is reversed.
  SILBasicBlock *Exit = CondBr->getTrueBB();
  if (stepWithAdd) {
    switch (CmpBuiltinKind) {
    case BuiltinValueKind::ICMP_EQ:
    case BuiltinValueKind::ICMP_SGE:
      break;
    case BuiltinValueKind::ICMP_SGT:
      InequalityAdjust = true;
      break;
    case BuiltinValueKind::ICMP_SLE:
      Exit = CondBr->getFalseBB();
      InequalityAdjust = true;
      break;
    case BuiltinValueKind::ICMP_NE:
    case BuiltinValueKind::ICMP_SLT:
      Exit = CondBr->getFalseBB();
      break;
    default:
      return std::nullopt;
    }
  } else {
    switch (CmpBuiltinKind) {
    case BuiltinValueKind::ICMP_EQ:
    case BuiltinValueKind::ICMP_SLE:
      break;
    case BuiltinValueKind::ICMP_SLT:
      InequalityAdjust = true;
      break;
    case BuiltinValueKind::ICMP_SGE:
      Exit = CondBr->getFalseBB();
      InequalityAdjust = true;
      break;
    case BuiltinValueKind::ICMP_NE:
    case BuiltinValueKind::ICMP_SGT:
      Exit = CondBr->getFalseBB();
      break;
    default:
      return std::nullopt;
    }
  }

  if (Loop->contains(Exit))
    return std::nullopt;

  auto *End = dyn_cast<IntegerLiteralInst>(Cmp->getArguments()[1]);
  if (!End)
    return std::nullopt;

  auto *Start = dyn_cast_or_null<IntegerLiteralInst>(
      RecArg->getIncomingPhiValue(Preheader));
  if (!Start)
    return std::nullopt;

  if (RecNext != RecArg->getIncomingPhiValue(Latch))
    return std::nullopt;

  // If stepping past End overflows, a wrapping counter never takes the exit.
  if (InequalityAdjust) {
    bool Overflow;
    APInt One(End->getValue().getBitWidth(), 1);
    if (stepWithAdd)
      (void)End->getValue().sadd_ov(One, Overflow);
    else
      (void)End->getValue().ssub_ov(One, Overflow);
    if (Overflow)
      return std::nullopt;
    // Add the extra iteration implied by the exit condition.
    Adjust += 1;
  }

  APInt MinVal, MaxVal;
  if (stepWithAdd) {
    MinVal = Start->getValue();
    MaxVal = End->getValue();
  } else {
    MaxVal = Start->getValue();
    MinVal = End->getValue();
  }
  if (MinVal.sgt(MaxVal))
    return std::nullopt;

  auto Dist = MaxVal - MinVal;
  if (Dist.isZero())
    return std::nullopt;

  // Ensure Dist has enough bits for Adjust to fit.
  if (!llvm::isUIntN(Dist.getBitWidth(), Adjust))
    return std::nullopt;

  bool overflow;
  Dist = Dist.uadd_ov(APInt(Dist.getBitWidth(), Adjust), overflow);

  if (overflow || Dist.getBitWidth() > 64)
    return std::nullopt;

  uint64_t TripCount = Dist.getZExtValue();

  return CountedLoopExit{Exiting, Exit == CondBr->getTrueBB(), TripCount};
}

/// Determine the number of iterations the loop is at most executed. The loop
/// might contain early exits so this is the maximum if no early exits are
/// taken.
static std::optional<CountedLoopExit>
getMaxLoopTripCount(SILLoop *Loop, SILBasicBlock *Preheader,
                    SILBasicBlock *Header, SILBasicBlock *Latch,
                    DominanceInfo *DT) {
  SmallVector<swift::SILBasicBlock *, 2> ExitingBlocks;
  Loop->getExitingBlocks(ExitingBlocks);

  for (SILBasicBlock *Exiting : ExitingBlocks) {
    // An exit only bounds the trip count if its condition is checked on every
    // iteration.
    if (!DT->dominates(Exiting, Latch))
      continue;

    auto CountedExit = getMaxLoopTripCountBoundedByExitingBlock(
        Loop, Preheader, Header, Latch, Exiting);
    if (CountedExit.has_value()) {
      return CountedExit;
    }
  }

  return std::nullopt;
}

/// A loop that iterates over the elements of a variadic generic pack uses its
/// induction variable (a header block argument) as the index operand of a
/// `dynamic_pack_index`.
static bool isPackIterationLoop(SILLoop *Loop) {
  for (auto *arg : Loop->getHeader()->getArguments()) {
    for (auto *use : arg->getUses()) {
      if (isa<DynamicPackIndexInst>(use->getUser()))
        return true;
    }
  }
  return false;
}

struct UnrollablePackLoopInfo {
  SILBasicBlock *header;
  unsigned depth;
};

/// Collect loop headers with an argument that is used as a dynamic pack index
/// by an `open_pack_element` instruction whose opened Pack types contain no
/// expansions. These are the headers of candidate loops for Pack Loop
/// Unrolling.
///
/// TODO: Avoid unrolling loops over homogeneous packs when possible. We must
/// unroll even loops over homogeneous packs in some cases; for example,
/// unrolling is necessary to eliminate `tuple_pack_element_addr` instructions
/// that use the dynamic pack index.
///
/// Returns an array containing each loop header and its depth.
static auto collectPackLoopHeaders(SILLoopInfo *LoopInfo, SILFunction *Fun) {
  llvm::SmallVector<UnrollablePackLoopInfo> packLoopHeaders;
  // Multiple `open_pack_element` instructions could use the same header
  // argument, so keep track of which ones we have already collected.
  BasicBlockSet collectedBlocks(Fun);

  for (auto *OutermostLoop : *LoopInfo) {
    for (auto *BB : OutermostLoop->getBlocks()) {
      for (auto &Inst : *BB) {
        // Match the pattern:
        // headerbb(%arg):
        //   dynamic_pack_index %arg
        //   (pack_pack_index)*
        //   open_pack_element ... of $Pack{Concrete, Types}
        auto *ope = dyn_cast<OpenPackElementInst>(&Inst);
        if (!ope)
          continue;
        auto *opeIdx = ope->getIndexOperand();
        while (auto *ppi = dyn_cast<PackPackIndexInst>(opeIdx)) {
          opeIdx = ppi->getSliceIndexOperand();
        }
        auto *dpi = dyn_cast<DynamicPackIndexInst>(opeIdx);
        if (!dpi)
          continue;
        auto *indexArg = dyn_cast<SILArgument>(dpi->getOperand());
        if (!indexArg || !LoopInfo->isLoopHeader(indexArg->getParent()))
          continue;

        // Check if every opened Pack type contains a list of non-pack expansion
        // (scalar) types.
        bool allScalar = true;
        ope->getOpenedGenericEnvironment()->forEachPackElementBinding(
            [&](ElementArchetypeType *elementArchetype, PackType *pack) {
              if (!allScalar)
                return;

              if (pack->getNumElements() == 0 || pack->containsPackExpansionType())
                allScalar = false;
            });

        if (allScalar &&
            !collectedBlocks.contains(indexArg->getParent())) {
          collectedBlocks.insert(indexArg->getParent());
          packLoopHeaders.push_back(
              {indexArg->getParent(),
               LoopInfo->getLoopDepth(indexArg->getParent())});
        }
      }
    }
  }

  return packLoopHeaders;
}

/// Check whether we can duplicate the instructions in the loop.
static bool canUnrollLoop(SILLoop *Loop, DeadEndBlocks *deb) {
  for (auto *BB : Loop->getBlocks()) {
    for (auto &Inst : *BB) {
      if (!canDuplicateLoopInstruction(Loop, &Inst, deb)) {
        return false;
      }
    }
  }
  return true;
}

/// Check whether we can duplicate the instructions in the loop and use a
/// heuristic that looks at the trip count and the cost of the instructions in
/// the loop to determine whether we should unroll this loop.
static bool canAndShouldUnrollLoop(SILLoop *Loop, uint64_t TripCount,
                                   IsSelfRecursiveAnalysis *SRA,
                                   DeadEndBlocks *deb) {
  assert(Loop->getSubLoops().empty() && "Expect innermost loops");
  if (TripCount > 32)
    return false;

  // We can unroll a loop if we can duplicate the instructions it holds.
  uint64_t Cost = 0;
  // Average number of instructions per basic block.
  // It is used to estimate the cost of the callee
  // inside a loop.
  const uint64_t InsnsPerBB = 4;
  // Use command-line threshold for unrolling.
  const uint64_t SILLoopUnrollThreshold = Loop->getBlocks().empty() ? 0 : 
    (Loop->getBlocks())[0]->getParent()->getModule().getOptions().UnrollThreshold;

  const bool isPackLoop = isPackIterationLoop(Loop);
  for (auto *BB : Loop->getBlocks()) {
    for (auto &Inst : *BB) {
      if (!canDuplicateLoopInstruction(Loop, &Inst, deb))
        return false;
      if (instructionInlineCost(Inst) != InlineCost::Free)
        ++Cost;
      if (auto AI = FullApplySite::isa(&Inst)) {
        auto Callee = AI.getCalleeFunction();
        // If the callee is unknown, it can be
        // devirtualized/specialized/always inlined later on which can lead to
        // code bloat, bailout. Pack-iteration loops are the exception: they
        // must be unrolled to devirtualize the witness methods
        // called on their pack elements, so don't bail out on their unknown
        // callees.
        if (!Callee && !isPackLoop) {
          return false;
        }
        if (Callee && getEligibleFunction(AI, InlineSelection::Everything, SRA)) {
          // If callee is rather big and potentially inlinable, it may be better
          // not to unroll, so that the body of the callee can be inlined later.
          Cost += Callee->size() * InsnsPerBB;
        }
      }
      if (Cost * TripCount > SILLoopUnrollThreshold)
        return false;
  }
  }
  return true;
}

/// Redirect the backedge of the current loop iteration's latch to the next
/// iteration's header.
static void redirectLatchToNextHeader(SILBasicBlock *Latch,
                                      SILBasicBlock *CurrentHeader,
                                      SILBasicBlock *NextIterationsHeader) {

  auto *CurrentTerminator = Latch->getTerminator();

  // We can either have a split backedge as our latch terminator.
  //   BackedgeBlock:
  //     br HeaderBlock
  //
  // Or a conditional branch back to the header.
  //   LatchBlock:
  //     ...
  //     cond_br %cond, ExitBlock, HeaderBlock
  //
  // Redirect the HeaderBlock target to the unrolled successor.

  // Handle the split backedge case.
  if (auto *Br = dyn_cast<BranchInst>(CurrentTerminator)) {
    SILBuilderWithScope(Br).createBranch(Br->getLoc(), NextIterationsHeader,
                                         Br->getArgs());
    Br->eraseFromParent();
    return;
  }

  // Otherwise, we have a conditional branch to the header.
  auto *CondBr = cast<CondBranchInst>(CurrentTerminator);
  if (CondBr->getTrueBB() == CurrentHeader) {
    SILBuilderWithScope(CondBr).createCondBranch(
        CondBr->getLoc(), CondBr->getCondition(), NextIterationsHeader,
        CondBr->getFalseBB());
  } else {
    assert(CondBr->getFalseBB() == CurrentHeader);
    SILBuilderWithScope(CondBr).createCondBranch(
        CondBr->getLoc(), CondBr->getCondition(), CondBr->getTrueBB(),
        NextIterationsHeader);
  }
  CondBr->eraseFromParent();
}

/// On the last iteration, the exit which bounds the trip count is always taken.
/// Replace its conditional branch with an unconditional branch out of the loop.
/// Because the exiting block dominates the latch, this makes the last
/// iteration's backedge unreachable.
static void foldLastIterationExit(SILBasicBlock *Exiting, bool ExitsOnTrue) {
  auto *CondBr = cast<CondBranchInst>(Exiting->getTerminator());
  // Cloning splits the edges from exiting blocks to exit blocks, so this is not
  // necessarily the original exit block.
  SILBasicBlock *Exit =
      ExitsOnTrue ? CondBr->getTrueBB() : CondBr->getFalseBB();
  SILBuilderWithScope(CondBr).createBranch(CondBr->getLoc(), Exit);
  CondBr->eraseFromParent();
}

/// Collect all the loop live out values in the map that maps original live out
/// value to live out value in the cloned loop.
void LoopCloner::collectLoopLiveOutValues(
    MapVector<SILValue, SmallVector<SILValue, 8>> &LoopLiveOutValues) {
  for (auto *Block : Loop->getBlocks()) {
    // Look at block arguments.
    for (auto *Arg : Block->getArguments()) {
      for (auto *Op : Arg->getUses()) {
        // Is this use outside the loop?
        if (!Loop->contains(Op->getUser())) {
          auto ArgumentValue = SILValue(Arg);
          if (!LoopLiveOutValues.count(ArgumentValue))
            LoopLiveOutValues[ArgumentValue].push_back(
                getMappedValue(ArgumentValue));
        }
      }
    }
    // And the instructions.
    for (auto &Inst : *Block) {
      for (SILValue result : Inst.getResults()) {
        for (auto *Op : result->getUses()) {
          // Ignore uses inside the loop.
          if (Loop->contains(Op->getUser()))
            continue;

          auto UsedValue = Op->get();
          assert(UsedValue == result && "Instructions must match");

          if (!LoopLiveOutValues.count(UsedValue))
            LoopLiveOutValues[UsedValue].push_back(getMappedValue(result));
        }
      }
    }
  }
}

static void
updateSSA(SILFunction *Fn, SILLoop *Loop,
          MapVector<SILValue, SmallVector<SILValue, 8>> &LoopLiveOutValues) {
  SILSSAUpdater SSAUp;
  for (auto &MapEntry : LoopLiveOutValues) {
    // Collect out of loop uses of this value.
    auto OrigValue = MapEntry.first;
    SmallVector<UseWrapper, 16> UseList;
    for (auto Use : OrigValue->getUses())
      if (!Loop->contains(Use->getUser()->getParent()))
        UseList.push_back(UseWrapper(Use));
    // Update SSA of use with the available values.
    SSAUp.initialize(Fn, OrigValue->getType(), OrigValue->getOwnershipKind());
    SSAUp.addAvailableValue(OrigValue->getParentBlock(), OrigValue);
    for (auto NewValue : MapEntry.second)
      SSAUp.addAvailableValue(NewValue->getParentBlock(), NewValue);
    SSAUp.rewriteUses(UseList);
  }
}

/// Fully unroll a loop that has a Preheader, Header, Latch & known max trip
/// count.
static bool unrollLoop(SILLoop *Loop, SILBasicBlock *Preheader,
                       SILBasicBlock *Header, SILBasicBlock *Latch,
                       const CountedLoopExit &CountedExit) {
  uint64_t MaxTripCount = CountedExit.TripCount;

  LLVM_DEBUG(llvm::dbgs() << "Unrolling loop in "
                          << Header->getParent()->getName()
                          << " " << *Loop << "\n");

  SmallVector<SILBasicBlock *, 16> Headers;
  Headers.push_back(Header);

  SmallVector<SILBasicBlock *, 16> Latches;
  Latches.push_back(Latch);

  MapVector<SILValue, SmallVector<SILValue, 8>> LoopLiveOutValues;

  // The counted exiting block of the last iteration.
  SILBasicBlock *LastExiting = CountedExit.ExitingBlock;

  // Copy the body MaxTripCount-1 times.
  for (uint64_t Cnt = 1; Cnt < MaxTripCount; ++Cnt) {
    // Clone the blocks in the loop.
    LoopCloner cloner(Loop);
    cloner.cloneLoop();
    Headers.push_back(cloner.getOpBasicBlock(Header));
    Latches.push_back(cloner.getOpBasicBlock(Latch));
    LastExiting = cloner.getOpBasicBlock(CountedExit.ExitingBlock);

    // Collect values defined in the loop but used outside. On the first
    // iteration we populate the map from original loop to cloned loop. On
    // subsequent iterations we only need to update this map with the values
    // from the new iteration's clone.
    if (Cnt == 1)
      cloner.collectLoopLiveOutValues(LoopLiveOutValues);
    else {
      for (auto &MapEntry : LoopLiveOutValues) {
        // Look it up in the value map.
        SILValue MappedValue = cloner.getOpValue(MapEntry.first);
        MapEntry.second.push_back(MappedValue);
        assert(MapEntry.second.size() == Cnt);
      }
    }
  }

  // Thread the loop clones by redirecting the loop latches to the successor
  // iteration's header.
  for (unsigned Iteration = 0, LastIteration = Latches.size() - 1;
       Iteration != LastIteration; ++Iteration) {
    redirectLatchToNextHeader(Latches[Iteration], Headers[Iteration],
                              Headers[Iteration + 1]);
  }

  // The last iteration always takes the counted exit.
  foldLastIterationExit(LastExiting, CountedExit.ExitsOnTrue);

  // Fixup SSA form for loop values used outside the loop.
  updateSSA(Loop->getFunction(), Loop, LoopLiveOutValues);
  return true;
}

/// Try to fully unroll the loop if we can determine the trip count and the trip
/// count is below a threshold.
static bool tryToUnrollLoop(SILLoop *Loop, IsSelfRecursiveAnalysis *SRA,
                            DeadEndBlocks *deb, DominanceInfo *DT) {
  assert(Loop->getSubLoops().empty() && "Expecting innermost loops");

  LLVM_DEBUG(llvm::dbgs() << "Trying to unroll loop : \n" << *Loop);
  auto *Preheader = Loop->getLoopPreheader();
  if (!Preheader)
    return false;

  auto *Latch = Loop->getLoopLatch();
  if (!Latch)
    return false;

  auto *Header = Loop->getHeader();

  std::optional<CountedLoopExit> CountedExit =
      getMaxLoopTripCount(Loop, Preheader, Header, Latch, DT);
  if (!CountedExit) {
    LLVM_DEBUG(llvm::dbgs() << "Not unrolling, did not find trip count\n");
    return false;
  }

  if (!canAndShouldUnrollLoop(Loop, CountedExit->TripCount, SRA, deb)) {
    LLVM_DEBUG(llvm::dbgs() << "Not unrolling, exceeds cost threshold\n");
    return false;
  }

  return unrollLoop(Loop, Preheader, Header, Latch, *CountedExit);
}

/// Try to fully unroll the loop if we can determine the trip count.
static bool tryToUnrollPackLoop(SILLoop *Loop, DeadEndBlocks *deb,
                                DominanceInfo *DT) {
  assert(isPackIterationLoop(Loop) && "Expecting dynamic pack loop");

  LLVM_DEBUG(llvm::dbgs() << "Trying to unroll pack loop : \n" << *Loop);
  auto *Preheader = Loop->getLoopPreheader();
  if (!Preheader)
    return false;

  auto *Latch = Loop->getLoopLatch();
  if (!Latch)
    return false;

  auto *Header = Loop->getHeader();

  std::optional<CountedLoopExit> CountedExit =
      getMaxLoopTripCount(Loop, Preheader, Header, Latch, DT);
  if (!CountedExit) {
    LLVM_DEBUG(llvm::dbgs() << "Not unrolling, did not find trip count\n");
    return false;
  }

  if (!canUnrollLoop(Loop, deb)) {
    LLVM_DEBUG(llvm::dbgs() << "Not unrolling, contains instruction(s) that "
                               "cannot be duplicated\n");
    return false;
  }

  return unrollLoop(Loop, Preheader, Header, Latch, *CountedExit);
}

// =============================================================================
//                                 Driver
// =============================================================================

static void cleanupAfterUnrolling(SILFunction *Fun, SILPassManager *PM) {
  updateAllGuaranteedPhis(PM, Fun);
  PM->invalidateAnalysis(Fun, SILAnalysis::InvalidationKind::FunctionBody);
  removeUnreachableBlocks(*Fun);
  if (Fun->needBreakInfiniteLoops())
    breakInfiniteLoops(PM, Fun);
  if (Fun->needCompleteLifetimes())
    completeAllLifetimes(PM, Fun);
}

namespace swift {
bool unrollPackLoopsInFunction(SILFunction *Fun, SILPassManager *PM) {
  SILLoopInfo *LoopInfo = PM->getAnalysis<SILLoopAnalysis>()->get(Fun);

  auto unrollablePackLoopHeaders = collectPackLoopHeaders(LoopInfo, Fun);

  if (unrollablePackLoopHeaders.empty())
    return false;

  DeadEndBlocks *deb = PM->getAnalysis<DeadEndBlocksAnalysis>()->get(Fun);
  DominanceInfo *dom = PM->getAnalysis<DominanceAnalysis>()->get(Fun);
  bool anyChanged = false;

  // Attempt to unroll every collected pack loop, deepest first. Unrolling an
  // inner loop does not affect the blocks outside it, so the set of
  // unrollable Pack loop headers is unaffected. This lets us avoid repeating
  // the analysis to precisely detect pack loops, which is non-trivial.
  llvm::sort(unrollablePackLoopHeaders,
             [&](const auto &a, const auto &b) { return a.depth > b.depth; });
  auto lastAnalysisDepth = unrollablePackLoopHeaders[0].depth;
  bool changed = false;
  for (const auto &packLoopInfo : unrollablePackLoopHeaders) {
    const auto depth = packLoopInfo.depth;
    if (changed && depth != lastAnalysisDepth) {
      // An inner loop was unrolled, invalidating the loop and dead-end blocks
      // analyses for all loops at shallower depths. Clean up and re-analyse.
      cleanupAfterUnrolling(Fun, PM);
      LoopInfo = PM->getAnalysis<SILLoopAnalysis>()->get(Fun);
      deb = PM->getAnalysis<DeadEndBlocksAnalysis>()->get(Fun);
      dom = PM->getAnalysis<DominanceAnalysis>()->get(Fun);
      changed = false;
      lastAnalysisDepth = depth;
    }

    auto *Loop = LoopInfo->getLoopFor(packLoopInfo.header);
    ASSERT(Loop && "All collected blocks are loop headers.");
    // First canonicalize and rotate the loop so more pack loops can unroll.
    changed |= canonicalizeLoop(Loop, dom, LoopInfo);
    changed |=
        rotateLoopAtMostUpToLatch(Loop, dom, LoopInfo, PM, /*ignoreCost=*/true);
    changed |= tryToUnrollPackLoop(Loop, deb, dom);
    anyChanged |= changed;
  }

  if (changed)
    cleanupAfterUnrolling(Fun, PM);

  return anyChanged;
}
} // namespace swift

namespace {

class LoopUnrolling : public SILFunctionTransform {

  void run() override {
    bool Changed = false;
    auto *Fun = getFunction();
    SILLoopInfo *LoopInfo = PM->getAnalysis<SILLoopAnalysis>()->get(Fun);
    IsSelfRecursiveAnalysis *SRA = PM->getAnalysis<IsSelfRecursiveAnalysis>();
    DeadEndBlocks *deb = PM->getAnalysis<DeadEndBlocksAnalysis>()->get(Fun);
    DominanceInfo *DT = PM->getAnalysis<DominanceAnalysis>()->get(Fun);

    LLVM_DEBUG(llvm::dbgs() << "Loop Unroll running on function : "
                            << Fun->getName() << "\n");

    // Collect innermost loops.
    SmallVector<SILLoop *, 16> InnermostLoops;

    for (auto *Loop : *LoopInfo) {
      SmallVector<SILLoop *, 8> Worklist;
      Worklist.push_back(Loop);

      for (unsigned i = 0; i < Worklist.size(); ++i) {
        auto *L = Worklist[i];
        for (auto *SubLoop : *L)
          Worklist.push_back(SubLoop);
        if (L->getSubLoops().empty())
          InnermostLoops.push_back(L);
      }
    }

    if (InnermostLoops.empty()) {
      LLVM_DEBUG(llvm::dbgs() << "No innermost loops\n");
      return;
    }

    // Try to unroll innermost loops.
    for (auto *Loop : InnermostLoops)
      Changed |= tryToUnrollLoop(Loop, SRA, deb, DT);

    if (Changed) {
      cleanupAfterUnrolling(Fun, PM);
    }
  }
};

} // end anonymous namespace

SILTransform *swift::createLoopUnroll() {
  return new LoopUnrolling();
}
