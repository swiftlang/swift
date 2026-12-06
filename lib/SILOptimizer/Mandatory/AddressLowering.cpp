//===--- AddressLowering.cpp - Lower SIL address-only types. --------------===//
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
/// This pass removes "opaque SILValues" by translating them into addressable
/// memory locations such as a stack locations. This is mandatory for IRGen.
///
/// Lowering to LLVM IR requires each SILValue's type to be a valid "SIL storage
/// type". Opaque SILValues have address-only types. These require indirect
/// storage in LLVM, so their SIL storage type must be an address type.
///
/// This pass never creates copies except to replace explicit value copies
/// (copy_value, load [copy], store). For move-only values, this allows complete
/// diagnostics. And in general, this makes it impossible for SIL passes to
/// "accidentally" create copies.
///
/// This pass inserts moves (copy_addr [take] [initialize]) of owned values to
/// - compose aggregates
/// - resolve phi interference
///
/// For guaranteed values, this pass inserts neither copies nor moves. Opaque
/// values are potentially unmovable when borrowed. This means that guaranteed
/// address-only aggregates and phis are prohibited. This SIL invariant is
/// enforced by SILVerifier::checkOwnershipForwardingInst() and
/// SILVerifier::visitSILPhiArgument().
///
/// The simplest approach to address lowering is to map each opaque SILValue to
/// a separate alloc_stack. This pass avoids doing that in the following cases:
///
/// 1. Reused-storage: Some operations are guaranteed to reuse their operand's
/// storage. This includes extracting an enum payload and opening an existential
/// value. This is required to avoid introducing new copies or moves.
///
///   // %data's storage must reuse storage allocated for %enum
///   %data = unchecked_enum_data %enum : $Optional<T>, #Optional.some!enumelt
///
/// 2. Def-projection: Some operations are guaranteed to directly project out of
/// their operand's storage. This is also required to avoid introducing new
/// copies or moves. Unlike reused-storage, such projections are non-destructive
/// and repeatable.
///
///   // %field's storage is part of the storage allocated for %struct
///   %field = struct_extract %struct, #field
///
/// 3. Use-projection: Operations that compose aggregates may optionally allow
/// their operands to project into the storage allocated for their result. This
/// is only an optimization but is essential for reasonable code generation.
///
///  // %field's storage may be part of the storage allocated for %struct
///  %struct = struct(..., %field, ...)
///
/// 4. Phi-projection: Phi's may optionally allow their (branch) operands to
/// reuse the storage allocated for their result (block argument). This is only
/// an optimization, but is important to avoid many useless moves:
///
///   // %arg's storage may be part of the storage allocated for %phi
///   br bb(%arg)
///   bb(%phi : @owned $T)
///
/// The algorithm proceeds as follows:
///
/// ## Step #1: Map opaque values
///
/// Populate a map from each opaque SILValue to its ValueStorage in forward
/// order (RPO). Each opaque value is mapped to an ordinal ID representing the
/// storage. Storage locations can now be optimized by remapping the values.
///
/// Reused-storage operations are not mapped to ValueStorage.
///
/// ## Step #2: Allocate storage
///
/// In reverse order (PO), allocate the parent storage object for each opaque
/// value.
///
/// Handle def-projection: If the value is a subobject extraction
/// (struct_extract, tuple_extract, open_existential_value,
/// unchecked_enum_data), then mark the value's storage as a projection from the
/// def's storage.
///
/// Handle use-projection: If the value's use composes a parent object from this
/// value (struct, tuple, enum), and the use's storage dominates this value,
/// then mark the value's storage as a projection into the use's storage.
///
/// ValueStorage projections can be chained. A non-projection ValueStorage is
/// the root of a tree of projections.
///
/// When allocating storage, each ValueStorage root has its `storageAddress`
/// assigned to an `alloc_stack` or an argument. Opaque values that are storage
/// projections are not mapped to a `storageAddress` at this point. That happens
/// during rewriting.
///
/// Handle phi-projection: After allocating storage for all non-phi opaque
/// values, phi storage is allocated. (Phi values are block arguments in which
/// phi's arguments are branch operands). This is handled by a
/// PhiStorageOptimizer that checks for interference among the phi operands and
/// reuses storage allocated to other values.
///
/// ## Step #3. Rewrite opaque values
///
/// In forward order (RPO), rewrite each opaque value definition, and all its
/// uses. This generally involves creating a new `_addr` variant of the
/// instruction and obtaining the storage address from the `valueStorageMap`.
///
/// If this value's storage is a def-projection (the value is used to compose an
/// aggregate), then first generate instructions to materialize the
/// projection. This is a recursive process starting with the root of the
/// projection path.
///
/// A projection path will be materialized once for the leaf subobject. When
/// this happens, the `storageAddress` will be assigned for any intermediate
/// projection paths. When those values are rewritten, their `storageAddress`
/// will already be available.
///
//===----------------------------------------------------------------------===//
///
/// TODO: Much of the implementation complexity, including most of the general
/// helper routines, stems from handling calls with multiple return values as
/// tuples. Once those calls are properly represented as instructions with
/// multiple results, then the implementation complexity will fall away. See the
/// code tagged "TODO: Multi-Result".
///
/// TODO: Some complexity stems from the SILPhiArgument type/opcode being used
/// for terminator results rather than phis.
///
//===----------------------------------------------------------------------===//

#define DEBUG_TYPE "address-lowering"

#include "swift/SILOptimizer/Transforms/AddressLowering.h"
#include "PhiStorageOptimizer.h"
#include "swift/AST/Decl.h"
#include "swift/Basic/Assertions.h"
#include "swift/Basic/BlotSetVector.h"
#include "swift/Basic/Range.h"
#include "swift/SIL/BasicBlockDatastructures.h"
#include "swift/SIL/BasicBlockUtils.h"
#include "swift/SIL/DebugUtils.h"
#include "swift/SIL/DynamicCasts.h"
#include "swift/SIL/MemAccessUtils.h"
#include "swift/SIL/OwnershipUtils.h"
#include "swift/SIL/PrettyStackTrace.h"
#include "swift/SIL/PrunedLiveness.h"
#include "swift/SIL/SILArgument.h"
#include "swift/SIL/SILBuilder.h"
#include "swift/SIL/SILInstruction.h"
#include "swift/SIL/SILValue.h"
#include "swift/SIL/SILVisitor.h"
#include "swift/SIL/StackList.h"
#include "swift/SILOptimizer/Analysis/LoopAnalysis.h"
#include "swift/SILOptimizer/Analysis/PostOrderAnalysis.h"
#include "swift/SILOptimizer/PassManager/Transforms.h"
#include "swift/SILOptimizer/Utils/BasicBlockOptUtils.h"
#include "swift/SILOptimizer/Utils/InstOptUtils.h"
#include "swift/SILOptimizer/Utils/InstructionDeleter.h"
#include "swift/SILOptimizer/Utils/StackNesting.h"
#include "llvm/ADT/DenseMap.h"
#include "llvm/ADT/STLExtras.h"
#include "llvm/ADT/SetVector.h"
#include "llvm/Support/Debug.h"


using namespace swift;
using llvm::SmallSetVector;

/// Compute what the function's convention would be after AddressLowering.
static SILFunctionConventions getLoweredFnConv(SILFunction *function) {
  return SILFunctionConventions(
      function->getLoweredFunctionType(),
      SILAddressConventions::forFullyLoweredModule(
          function->getModule()));
}

/// Compute what a call's function convention would be after AddressLowering.
static SILFunctionConventions getLoweredCallConv(ApplySite call) {
  return SILFunctionConventions(
      call.getSubstCalleeType(),
      SILAddressConventions::forFullyLoweredModule(call.getModule()));
}

/// Moving a trivial value is a copy. A trivial address-only value has no
/// copy_value to give it its own storage, so it may project out of borrowed
/// storage, which a [take] would illegally consume.
static IsTake_t getMoveKind(SILType type, SILFunction *function) {
  return type.isTrivial(*function) ? IsNotTake : IsTake;
}

/// Does \p call return a @guaranteed_address result of loadable type?
///
/// A @guaranteed_address result is an object before lowering and the address
/// the callee returns after it. A loadable one has no storage in
/// `valueStorageMap`, which only holds address-only values, so nothing would
/// rewrite its uses. Such a call is rewritten by
/// rewriteLoadableGuaranteedAddressApply, which reloads the result from the
/// returned address and leaves those uses with the object they expect.
///
/// An address-only @guaranteed_address result needs none of this: it is mapped
/// through `valueStorageMap` and rewritten by the DefRewriter.
static bool hasLoadableGuaranteedAddressResult(ApplySite call,
                                               SILFunction *function) {
  if (!getLoweredCallConv(call).hasGuaranteedAddressResult())
    return false;
  auto fullApply = call.asFullApplySite();
  if (!fullApply || fullApply.getKind() != FullApplySiteKind::ApplyInst)
    return false;
  return !fullApply.getResult()->getType().isAddressOnly(*function);
}

//===----------------------------------------------------------------------===//
//                                Multi-Result
//
// TODO: These helpers all compensate for the legacy representation of return
// values as tuples. Once calls are properly represented as multi-value
// instructions, this complexity all goes away.
//
// Calls are currently SILValues, but when the result type is a tuple, the call
// value does not represent a real value with storage. This is a bad situation
// for address lowering because there's no way to tell from any given value
// whether it's legal to assign storage to that value. As a result, the
// implementation of call lowering doesn't fall out naturally from the algorithm
// that lowers values to storage.
//===----------------------------------------------------------------------===//

/// If \p pseudoResult represents multiple results and at least one result is
/// used, then return the destructure.
static DestructureTupleInst *getCallDestructure(FullApplySite apply) {
  if (apply.getKind() == FullApplySiteKind::BeginApplyInst)
    return nullptr;
  if (apply.getSubstCalleeConv().getNumDirectSILResults() == 1)
    return nullptr;

  SILValue pseudoResult = apply.getResult();
  assert(pseudoResult->getType().is<TupleType>());
  if (auto *use = pseudoResult->getSingleUse())
    return cast<DestructureTupleInst>(use->getUser());

  assert(pseudoResult->use_empty()
         && "pseudo result can only be used by a single destructure_tuple");
  return nullptr;
}

/// \p destructure is the pseudo result of a multi-result call.
/// Visit all real call results. Stop when the visitor returns `false`.
static bool visitCallMultiResults(
    DestructureTupleInst *destructure, SILFunctionConventions fnConv,
    llvm::function_ref<bool(SILValue, SILResultInfo)> visitor) {
  assert(fnConv.getNumDirectSILResults() == destructure->getNumResults());

  auto resultIter = destructure->getAllResults().begin();
  for (auto resultInfo : fnConv.getDirectSILResults()) {
    if (!visitor(*resultIter++, resultInfo))
      return false;
  }
  return true;
}

/// Visit all real call results. Stop when the visitor returns `false`.
static bool
visitCallResults(FullApplySite apply,
                 llvm::function_ref<bool(SILValue, SILResultInfo)> visitor) {
  auto fnConv = apply.getSubstCalleeConv();
  if (auto *destructure = getCallDestructure(apply)) {
    return visitCallMultiResults(destructure, fnConv, visitor);
  }
  // Visit the single direct result, if any.
  auto directResults = fnConv.getDirectSILResults();
  if (!directResults.empty()) {
    assert(std::distance(directResults.begin(), directResults.end()) == 1);
    return visitor(apply.getResult(), *directResults.begin());
  }
  return true;
}

/// Return true if the given value is either a "fake" tuple that represents all
/// of a call's results or an empty tuple of no results. This may return true
/// for either an apply instruction or a block argument of a try_apply's normal
/// destination.
static bool isPseudoCallResult(SILValue value) {
  if (auto *apply = dyn_cast<ApplyInst>(value))
    return ApplySite(apply).getSubstCalleeConv().getNumDirectSILResults() > 1;

  auto *bbArg = dyn_cast<SILPhiArgument>(value);
  if (!bbArg)
    return false;

  auto *term = bbArg->getTerminatorForResult();
  if (!term)
    return false;

  auto *tryApply = dyn_cast<TryApplyInst>(term);
  if (!tryApply)
    return false;

  // The argument of the error block is the error itself, not a result.
  if (bbArg->getParent() != tryApply->getNormalBB())
    return false;

  return ApplySite(tryApply).getSubstCalleeConv().getNumDirectSILResults() > 1;
}

/// Return true if this is a pseudo-return value.
static bool isPseudoReturnValue(SILValue value) {
  if (value->getFunction()->getConventions().getNumDirectSILResults() < 2)
    return false;

  if (auto *tuple = dyn_cast<TupleInst>(value)) {
    Operand *singleUse = tuple->getSingleUse();
    return singleUse && isa<ReturnInst>(singleUse->getUser());
  }
  return false;
}

/// Return the lowered indirect result argument that receives the function's
/// \p directResultIdx'th direct result before address lowering. Pack results
/// are indirect both before and after address lowering.
///
/// FIXME: Drop the pack case once packs are opaque values.
///
/// Precondition: indirect function arguments have already been rewritten
///               (see insertIndirectReturnArgs()).
static SILValue getIndirectResultArgForDirectResult(SILFunction *function,
                                                    unsigned directResultIdx) {
  auto loweredFnConv = getLoweredFnConv(function);
  unsigned argIdx = 0;
  for (SILResultInfo result : loweredFnConv.getResults()) {
    if (!result.isPack() &&
        directResultIdx == 0) {
      assert(loweredFnConv.isSILIndirect(result));
      // Cannot call function->getIndirectSILResults here because that API
      // uses the function conventions before address lowering.
      return function->getArguments()[argIdx];
    }

    if (!result.isPack())
      directResultIdx -= 1;

    if (loweredFnConv.isSILIndirect(result))
      ++argIdx;
  }
  llvm_unreachable("direct result index out of range");
}

/// Return the value representing storage of an address-only or indirectly
/// returned tuple element. For real tuples, return the tuple value itself. If
/// the tuple is a pseudo-return value, return the indirect function argument
/// for the corresponding result after lowering.
///
///   bb0(..., %loweredIndirectResult : $*T, ...)
///     ....
///     %tuple = tuple(..., %operand, ...)
///     return %tuple
///
///   When called on %operand, return %loweredIndirectResult.
///
/// Precondition: \p operand's user is a TupleInst
///
/// Precondition: indirect function arguments have already been rewritten
///               (see insertIndirectReturnArgs()).
static SILValue getTupleStorageValue(Operand *operand) {
  auto *tuple = cast<TupleInst>(operand->getUser());
  if (!isPseudoReturnValue(tuple))
    return tuple;

  auto *function = tuple->getFunction();
  assert(function->getConventions().getNumDirectSILResults() ==
         tuple->getElements().size());
  return getIndirectResultArgForDirectResult(function,
                                             tuple->getElementIndex(operand));
}

/// Return the value representing storage for a single return value.
///
///   bb0(..., %loweredIndirectResult : $*T, ...) // function entry
///     return %oper
///
///   For %oper, return %loweredIndirectResult
static SILValue getSingleReturnAddress(Operand *operand) {
  assert(!isPseudoReturnValue(operand->get()));

  auto *function = operand->getParentFunction();
  assert(function->getConventions().getNumDirectSILResults() == 1);
  return getIndirectResultArgForDirectResult(function, 0);
}

//===----------------------------------------------------------------------===//
//                              ValueStorageMap
//
//              Map Opaque SILValues to abstract storage units.
//===----------------------------------------------------------------------===//

/// Check if this is a copy->store pair. If so, the copy storage will be
/// projected from the source, and the copy semantics will be handled by
/// UseRewriter::visitStoreInst.
static bool isStoreCopy(SILValue value) {
  auto *copyInst = dyn_cast<CopyValueInst>(value);
  if (!copyInst)
    return false;

  if (!copyInst->hasOneUse())
    return false;

  auto *user = value->getSingleUse()->getUser();
  auto *storeInst = dyn_cast<StoreInst>(user);
  if (!storeInst)
    return false;

  SSAPrunedLiveness liveness(copyInst->getFunction());
  auto isStoreOutOfRange = [&liveness, storeInst](SILValue root) {
    liveness.initializeDef(root);
    auto summary = liveness.computeSimple();
    if (summary.addressUseKind != AddressUseKind::NonEscaping) {
      return true;
    }
    if (summary.innerBorrowKind != InnerBorrowKind::Contained) {
      return true;
    }
    if (!liveness.isWithinBoundary(storeInst)) {
      return true;
    }
    return false;
  };

  auto source = copyInst->getOperand();
  if (source->getOwnershipKind() == OwnershipKind::Guaranteed) {
    // [in_guaranteed_begin_apply_results] If any root of the source is a
    // begin_apply, we can't rely on projecting from the (rewritten) source:
    // The store may not be in the coroutine's range. The result would be
    // attempting to access invalid storage.
    SmallVector<SILValue, 4> roots;
    findGuaranteedReferenceRoots(source, /*lookThroughNestedBorrows=*/true,
                                 roots);
    // TODO: Rather than checking whether the store is out of range of any
    // guaranteed root's SSAPrunedLiveness, instead check whether it is out of
    // range of ExtendedLiveness of the borrow introducers:
    // - visit borrow introducers via visitBorrowIntroducers
    // - call ExtendedLiveness.compute on each borrow introducer
    if (llvm::any_of(roots, [&](SILValue root) {
          // Nothing is out of range of a function argument.
          if (isa<SILFunctionArgument>(root))
            return false;

          // Handle forwarding phis conservatively rather than recursing.
          if (SILArgument::asPhi(root) && !BorrowedValue(root))
            return true;

          if (isa<BeginApplyInst>(root->getDefiningInstruction())) {
            return true;
          }
          return isStoreOutOfRange(root);
        })) {
      return false;
    }
  } else if (source->getOwnershipKind() == OwnershipKind::Owned) {
    if (isStoreOutOfRange(source)) {
      return false;
    }
  }

  return true;
}

/// Check if this is a copy that matches the following pattern:
///   %source = <guaranteed ownership>
///   %value = copy_value %source             // users: %mark
///   %mark = mark_unresolved_noncopyable_value [no_consume_or_assign] %value
///   where no users of %mark are copy_value instructions whose only use is a
///   store.
static bool isMarkUnresolvedCopy(SILValue value) {
  auto *copyInst = dyn_cast<CopyValueInst>(value);
  if (!copyInst)
    return false;

  if (!copyInst->hasOneUse())
    return false;

  auto *user = value->getSingleUse()->getUser();
  auto *inst = dyn_cast<MarkUnresolvedNonCopyableValueInst>(user);
  if (!inst)
    return false;

  auto source = copyInst->getOperand();
  if (source->getOwnershipKind() != OwnershipKind::Guaranteed)
    return false;
  if (inst->getCheckKind() !=
      MarkUnresolvedNonCopyableValueInst::CheckKind::NoConsumeOrAssign)
    return false;
  // isStoreCopy classifies a copy of the mark by the mark's liveness, which
  // shrinks once visitCopyValueInst erases the mark's destroys.
  for (auto *use : inst->getUses()) {
    auto *copy = dyn_cast<CopyValueInst>(use->getUser());
    if (copy && copy->hasOneUse() &&
        isa<StoreInst>(copy->getSingleUse()->getUser()))
      return false;
  }
  return true;
}

void ValueStorageMap::insertValue(SILValue value, SILValue storageAddress) {
  assert(!stableStorage && "cannot grow stable storage map");

  auto hashResult =
      valueHashMap.insert(std::make_pair(value, valueVector.size()));
  (void)hashResult;
  assert(hashResult.second && "SILValue already mapped");

  valueVector.emplace_back(value, ValueStorage(storageAddress));
}

void ValueStorageMap::replaceValue(SILValue oldValue, SILValue newValue) {
  auto pos = valueHashMap.find(oldValue);
  assert(pos != valueHashMap.end());
  unsigned ordinal = pos->second;
  valueHashMap.erase(pos);

  auto hashResult = valueHashMap.insert(std::make_pair(newValue, ordinal));
  (void)hashResult;
  assert(hashResult.second && "SILValue already mapped");

  valueVector[ordinal].value = newValue;
}

#ifndef NDEBUG
void ValueStorage::print(llvm::raw_ostream &OS) const {
  OS << "projectedStorageID: " << projectedStorageID << "\n";
  OS << "projectedOperandNum: " << projectedOperandNum << "\n";
  OS << "isDefProjection: " << isDefProjection << "\n";
  OS << "isUseProjection: " << isUseProjection << "\n";
  OS << "isRewritten: " << isRewritten << "\n";
  OS << "initializes: " << initializes << "\n";
}
void ValueStorage::dump() const { print(llvm::dbgs()); }
void ValueStorageMap::ValueStoragePair::print(llvm::raw_ostream &OS) const {
  OS << "value: ";
  value->print(OS);
  OS << "address:  ";
  if (storage.storageAddress)
    storage.storageAddress->print(OS);
  else
    OS << "UNKNOWN!\n";
  storage.print(OS);
}
void ValueStorageMap::ValueStoragePair::dump() const { print(llvm::dbgs()); }
void ValueStorageMap::printProjections(SILValue value,
                                       llvm::raw_ostream &OS) const {
  for (auto *pair : getProjections(value)) {
    pair->print(OS);
  }
}
void ValueStorageMap::dumpProjections(SILValue value) const {
  printProjections(value, llvm::dbgs());
}
void ValueStorageMap::print(llvm::raw_ostream &OS) const {
  OS << "ValueStorageMap:\n";
  for (unsigned ordinal : indices(valueVector)) {
    auto &valStoragePair = valueVector[ordinal];
    OS << "value: ";
    valStoragePair.value->print(OS);
    auto &storage = valStoragePair.storage;
    if (storage.isUseProjection) {
      OS << "  use projection: ";
      if (!storage.isRewritten)
        valueVector[storage.projectedStorageID].value->print(OS);
    } else if (storage.isDefProjection) {
      OS << "  def projection: ";
      if (!storage.isRewritten)
        valueVector[storage.projectedStorageID].value->print(OS);
    }
    if (storage.storageAddress) {
      OS << "  storage: ";
      storage.storageAddress->print(OS);
    }
  }
}
void ValueStorageMap::dump() const { print(llvm::dbgs()); }
#endif

//===----------------------------------------------------------------------===//
//                            AddressLoweringState
//
//            Shared state for the pass's analysis and transforms.
//===----------------------------------------------------------------------===//

namespace {
class PhiRewriter;

struct AddressLoweringState {
  SILFunction *function;
  SILFunctionConventions loweredFnConv;

  // Dominators remain valid throughout this pass.
  DominanceInfo *domInfo;

  InstructionDeleter deleter;

  // All opaque values mapped to their associated storage.
  ValueStorageMap valueStorageMap;

  // All call sites with formally indirect SILArgument or SILResult conventions.
  //
  // Applies with indirect results are removed as they are rewritten. Applies
  // with only indirect arguments are rewritten in a post-pass, only after all
  // parameters are rewritten.
  SmallBlotSetVector<ApplySite, 16> indirectApplies;

  // All applies of a loadable @guaranteed_address result. They have no
  // indirect results to convert, and their result never enters the
  // valueStorageMap, so they are rewritten on their own rather than through
  // `indirectApplies`.
  SmallVector<ApplyInst *, 2> loadableGuaranteedAddressApplies;

  // unconditional_checked_cast instructions of loadable type which need to be
  // rewritten.
  SmallVector<UnconditionalCheckedCastInst *, 2> nonopaqueResultUCCs;

  // checked_cast_br instructions to loadable type which need to be rewritten.
  SmallVector<CheckedCastBranchInst *, 2> nonopaqueResultCCBs;

  // debug_value operands that are an address-only undef.
  SmallVector<Operand *, 2> undefDebugValueOperands;

  // The address arguments that replaced this function's guaranteed object
  // arguments.
  SmallVector<SILValue, 2> guaranteedIndirectArgs;

  // All function-exiting terminators (return or throw instructions).
  SmallVector<TermInst *, 8> exitingInsts;
  
  // All program-terminating instructions (unreachable instruction).
  SmallVector<TermInst *, 8> terminatingInsts;

  // All instructions that yield values to callees.
  TinyPtrVector<YieldInst *> yieldInsts;

  // Handle moves from a phi's operand storage to the phi storage.
  std::unique_ptr<PhiRewriter> phiRewriter;

  // Projections created for uses, recorded in order to be sunk.
  //
  // Not all use projections are recorded in the valueStorageMap.  It's not
  // legal to reuse use projections for non-canonical users or for phis.
  SmallVector<SILValue, 16> useProjections;

  // Scratch operands of unchecked_borrow_enum_data_addr.
  SmallVector<AllocStackInst *, 4> enumScratchAllocs;

  // Deinit accesses enclosing the payload projections of consumed
  // non-Copyable enums. Each is ended where control leaves the region its
  // block dominates.
  SmallVector<BeginAccessInst *, 4> enumDeinitAccesses;

  SILLoopAnalysis *SLA;

  AddressLoweringState(SILFunction *function, DominanceInfo *domInfo,
                       SILLoopAnalysis *SLA)
      : function(function), loweredFnConv(getLoweredFnConv(function)),
        domInfo(domInfo), SLA(SLA) {
    for (auto &block : *function) {
      if (block.getTerminator()->isFunctionExiting())
        exitingInsts.push_back(block.getTerminator());
      
      if (block.getTerminator()->isProgramTerminating())
        terminatingInsts.push_back(block.getTerminator());
    }
  }

  SILModule *getModule() const { return &function->getModule(); }

  SILLocation genLoc() const {
    return RegularLocation::getAutoGeneratedLocation();
  }

  // Get a builder that uses function conventions for the Lowered SIL stage even
  // though the SIL stage hasn't explicitly changed yet.
  SILBuilder getBuilder(SILBasicBlock::iterator insertPt) const {
    return getBuilder(insertPt, &*insertPt);
  }
  SILBuilder getTermBuilder(TermInst *term) const {
    return getBuilder(term->getParent()->end(), term);
  }

  /// The values which must be dominated by some opaque value in order for it
  /// to reuse the storage allocated for `userValue`.
  ///
  /// If that's not possible, returns false.
  ///
  /// Precondition: `userValue` must be a value into which a use could be
  ///               projected, e.g. an aggregation instruction.
  ///
  /// Each dominand could be:
  /// - an address argument
  /// - an alloc_stack
  /// - an instruction which opens a type (open_existential_ref, etc.)
  ///
  /// Related to getProjectionInsertionPoint.  Specifically, the dominands
  /// discovered here must all be rediscovered there and must all be dominated
  /// by the insertion point it returns.
  void getDominandsForUseProjection(SILValue userValue,
                                    SmallVectorImpl<SILValue> &dominands) const;

  /// Finds and caches the latest opening instruction of the type of the value
  /// in \p pair.
  ///
  /// @returns nullable instruction
  SILInstruction *
  getLatestOpeningInst(const ValueStorageMap::ValueStoragePair *) const;

  /// The latest instruction which opens an archetype involved in the indicated
  /// type.
  ///
  /// @returns nullable instruction
  SILInstruction *getLatestOpeningInst(SILType ty) const;

  PhiRewriter &getPhiRewriter();

  SILValue getMaterializedAddress(SILValue origValue) const {
    return valueStorageMap.getStorage(origValue).getMaterializedAddress();
  }

protected:
  SILBuilder getBuilder(SILBasicBlock::iterator insertPt,
                        SILInstruction *originalInst) const {
    SILBuilder builder(originalInst->getParent(), insertPt);
    builder.setSILConventions(
        SILAddressConventions::forFullyLoweredModule(
            builder.getModule()));
    builder.setCurrentDebugScope(originalInst->getDebugScope());
    return builder;
  }

  void prepareBuilder(SILBuilder &builder) {
    builder.setSILConventions(
      SILAddressConventions::forFullyLoweredModule(
        builder.getModule()));
  };
};
} // end anonymous namespace

//===----------------------------------------------------------------------===//
//                             OpaqueValueVisitor
//
//                     Map opaque values to ValueStorage.
//===----------------------------------------------------------------------===//

/// SILGen builds the addressable buffer of an addressable parameter under
/// opaque values by 'store_borrow'ing the incoming object into an 'alloc_stack',
/// since the parameter is a by-value object at that point. Once the argument has
/// an address, use it as the buffer. Otherwise the address that escapes through a
/// lifetime dependency, or that a callee passes along, would point into a local
/// copy rather than at the caller's storage.
///
/// This runs after all call arguments are rewritten, so that
/// getLoadFromStableAddress can still recognize a call argument that is loaded
/// from the buffer's 'store_borrow'.
///
/// \p argAddr is the address argument that replaced a guaranteed object argument.
static void forwardArgAddressToAddressableBuffers(AddressLoweringState &pass,
                                                  SILValue argAddr) {
  // SILGen reaches the 'store_borrow' from the argument's load through a chain
  // of ownership and move-only wrapper conversions that all forward the same
  // value. Follow them from each load of the argument.
  SmallVector<StoreBorrowInst *, 2> storeBorrows;
  SmallVector<SILValue, 4> worklist;
  for (Operand *argUse : argAddr->getUses()) {
    SILInstruction *load = argUse->getUser();
    if (isa<LoadInst>(load) || isa<LoadBorrowInst>(load))
      worklist.push_back(cast<SingleValueInstruction>(load));
  }
  while (!worklist.empty()) {
    SILValue value = worklist.pop_back_val();
    for (Operand *use : value->getUses()) {
      SILInstruction *user = use->getUser();
      if (auto *sbi = dyn_cast<StoreBorrowInst>(user)) {
        if (use->get() == sbi->getSrc() && isa<AllocStackInst>(sbi->getDest()))
          storeBorrows.push_back(sbi);
      } else if (isa<CopyValueInst>(user) || isa<MoveValueInst>(user) ||
                 isa<MarkUnresolvedNonCopyableValueInst>(user) ||
                 isa<CopyableToMoveOnlyWrapperValueInst>(user) ||
                 isa<MoveOnlyWrapperToCopyableValueInst>(user)) {
        worklist.push_back(cast<SingleValueInstruction>(user));
      }
    }
  }
  for (auto *sbi : storeBorrows) {
    auto *allocInst = cast<AllocStackInst>(sbi->getDest());

    // The buffer may hold the move-only wrapped form of the argument's type.
    SILValue bufferAddr;
    if (sbi->getType() == argAddr->getType()) {
      bufferAddr = argAddr;
    } else if (argAddr->getType().addingMoveOnlyWrapper() == sbi->getType()) {
      auto builder = pass.getBuilder(sbi->getIterator());
      bufferAddr = builder.createCopyableToMoveOnlyWrapperAddr(sbi->getLoc(),
                                                               argAddr);
    } else {
      continue;
    }

    SmallVector<EndBorrowInst *, 2> endBorrows;
    for (Operand *use : sbi->getUses()) {
      if (auto *ebi = dyn_cast<EndBorrowInst>(use->getUser()))
        endBorrows.push_back(ebi);
    }
    for (auto *ebi : endBorrows) {
      pass.deleter.forceDelete(ebi);
    }
    sbi->replaceAllUsesWith(bufferAddr);
    pass.deleter.forceDelete(sbi);

    // The buffer is dead if nothing but its deallocations remain.
    SmallVector<DeallocStackInst *, 2> deallocs;
    bool isDead = true;
    for (Operand *use : allocInst->getUses()) {
      if (auto *dealloc = dyn_cast<DeallocStackInst>(use->getUser())) {
        deallocs.push_back(dealloc);
      } else {
        isDead = false;
        break;
      }
    }
    if (isDead) {
      for (auto *dealloc : deallocs) {
        pass.deleter.forceDelete(dealloc);
      }
      pass.deleter.forceDelete(allocInst);
    }
  }
}

/// Before populating the ValueStorageMap, replace each value-typed argument to
/// the current function with an address-typed argument by inserting a temporary
/// load instruction.
static void convertDirectToIndirectFunctionArgs(AddressLoweringState &pass) {
  // Insert temporary argument loads at the top of the function.
  SILBuilder argBuilder =
      pass.getBuilder(pass.function->getEntryBlock()->begin());

  auto fnConv = pass.function->getConventions();
  unsigned argIdx = fnConv.getSILArgIndexOfFirstParam();
  for (SILParameterInfo param :
       pass.function->getLoweredFunctionType()->getParameters()) {

    if (param.isFormalIndirect() && !fnConv.isSILIndirect(param)) {
      SILArgument *arg = pass.function->getArgument(argIdx);
      SILType addrType = arg->getType().getAddressType();
      auto loc = SILValue(arg).getLoc();
      SILValue undefAddress = SILUndef::get(pass.function, addrType);
      SingleValueInstruction *load;
      if (addrType.isTrivial(*pass.function)) {
        load = argBuilder.createLoad(loc, undefAddress,
                                     LoadOwnershipQualifier::Trivial);
      } else if (param.isConsumedInCallee()) {
        load = argBuilder.createLoad(loc, undefAddress,
                                     LoadOwnershipQualifier::Take);
      } else {
        load = argBuilder.createLoadBorrow(loc, undefAddress);
        for (SILInstruction *termInst : pass.exitingInsts) {
          pass.getBuilder(termInst->getIterator())
              .createEndBorrow(pass.genLoc(), load);
        }
        for (SILInstruction *termInst : pass.terminatingInsts) {
          pass.getBuilder(termInst->getIterator())
              .createEndBorrow(pass.genLoc(), load);
        }
      }
      arg->replaceAllUsesWith(load);
      assert(!pass.valueStorageMap.contains(arg));

      auto *oldArg = cast<SILFunctionArgument>(arg);
      auto *newArg = arg->getParent()->replaceFunctionArgument(
          arg->getIndex(), addrType, OwnershipKind::None, arg->getDecl());
      newArg->copyFlags(oldArg);
      arg = newArg;

      assert(isa<LoadInst>(load) || isa<LoadBorrowInst>(load));
      load->setOperand(0, arg);

      if (!param.isConsumedInCallee())
        pass.guaranteedIndirectArgs.push_back(arg);

      // Indirect calling convention may be used for loadable types. In that
      // case, generating the argument loads is sufficient.
      if (addrType.isAddressOnly(*pass.function)) {
        pass.valueStorageMap.insertValue(load, arg);
      } else if (!param.isConsumedInCallee()) {
        // A loadable value has no storage in the valueStorageMap, so resolve
        // its value_to_address here: the address is the argument itself.
        for (Operand *use : llvm::make_early_inc_range(load->getUses())) {
          if (auto *vta = dyn_cast<ValueToAddressInst>(use->getUser())) {
            vta->replaceAllUsesWith(arg);
            pass.deleter.forceDelete(vta);
          }
        }
      }
    }
    ++argIdx;
  }
  assert(argIdx == fnConv.getNumSILArguments());
}

/// Before populating the ValueStorageMap, insert function arguments for any
/// @out result type or @error_indirect.
/// \returns the number of indirect result and error arguments added.
static unsigned insertIndirectReturnOrErrorArgs(AddressLoweringState &pass) {
  auto &astCtx = pass.getModule()->getASTContext();
  auto typeCtx = pass.function->getTypeExpansionContext();
  auto *declCtx = pass.function->getDeclContext();
  if (!declCtx) {
    // Fall back to using the module as the decl context if the function
    // doesn't have one.  The can happen with default argument getters, for
    // example.
    declCtx = pass.function->getModule().getSwiftModule();
  }

  auto createIndirectResult = [&](SILType resultTy, StringRef internalName,
                                  unsigned argIdx) {
    auto resultTyInContext = pass.function->mapTypeIntoEnvironment(resultTy);
    auto bodyResultTy = pass.function->getModule().Types.getLoweredType(
        resultTyInContext.getASTType(), *pass.function);
    auto var = new (astCtx)
        ParamDecl(SourceLoc(), SourceLoc(), astCtx.getIdentifier(internalName),
                  SourceLoc(), astCtx.getIdentifier(internalName), declCtx);
    var->setSpecifier(ParamSpecifier::InOut);
    var->setImplicit();

    SILFunctionArgument *funcArg =
        pass.function->begin()->insertFunctionArgument(
            argIdx, bodyResultTy.getAddressType(), OwnershipKind::None, var);
    // Insert function results into valueStorageMap so that the caller storage
    // can be projected onto values inside the function as use projections.
    //
    // This is the only case where a value defines its own storage.
    pass.valueStorageMap.insertValue(funcArg, funcArg);
  };

  unsigned argIdx = 0;
  for (SILResultInfo result : pass.loweredFnConv.getIndirectSILResults()) {
    // FIXME: Drop the pack case once packs are opaque values.
    if (!result.isPack()) {
      createIndirectResult(pass.loweredFnConv.getSILType(result, typeCtx),
                           "$return_value", argIdx);
    }
    ++argIdx;
  }

  assert(argIdx == pass.loweredFnConv.getNumIndirectSILResults());

  // Next, add the indirect error result, if needed.
  // This must happen after all indirect result types have been added, to match
  // the convention.
  if (auto errorTy = pass.loweredFnConv.getIndirectErrorResultType(typeCtx))
    createIndirectResult(errorTy, SILDebugVariable::ErrorVariableName,
                         argIdx++);

  assert(argIdx == pass.loweredFnConv.getNumIndirectSILResults() +
                       pass.loweredFnConv.getNumIndirectSILErrorResults());
  return argIdx;
}

/// Whether `value` is an undef of address-only type in OV-form.
static bool isAddressOnlyUndef(SILValue value, AddressLoweringState &pass) {
  return isa<SILUndef>(value) && value->getType().isObject() &&
         value->getType().isAddressOnly(*pass.function);
}

namespace {
/// Collect all opaque/resilient values, inserting them in `valueStorageMap` in
/// RPO order.
///
/// Collect all call arguments with formally indirect SIL argument convention in
/// `indirectOperands` and formally indirect SIL results in `indirectResults`.
///
/// TODO: Perform linear-scan style in-place stack slot coloring by keeping
/// track of each value's last use.
class OpaqueValueVisitor {
  AddressLoweringState &pass;
  PostOrderFunctionInfo postorderInfo;

public:
  explicit OpaqueValueVisitor(AddressLoweringState &pass)
      : pass(pass), postorderInfo(pass.function) {}

  void mapValueStorage();

protected:
  void checkForIndirectApply(ApplySite applySite);
  void visitValue(SILValue value);
  void canonicalizeReturnValues();
};
} // end anonymous namespace

/// Top-level entry. Populates AddressLoweringState's `valueStorageMap`,
/// `indirectApplies`, `loadableGuaranteedAddressApplies`, and `exitingInsts`.
///
/// Find all Opaque/Resilient SILValues and add them
/// to valueStorageMap in RPO.
void OpaqueValueVisitor::mapValueStorage() {
  for (auto *block : postorderInfo.getReversePostOrder()) {
    // Opaque function arguments have already been replaced.
    if (block != pass.function->getEntryBlock()) {
      for (auto *arg : block->getArguments()) {
        if (isPseudoCallResult(arg))
          continue;

        visitValue(arg);
      }
    }
    for (auto &inst : *block) {
      if (auto apply = ApplySite::isa(&inst)) {
        if (hasLoadableGuaranteedAddressResult(apply, pass.function))
          pass.loadableGuaranteedAddressApplies.push_back(
              cast<ApplyInst>(&inst));
        else
          checkForIndirectApply(apply);
      }

      if (auto *yieldInst = dyn_cast<YieldInst>(&inst)) {
        pass.yieldInsts.push_back(yieldInst);
      }

      // The verifier allows an object-typed undef for the `$error` variable,
      // so leave those alone.
      if (auto *debugInst = dyn_cast<DebugValueInst>(&inst)) {
        auto varInfo = debugInst->getVarInfo();
        if (!varInfo || !varInfo->isErrorVariable()) {
          for (Operand &use : debugInst->getAllOperands()) {
            if (isAddressOnlyUndef(use.get(), pass))
              pass.undefDebugValueOperands.push_back(&use);
          }
        }
      }

      for (auto result : inst.getResults()) {
        if (isPseudoCallResult(result) || isPseudoReturnValue(result))
          continue;

        visitValue(result);
      }
    }
  }
  canonicalizeReturnValues();
}

/// Populate `indirectApplies`.
void OpaqueValueVisitor::checkForIndirectApply(ApplySite applySite) {
  auto calleeConv = applySite.getSubstCalleeConv();
  unsigned calleeArgIdx = applySite.getSubstCalleeArgIndexOfFirstAppliedArg();
  for (Operand &operand : applySite.getArgumentOperands()) {
    if (operand.get()->getType().isObject()) {
      auto argConv = calleeConv.getSILArgumentConvention(calleeArgIdx);
      if (argConv.isIndirectConvention()) {
        pass.indirectApplies.insert(applySite);
        return;
      }
    }
    ++calleeArgIdx;
  }

  if (applySite.getSubstCalleeType()->hasIndirectFormalResults() ||
      applySite.getSubstCalleeType()->hasIndirectFormalYields() ||
      applySite.getSubstCalleeType()->hasIndirectErrorResult()) {
    pass.indirectApplies.insert(applySite);
  }
}

/// If `value` is address-only, add it to the `valueStorageMap`.
void OpaqueValueVisitor::visitValue(SILValue value) {
  if (!value->getType().isObject())
    return;
  if (!value->getType().isAddressOnly(*pass.function)) {
    if (auto *ucci = dyn_cast<UnconditionalCheckedCastInst>(value)) {
      if (ucci->getSourceLoweredType().isAddressOnly(*pass.function))
        return;
      if (!canIRGenUseScalarCheckedCastInstructions(
              pass.function->getModule(), ucci->getSourceFormalType(),
              ucci->getTargetFormalType())) {
        pass.nonopaqueResultUCCs.push_back(ucci);
      }
    } else if (auto *arg = dyn_cast<SILArgument>(value)) {
      if (auto *ccbi = dyn_cast_or_null<CheckedCastBranchInst>(
              arg->getTerminatorForResult())) {
        if (ccbi->getSuccessBB() != arg->getParent())
          return;
        if (ccbi->getSourceLoweredType().isAddressOnly(*pass.function))
          return;
        if (!canIRGenUseScalarCheckedCastInstructions(
                pass.function->getModule(), ccbi->getSourceFormalType(),
                ccbi->getTargetFormalType())) {
          pass.nonopaqueResultCCBs.push_back(ccbi);
        }
      }
    }
    return;
  }
  if (pass.valueStorageMap.contains(value)) {
    // Function arguments are already mapped from loads.
    assert(isa<SILFunctionArgument>(
        pass.valueStorageMap.getStorage(value).storageAddress));
    return;
  }
  pass.valueStorageMap.insertValue(value, SILValue());
}

// Canonicalize returned values. For multiple direct results, the operand of the
// return instruction must be a tuple with no other uses.
//
// Given $() -> @out (T, T):
//   %t = def  : $(T, T)
//   use %t    : $(T, T)
//   return %t : $(T, T)
//
// Produce:
//   %t = def
//   use %t    : $(T, T)
//   (%e0, %e1) = destructure_tuple %t : $(T, T)
//   %r = tuple (%e0 : $T, %e1 : $T)
//   return %r : $(T, T)
//
// TODO: Multi-Result. This should be a standard OSSA canonicalization until
// returns are fixed to take multiple operands.
void OpaqueValueVisitor::canonicalizeReturnValues() {
  auto numResults = pass.function->getConventions().getNumDirectSILResults();
  if (numResults < 2)
    return;

  for (SILInstruction *termInst : pass.exitingInsts) {
    auto *returnInst = dyn_cast<ReturnInst>(termInst);
    if (!returnInst) {
      assert(isa<ThrowInst>(termInst));
      continue;
    }
    SILValue oldResult = returnInst->getOperand();
    if (oldResult->getOwnershipKind() != OwnershipKind::Owned)
      continue;

    assert(oldResult->getType().is<TupleType>());
    if (isPseudoReturnValue(oldResult)) {
      continue;
    }
    // The returned tuple is not already the canonical pseudo-return value.
    // Destructure it and rebuild a pseudo-return tuple of the individual
    // results.
    SILBuilderWithScope returnBuilder(returnInst);
    auto loc = pass.genLoc();
    auto *destructure = returnBuilder.createDestructureTuple(loc, oldResult);

    SmallVector<SILValue, 4> results;
    results.reserve(numResults);
    for (auto result : destructure->getResults()) {
      // Update the value storage map for new instructions. Since they are
      // created at function exits, they are naturally in RPO order.
      this->visitValue(result);
      results.push_back(result);
    }
    auto *newResult = returnBuilder.createTuple(
        pass.genLoc(), oldResult->getType(), results, OwnershipKind::Owned);
    returnInst->setOperand(newResult);

    assert(isPseudoReturnValue(newResult));
  }
}

/// Top-level entry point.
///
/// Prepare the SIL by rewriting function arguments and returns.
/// Initialize the ValueStorageMap with an entry for each opaque value in the
/// function.
static void prepareValueStorage(AddressLoweringState &pass) {
  // Fixup this function's argument types with temporary loads.
  convertDirectToIndirectFunctionArgs(pass);

  // Create a new function argument for each indirect result or error.
  insertIndirectReturnOrErrorArgs(pass);

  // Populate valueStorageMap.
  OpaqueValueVisitor(pass).mapValueStorage();
}

//===----------------------------------------------------------------------===//
//                             Storage Projection
//
// These queries determine whether storage for a SILValue can be projected from
// its operands or into its uses.
// ===---------------------------------------------------------------------===//

/// Return the operand whose source is an aggregate value that is extracted
/// into the given subobject, \p value. Or return nullptr.
///
/// Def-projection oracle: The answer must be consistent across both
/// OpaqueStorageAllocation and AddressMaterialization.
///
/// Invariant:
///   `getProjectedDefOperand(value) != nullptr`
/// if-and-only-if
///   `pass.valueStorageMap.getStorage(value).isDefProjection`
///
/// Invariant: if \p value has guaranteed ownership, this must return a nonnull
/// value.
static Operand *getProjectedDefOperand(SILValue value) {
  switch (value->getKind()) {
  default:
    return nullptr;

  case ValueKind::BeginBorrowInst:
    return &cast<BeginBorrowInst>(value)->getOperandRef();

  case ValueKind::CopyValueInst:
    if (isMarkUnresolvedCopy(value))
      return &cast<CopyValueInst>(value)->getOperandRef();
    if (isStoreCopy(value))
      return &cast<CopyValueInst>(value)->getOperandRef();

    return nullptr;

  case ValueKind::MarkUnresolvedNonCopyableValueInst:
    return &cast<MarkUnresolvedNonCopyableValueInst>(value)->getOperandRef();

  case ValueKind::MarkDependenceInst:
    return &cast<MarkDependenceInst>(value)
                ->getAllOperands()[MarkDependenceInst::Dependent];

  case ValueKind::MoveValueInst: {
    // A variable gets its own storage so that the larger value it was taken
    // from is not kept alive until the variable's last use. Rewriting can
    // change the answer, so after allocation consult the move's storage instead.
    auto *move = cast<MoveValueInst>(value);
    SILValue source = move->getOperand();
    if (!move->isFromVarDecl() ||
        source->getOwnershipKind() != OwnershipKind::Owned)
      return &move->getOperandRef();
    if (isa<UncheckedEnumDataInst>(source))
      return nullptr;
    if (auto *result = dyn_cast<SILPhiArgument>(source))
      if (isa_and_nonnull<SwitchEnumInst>(result->getTerminatorForResult()))
        return nullptr;
    if (isa<MultipleValueInstructionResult>(source) &&
        getProjectedDefOperand(source))
      return nullptr;
    return &move->getOperandRef();
  }

  case ValueKind::UncheckedOwnershipInst:
  case ValueKind::UncheckedOwnershipConversionInst:
    return &cast<SingleValueInstruction>(value)->getAllOperands()[0];

  case ValueKind::MultipleValueInstructionResult: {
    SILInstruction *destructure =
        cast<MultipleValueInstructionResult>(value)->getParent();
    switch (destructure->getKind()) {
    default:
      return nullptr;
    case SILInstructionKind::DestructureStructInst:
      return &destructure->getOperandRef(0);
    case SILInstructionKind::DestructureTupleInst: {
      auto *oper = &destructure->getOperandRef(0);
      if (isPseudoCallResult(oper->get()))
        return nullptr;

      return oper;
    }
    }
  }
  case ValueKind::TupleExtractInst: {
    auto *TEI = cast<TupleExtractInst>(value);
    // TODO: Multi-Result: TupleExtract from an apply are handled specially
    // until we have multi-result calls. Force them to allocate storage.
    if (ApplySite::isa(TEI->getOperand()))
      return nullptr;

    LLVM_FALLTHROUGH;
  }
  case ValueKind::StructExtractInst:
  case ValueKind::OpenExistentialValueInst:
  case ValueKind::OpenExistentialBoxValueInst:
    assert(value->getOwnershipKind() == OwnershipKind::Guaranteed);
    return &cast<SingleValueInstruction>(value)->getAllOperands()[0];
  case ValueKind::TuplePackExtractInst:
    assert(value->getOwnershipKind() == OwnershipKind::Guaranteed);
    return &cast<SingleValueInstruction>(value)->getAllOperands()[1];
  }
}

/// If \p value is a an existential or enum, then return the existential or enum
/// operand. These operations are always rewritten by the UseRewriter and always
/// reuse the same storage as their operand. Note that if the operation's result
/// is address-only, then the operand must be address-only and therefore must
/// mapped to ValueStorage.
///
/// If \p value is an unchecked_bitwise_cast or unchecked_value_cast with an
/// address-only source operand, then return the cast operand. When the source
/// operand is loadable, return nullptr instead: the cast result needs its own
/// storage so the loadable source value can be stored into an
/// unchecked_addr_cast view of that storage. The DefRewriter handles this
/// case.
///
/// open_existential_value must reuse storage because the boxed value is shared
/// with other instances of the existential. An explicit copy is needed to
/// obtain an owned value.
///
/// unchecked_enum_data and switch_enum must reuse storage because extracting
/// the payload destroys the enum value.
static Operand *getReusedStorageOperand(SILValue value) {
  switch (value->getKind()) {
  default:
    break;

  case ValueKind::CopyableToMoveOnlyWrapperValueInst:
  case ValueKind::MoveOnlyWrapperToCopyableValueInst:
  case ValueKind::OpenExistentialValueInst:
  case ValueKind::OpenExistentialBoxValueInst:
  case ValueKind::UncheckedEnumDataInst:
    return &cast<SingleValueInstruction>(value)->getOperandRef(0);

  case ValueKind::UncheckedValueCastInst:
  case ValueKind::UncheckedBitwiseCastInst: {
    // Only share storage when the source is address-only. A loadable source
    // has no ValueStorage to share; the DefRewriter materializes fresh storage
    // for the cast result and stores the loadable source through an
    // unchecked_addr_cast view.
    auto *castInst = cast<SingleValueInstruction>(value);
    if (!castInst->getOperand(0)->getType().isAddressOnly(
            *castInst->getFunction()))
      return nullptr;
    return &castInst->getOperandRef(0);
  }

  case ValueKind::SILPhiArgument: {
    if (auto *term = cast<SILPhiArgument>(value)->getTerminatorForResult()) {
      if (auto *switchEnum = dyn_cast<SwitchEnumInst>(term)) {
        return &switchEnum->getAllOperands()[0];
      }
      if (auto *checkedCastBr = dyn_cast<CheckedCastBranchInst>(term)) {
        if (value->getParentBlock() == checkedCastBr->getFailureBB()) {
          return &checkedCastBr->getAllOperands()[0];
        }
      }
    }
    break;
  }
  }
  return nullptr;
}

/// If \p operand can project into its user, return the SILValue representing
/// user's storage. The user may compose an aggregate from its operands or
/// forwards its operands to arguments.
///
/// TODO: Handle SwitchValueInst
static SILValue getProjectedUseValue(Operand *operand) {
  auto *user = operand->getUser();
  switch (user->getKind()) {
  default:
    break;

  // structs an enums are straightforward compositions.
  case SILInstructionKind::StructInst:
  case SILInstructionKind::EnumInst:
    return cast<SingleValueInstruction>(user);

  // init_existential_value composes an existential value, but may depends on
  // opened archetypes. The caller will need to check that storage dominates
  // the opened types.
  case SILInstructionKind::InitExistentialValueInst:
    return cast<SingleValueInstruction>(user);

  // A tuple is either a composition or forwards its element through a return
  // through function argument storage. Either way, its element can be a
  // use projection.
  case SILInstructionKind::TupleInst:
    return getTupleStorageValue(operand);

  // Return instructions can project into the return value.
  case SILInstructionKind::ReturnInst:
    return getSingleReturnAddress(operand);
  }
  return SILValue();
}

/// A guaranteed cast of a loadable value has no operand storage to borrow. Its
/// own storage holds a bitwise copy of the operand that nothing destroys.
static bool isGuaranteedCastOfLoadable(SILValue value) {
  if (value->getOwnershipKind() != OwnershipKind::Guaranteed ||
      !isa<UncheckedValueCastInst>(value))
    return false;
  auto *castInst = cast<SingleValueInstruction>(value);
  return !castInst->getOperand(0)->getType().isAddressOnly(
      *castInst->getFunction());
}

static bool doesNotNeedStackAllocation(SILValue value) {
  auto *defInst = value->getDefiningInstruction();
  if (!defInst)
    return false;
  // [in_guaranteed_begin_apply_results] OSSA ensures that every use of a
  // guaranteed value resulting from a begin_apply will occur in the
  // coroutine's range (i.e. "before" the end_apply/abort apply).
  // AddressLowering takes advantage of this lack of uses outside of the
  // coroutine's range to directly use the storage that is yielded by the
  // coroutine rather than moving it to local storage.
  //
  // It is, however, valid in OSSA to have uses of an owned value produced by a
  // begin_apply outside of the coroutine range.  So in that case, it is
  // necessary to introduce new storage and move to it.
  if (isa<LoadBorrowInst>(defInst) || isa<DereferenceBorrowInst>(defInst) ||
      (isa<BeginApplyInst>(defInst) &&
       value->getOwnershipKind() == OwnershipKind::Guaranteed))
    return true;

  // A @guaranteed_address apply result should use the borrowed address
  // returned by the callee after lowering. The ApplyRewriter will do that
  // mapping instead of relying on a stack allocation to be synthesized.
  if (auto *applyInst = dyn_cast<ApplyInst>(value))
    if (getLoweredCallConv(ApplySite(applyInst)).hasGuaranteedAddressResult())
      return true;

  return false;
}
//===----------------------------------------------------------------------===//
//                          OpaqueStorageAllocation
//
// For each ValueStorage, first determine whether it can project out of its
// definition's storage or into the storage of a use. If so, record the
// projection information. Otherwise emit an alloc_stack for this storage root.
// ===---------------------------------------------------------------------===//

// Record a storage projection from the source of the given operand into its
// use (e.g. struct_extract, tuple_extract, switch_enum).
void ValueStorageMap::recordDefProjection(Operand *oper,
                                          SILValue projectedValue) {
  auto &storage = getStorage(projectedValue);
  storage.projectedStorageID = getOrdinal(oper->get());
  storage.isDefProjection = true;
}

// Mark this operand as coalesced with \p userValue storage.
void ValueStorageMap::recordComposingUseProjection(Operand *oper,
                                                   SILValue userValue) {
  auto &storage = getStorage(oper->get());
  assert(!storage.isAllocated());
  storage.projectedStorageID = getOrdinal(userValue);

  storage.projectedOperandNum = oper->getOperandNumber();
  assert(storage.projectedOperandNum == oper->getOperandNumber() &&
         "operand overflow");

  storage.isUseProjection = true;

  if (userValue->getType().getEnumDecl() ||
      userValue->getType().isExistentialType()) {
    storage.initializes = true;
  }
  assert(!storage.isPhiProjection());
}

// Mark this phi operand as coalesced with the phi storage.
void ValueStorageMap::recordPhiUseProjection(Operand *operand,
                                             SILPhiArgument *phi) {
  assert(isa<BranchInst>(operand->getUser()));

  auto &storage = getStorage(operand->get());
  assert(!storage.isAllocated());
  assert(storage.projectedOperandNum == ValueStorage::InvalidOper);

  storage.projectedStorageID = getOrdinal(phi);
  storage.isUseProjection = true;

  assert(storage.isPhiProjection());
}

bool ValueStorageMap::isComposingUseProjection(Operand *oper) const {
  auto hashPos = valueHashMap.find(oper->get());
  if (hashPos == valueHashMap.end())
    return false;

  auto &srcStorage = valueVector[hashPos->second].storage;
  if (!srcStorage.isUseProjection)
    return false;

  return srcStorage.projectedOperandNum == oper->getOperandNumber();
}

namespace {
enum class SinkResult {
  NoUsers,
  Unmoved,
  Moved,
};

/// Allocate storage on the stack for every opaque value defined in this
/// function in postorder. If the definition is an argument of this function,
/// simply replace the function argument with an address representing the
/// caller's storage.
class OpaqueStorageAllocation {
  AddressLoweringState &pass;
  /// The alloc_stacks that have been created which eventually need to have
  /// corresponding dealloc_stacks created.
  ///
  /// Supports erasure because created alloc_stacks may be erased when block
  /// arguments are coalesced.
  SmallBlotSetVector<AllocStackInst *, 16> allocs;
  /// The alloc_stacks that have been created which eventually need to be
  /// positioned appropriately.
  ///
  /// The subset of allocs which aren't for opened existentials.
  InstructionSet allocsToReposition;

public:
  explicit OpaqueStorageAllocation(AddressLoweringState &pass)
      : pass(pass), allocsToReposition(pass.function) {}

  void allocateOpaqueStorage();
  /// Position alloc_stacks according to uses and create dealloc_stacks that
  /// jointly postdominate.
  void finalizeOpaqueStorage();

  void sinkProjections();

protected:
  void allocateValue(SILValue value);
  bool findProjectionIntoUseImpl(SILValue value,
                                 ArrayRef<SILValue> incomingValues,
                                 bool intoPhi);

  bool findValueProjectionIntoUse(SILValue value) {
    return findProjectionIntoUseImpl(value, ArrayRef<SILValue>(value), false);
  }

  bool findPhiProjectionIntoUse(SILValue value,
                                ArrayRef<SILValue> incomingValues) {
    return findProjectionIntoUseImpl(value, incomingValues, true);
  }

  bool checkStorageDominates(ArrayRef<SILValue> dominands,
                             ArrayRef<SILValue> incomingValues);

  bool projectsIntoExistential(Operand *use, SILValue userValue) const;

  void allocatePhi(PhiValue phi);

  void removeAllocation(SILValue value);

  AllocStackInst *createStackAllocation(SILValue value);

  void createStackAllocationStorage(SILValue value) {
    pass.valueStorageMap.getStorage(value).storageAddress =
        createStackAllocation(value);
  }

  SinkResult sinkToUses(SingleValueInstruction *svi, DominanceInfo *domInfo);
};
} // end anonymous namespace

/// Top-level entry point: allocate storage for all opaque/resilient values.
void OpaqueStorageAllocation::allocateOpaqueStorage() {
  // Create an AllocStack for every opaque value defined in the function.  Visit
  // values in post-order to create storage for aggregates before subobjects.
  for (auto &valueStorageI : llvm::reverse(pass.valueStorageMap)) {
    SILValue value = valueStorageI.value;
    if (!PhiValue(value))
      allocateValue(value);
  }
  // Only allocate phis after all SSA values have been allocated. allocatedValue
  // assumes SSA form without checking interference. At that point, multiple
  // SILValues can share storage via projections, but the storage is still
  // singly defined. However, allocatePhi may coalesce multiple values, or even
  // a single value across multiple loop iterations. The burden for checking
  // interference is entirely on allocatePhi.
  for (auto &valueStorageI : llvm::reverse(pass.valueStorageMap)) {
    if (auto phi = PhiValue(valueStorageI.value)) {
      allocatePhi(phi);
    }
  }
}

/// Allocate storage for a single opaque/resilient value.
void OpaqueStorageAllocation::allocateValue(SILValue value) {
  // Phis must be deferred.
  assert(!PhiValue(value));

  // Pseudo call results have no storage.
  assert(!isPseudoCallResult(value));

  // Pseudo return values have no storage.
  assert(!isPseudoReturnValue(value));

  auto &storage = pass.valueStorageMap.getStorage(value);

  // Fake loads for incoming function arguments are already rewritten; so are
  // outgoing function arguments.
  if (storage.isRewritten)
    return;

  // Function arguments are preallocated to fake loads, so they aren't mapped to
  // storage, and indirect results are already rewritten.
  assert(!isa<SILFunctionArgument>(value));

  assert(!storage.isAllocated());

  if (getReusedStorageOperand(value))
    return;

  if (doesNotNeedStackAllocation(value))
    return;

  // Check for values that inherently project storage from their operand.
  if (auto *storageOper = getProjectedDefOperand(value)) {
    pass.valueStorageMap.recordDefProjection(storageOper, value);
    return;
  }

  if (isGuaranteedCastOfLoadable(value)) {
    createStackAllocationStorage(value);
    return;
  }

  if (value->getOwnershipKind() == OwnershipKind::Guaranteed) {
    value->dump();
    llvm::report_fatal_error("^^^ guaranteed values must reuse storage");
  }

  // Attempt to reuse a user's storage.
  if (findValueProjectionIntoUse(value))
    return;

  // Eagerly create stack allocation. This way any operands can check
  // alloc_stack dominance before their storage is coalesced with this
  // value. Unfortunately, this alloc_stack may be dead if we later coalesce
  // this value's storage with a branch use.
  createStackAllocationStorage(value);
}
SILInstruction *AddressLoweringState::getLatestOpeningInst(
    const ValueStorageMap::ValueStoragePair *pair) const {
  if (!pair->storage.latestOpeningInst.has_value()) {
    auto *loi = getLatestOpeningInst(pair->value->getType());
    pair->storage.latestOpeningInst = {loi};
  }
  return pair->storage.latestOpeningInst.value();
}

void AddressLoweringState::getDominandsForUseProjection(
    SILValue userValue, SmallVectorImpl<SILValue> &dominands) const {
  assert(!getProjectedDefOperand(userValue));
  assert(!valueStorageMap.getStorage(userValue).isDefProjection);
  for (auto *pair : valueStorageMap.getProjections(userValue)) {
    auto const &storage = pair->storage;
    // Every projection in the chain is a use projection.
    //
    // By precondition, `userValue` is a projected-use value for \p use.  That
    // is
    //     userValue = aggregate (...)
    //
    // So `userValue`'s storage isn't a def-projection.  For if it were, then
    //     userValue = disaggregate (...)
    // but no opcode is both an aggregate and a disaggregate.
    //
    // So storage(userValue) is either a non-projection or a use-projection.  If
    // it's non-projection, then we're done.
    //
    // If it's a use-projection
    //    userValue -use-> %p
    // then every subsequent projection must be a use-projection
    // [projection_chain_structure].
    assert(storage.isUseProjection || !storage.isProjection());
    assert(!(storage.isProjection() && storage.storageAddress) &&
           "projections have not yet been materialized!?");
    if (auto *loi = getLatestOpeningInst(pair)) {
      // In order for an opaque value to reuse the storage of some recursive
      // aggregate, it must dominate the instructions that open archetypes that
      // occur at every layer of the aggregation.
      dominands.push_back(cast<SingleValueInstruction>(loi));
    }
    if (!storage.isProjection()) {
      // Reached the bottom of the projection tower.  There must be storage.
      assert(storage.storageAddress);
      dominands.push_back(storage.storageAddress);
    }
  }
  assert(dominands.size() > 0 && "found no storage!?");
}

/// Find a use of \p value that can provide the value's storage.
///
/// \p incomingValues is a Range of SILValues (e.g. ArrayRef<SILValue>),
/// that all need \p value's storage to be available in their scope.
bool OpaqueStorageAllocation::findProjectionIntoUseImpl(
    SILValue value, ArrayRef<SILValue> incomingValues, bool intoPhi) {
  // Def-projections take precedence.
  assert(!getProjectedDefOperand(value) && !getReusedStorageOperand(value));

  for (Operand *use : value->getUses()) {
    // Get the user's value, whose storage we would project into.
    SILValue userValue = getProjectedUseValue(use);
    if (!userValue)
      continue;

    assert(!getProjectedDefOperand(userValue) &&
           "opcode that is both a use projection and def projection!?");

    // Avoid handling preposterous types.
    if (use->getOperandNumber() > UINT16_MAX)
      continue;

    // If the user is not a phi (`intoPhi` == false), then it is always*
    // possible to materialize initialization at the single point at which the
    // address must be available.  *Subject to the following dominance check.
    if (intoPhi &&
        llvm::any_of(pass.valueStorageMap.getProjections(userValue),
                     [&](auto *pair) { return pair->storage.initializes; })) {
      // Materializing an address for a coalesced phi (`intoPhi` == true),
      // however, cannot rematerialize initialization, because that would
      // require the address to be available on both sides of the phi.  But we
      // can't create an address phi.
      //
      // Concretely, given:
      //
      //     left:
      //       %e1 = init_existential_value %v1
      //       br merge(%e1 : $P)
      //     right:
      //       %e2 = init_existential_value %v2
      //       br merge(%e2 : $P)
      //     merge(%e : @owned $P):
      //
      // we can't produce a single init_existential_addr instruction in the
      // `merge` block
      //
      //     merge:
      //       init_existential_addr ???
      //
      // because doing so would require an address phi
      //
      //     merge(%addr : $*): // invalid!
      //       init_existential_addr %addr
      continue;
    }

    // Materializing an address within an existential's payload initializes the
    // existential, possibly allocating its box. Only the composing use
    // completes that initialization, so it must be the only way \p value's
    // lifetime ends.
    if (value->getSingleConsumingUse() != use &&
        projectsIntoExistential(use, userValue))
      continue;

    // Recurse through all storage projections to find (1) the point where the
    // storage has been allocated and (2) any opening instructions involved in
    // any of those projections' types.
    //
    // The base storage address and all of the opened types used by the
    // projections must dominate `incomingValues` because the address
    // projections for each `incomingValue` must be materialized no later than
    // at `incomingValue->getDefiningInsertionPoint()` (but perhaps earlier,
    // see getProjectionInsertionPoint).
    SmallVector<SILValue, 4> dominands;
    pass.getDominandsForUseProjection(userValue, dominands);

    if (!checkStorageDominates(dominands, incomingValues))
      continue;

    LLVM_DEBUG(llvm::dbgs() << "  PROJECT "; value->dump();
               llvm::dbgs() << "  into use "; use->getUser()->dump());

    pass.valueStorageMap.recordComposingUseProjection(use, userValue);
    return true;
  }
  return false;
}

/// Return true if projecting into \p use places its operand's storage within
/// the payload of an existential composed by init_existential_value, either
/// directly or through the storage of \p userValue.
bool OpaqueStorageAllocation::projectsIntoExistential(
    Operand *use, SILValue userValue) const {
  if (isa<InitExistentialValueInst>(use->getUser()))
    return true;

  return llvm::any_of(
      pass.valueStorageMap.getProjections(userValue), [&](auto *pair) {
        return pair->storage.isComposingUseProjection() &&
               isa<InitExistentialValueInst>(
                   pass.valueStorageMap.getProjectedStorage(pair->storage)
                       .value);
      });
}

bool OpaqueStorageAllocation::checkStorageDominates(
    ArrayRef<SILValue> dominands, ArrayRef<SILValue> incomingValues) {

  for (auto dominand : dominands) {
    for (SILValue incomingValue : incomingValues) {
      if (auto *defInst = incomingValue->getDefiningInstruction()) {
        if (!pass.domInfo->properlyDominates(dominand, defInst))
          return false;
        continue;
      }
      auto *arg = cast<SILArgument>(incomingValue);
      // Function arguments always dominate.
      if (isa<SILFunctionArgument>(arg))
        continue;
      // Handle both phis and terminator results.
      auto *bbArg = cast<SILPhiArgument>(incomingValue);
      // The storage block must strictly dominate the argument block.
      if (!pass.domInfo->properlyDominates(dominand->getParentBlock(),
                                           bbArg->getParent())) {
        return false;
      }
    }
  }
  return true;
}

void OpaqueStorageAllocation::allocatePhi(PhiValue phi) {
  // Coalesces phi operand storage with the phi storage. The algorithm processes
  // all incoming values at once, so it is run when visiting the block argument.
  //
  // The phi operand projections are computed first to give them priority. Then
  // we determine if the phi itself can share storage with one of its users.
  CoalescedPhi coalescedPhi;
  coalescedPhi.coalesce(phi, pass.valueStorageMap, pass.domInfo);

  SmallVector<SILValue, 4> coalescedValues;
  coalescedValues.reserve(coalescedPhi.getCoalescedOperands().size());
  for (SILValue value : coalescedPhi.getCoalescedValues())
    coalescedValues.push_back(value);

  if (!findPhiProjectionIntoUse(phi, coalescedValues))
    createStackAllocationStorage(phi);

  // Regardless of whether we projected into a user or allocated storage,
  // provide this storage to all the incoming values that can reuse it.
  for (Operand *phiOper : coalescedPhi.getCoalescedOperands()) {
    removeAllocation(phiOper->get());
    pass.valueStorageMap.recordPhiUseProjection(phiOper,
                                                PhiOperand(phiOper).getValue());
  }
}

// Unfortunately, we create alloc_stack instructions for SSA values before
// coalescing block arguments. This temporary storage now needs to be removed.
void OpaqueStorageAllocation::removeAllocation(SILValue value) {
  auto &storage = pass.valueStorageMap.getStorage(value);
  auto *allocInst = cast<AllocStackInst>(storage.storageAddress);
  storage.storageAddress = nullptr;

  // It's only use should be dealloc_stacks.
  SmallVector<Operand *, 4> uses(allocInst->getUses());
  for (Operand *use : uses) {
    pass.deleter.forceDelete(cast<DeallocStackInst>(use->getUser()));
  }
  allocs.erase(allocInst);
  pass.deleter.forceDelete(allocInst);
}

SILInstruction *AddressLoweringState::getLatestOpeningInst(SILType ty) const {
  SILInstruction *latestOpeningInst = nullptr;
  ty.getASTType().visit([&](CanType type) {
    auto archetype = dyn_cast<ArchetypeType>(type);
    if (!archetype)
      return;

    if (auto openedTy = getLocalArchetypeOf(archetype)) {
      auto openingVal =
          getModule()->getRootLocalArchetypeDef(openedTy, function);

      assert(openingVal && "all opened archetypes should be resolved");
      auto *openingInst = openingVal->getDefiningInstruction();
      if (latestOpeningInst) {
        if (domInfo->dominates(openingInst, latestOpeningInst))
          return;

        assert(domInfo->dominates(latestOpeningInst, openingInst) &&
               "opened archetypes must dominate their uses");
      }
      latestOpeningInst = openingInst;
    }
  });
  return latestOpeningInst;
}

// Create alloc_stack that dominates an owned value \p value. Create
// jointly-postdominating dealloc_stack instructions.  Nesting will be fixed
// later.
//
// Any value that may be used by a return instruction must be deallocated
// immediately before the return. This allows the return to be rewritten by
// loading from storage.
AllocStackInst *OpaqueStorageAllocation::createStackAllocation(SILValue value) {
  assert((value->getOwnershipKind() != OwnershipKind::Guaranteed ||
          isGuaranteedCastOfLoadable(value)) &&
         "creating storage for a guaranteed value implies a copy");
  // Instructions that produce an opened type never reach here because they
  // have guaranteed ownership--they project their storage. We reach this
  // point after the opened value has been copied.
  assert((!value->getDefiningInstruction() ||
          !value->getDefiningInstruction()->definesLocalArchetypes())
         && "owned open_existential is unsupported");

  SILType allocTy = value->getType();

  // For opened existential types, allocate stack space at the type
  // definition. Allocating as early as possible provides more opportunity for
  // creating use projections into value. But allocation must be no earlier
  // than the latest type definition.
  auto *latestOpeningInst = pass.getLatestOpeningInst(allocTy);

  auto allocPt = latestOpeningInst
                     ? latestOpeningInst->getNextInstruction()->getIterator()
                     : pass.function->getEntryBlock()->front().getIterator();
  auto allocBuilder = pass.getBuilder(allocPt);
  AllocStackInst *alloc = allocBuilder.createAllocStack(pass.genLoc(), allocTy);
  allocs.insert(alloc);
  if (latestOpeningInst == nullptr) {
    allocsToReposition.insert(alloc);
  }
  return alloc;
}

SinkResult OpaqueStorageAllocation::sinkToUses(SingleValueInstruction *svi,
                                               DominanceInfo *domInfo) {
  // Fast paths for 0 and 1 users.

  if (svi->use_begin() == svi->use_end()) {
    return SinkResult::NoUsers;
  }

  if (auto *use = svi->getSingleUse()) {
    auto *user = use->getUser();
    if (user == svi->getNextInstruction())
      return SinkResult::Unmoved;
    svi->moveBefore(user);
    return SinkResult::Moved;
  }

  // Compute the lca and sink the instruction to before its first user or its
  // end if there are none.

  SILBasicBlock *lca = domInfo->getLeastCommonAncestorOfUses(svi);

  // If the materialized address is itself an alloc_stack, avoid sinking it
  // into a loop.
  // The deallocs were placed based on the alloc's current location.
  // Relocating the alloc into a loop would re-execute it every iteration
  // without matching deallocs on the back-edge, breaking stack discipline.
  if (auto *asi = dyn_cast<AllocStackInst>(svi)) {
    auto *LI = pass.SLA->get(asi->getFunction());
    auto *startNode = domInfo->getNode(asi->getParent());
    for (auto node = domInfo->getNode(lca); node && node != startNode;
         node = node->getIDom()) {
      if (LI->isLoopHeader(node->getBlock()))
        return SinkResult::Unmoved;
    }
  }

  // The lca may contain a user.  Look for the user to insert before it.
  InstructionSet userSet(svi->getFunction());
  for (auto user : svi->getUsers()) {
    userSet.insert(user);
  }

  for (auto &instruction : *lca) {
    if (userSet.contains(&instruction)) {
      if (&instruction == svi->getNextInstruction())
        return SinkResult::Unmoved;
      svi->moveBefore(&instruction);
      return SinkResult::Moved;
    }
  }

  // No user was found in the lca, move to before the end.
  svi->moveBefore(&lca->back());
  return SinkResult::Moved;
}

void OpaqueStorageAllocation::finalizeOpaqueStorage() {
  for (auto *scratch : pass.enumScratchAllocs)
    allocs.insert(scratch);

  SmallVector<SILBasicBlock *, 4> boundary;
  for (auto maybeAlloc : allocs) {
    // An allocation may be erased when coalescing block arguments.
    if (!maybeAlloc.has_value())
      continue;

    auto *alloc = maybeAlloc.value();

    if (allocsToReposition.contains(alloc)) {
      auto allocPt =
          &*pass.domInfo->getLeastCommonAncestorOfUses(alloc)->begin();
      alloc->moveBefore(allocPt);
    }

    // Deallocate at the predecessors of dominance frontier blocks that are
    // dominated by the alloc to ensure that allocation encloses not only the
    // uses of the current value, but also of any values reusing this storage as
    // a use projection.
    computeDominatedBoundaryBlocks(alloc->getParent(), pass.domInfo, boundary);
    for (SILBasicBlock *deallocBlock : boundary) {
      // Owned values need not be destroyed on paths terminating in
      // `unreachable`, so the corresponding storage need not be deallocated
      // there either; emitting a dealloc_stack in such a block could free
      // storage that was never deinitialized.
      if (DeadEndBlocks::triviallyEndsInUnreachable(deallocBlock))
        continue;
      auto deallocBuilder = pass.getBuilder(deallocBlock->back().getIterator());
      deallocBuilder.createDeallocStack(pass.genLoc(), alloc);
    }
    boundary.clear();
  }
}

void OpaqueStorageAllocation::sinkProjections() {
  // First, sink use projections to their uses.  It's necessary to do this
  // separately from sinking projections in valueStorageMap because not all use
  // projections are recorded there (those for non-canonical users and those for
  // phis).
  //
  // Done in reverse order because outer projections are materialized first and
  // so appear in `useProjections` before inner projections, and inner
  // projections must be sunk first.
  for (auto projection : llvm::reverse(pass.useProjections)) {
    assert(projection);
    auto *svi = dyn_cast<SingleValueInstruction>(projection);
    assert(svi);
    auto sank = sinkToUses(svi, pass.domInfo);
    if (sank == SinkResult::NoUsers) {
      pass.deleter.forceDelete(svi);
    }
  }

  // Second, sink all storage from the valueStorageMap.
  for (auto pair : llvm::reverse(pass.valueStorageMap)) {
    auto addr = pair.storage.getMaterializedAddress();
    if (!pair.storage.isProjection())
      continue;
    auto *inst = dyn_cast<SingleValueInstruction>(addr);
    if (!inst)
      continue;
    // Sinking markers would risk separating them from initializations.
    if (isa<MarkUnresolvedNonCopyableValueInst>(inst))
      continue;
    auto sank = sinkToUses(inst, pass.domInfo);
    if (sank == SinkResult::NoUsers) {
      pass.deleter.forceDelete(inst);
    }
  }
}

//===----------------------------------------------------------------------===//
//                           AddressMaterialization
//
//            Materialize storage addresses, generate projections.
//===----------------------------------------------------------------------===//

namespace {
/// Materialize the address of a value's storage. For values that are directly
/// mapped to a storage location, return the mapped `AllocStackInst`.  For
/// subobjects emit any necessary `_addr` projections using the provided
/// `SILBuilder`.
///
/// This is a common utility for PhiRewriter, CallArgRewriter, ApplyRewriter,
/// ReturnRewriter, UseRewriter, and DefRewriter.
class AddressMaterialization {
  AddressLoweringState &pass;
  SILBuilder projectionBuilder;
  SILBuilder &moveBuilder;

public:
  AddressMaterialization(AddressLoweringState &pass, SILValue projectedValue,
                         SILBuilder &moveBuilder)
      : pass(pass),
        projectionBuilder(pass.getBuilder(
            getProjectionInsertionPoint(projectedValue, pass)->getIterator())),
        moveBuilder(moveBuilder) {}

  /// Return the address of the storage for `origValue`. This may involve
  /// materializing projections. Record the materialized address as storage for
  /// origValue. Called once at the definition of \p origValue.
  SILValue materializeAddress(SILValue origValue) {
    ValueStorage &storage = pass.valueStorageMap.getStorage(origValue);
    if (storage.storageAddress)
      return storage.storageAddress;

    if (storage.isUseProjection) {
      recursivelyMaterializeStorage(storage, /*intoPhiOperand*/ false);
    } else {
      assert(storage.isDefProjection);
      storage.storageAddress = materializeDefProjection(origValue);
    }
    return storage.storageAddress;
  }

  void initializeComposingUse(Operand *operand);

  SILValue recursivelyMaterializeStorage(ValueStorage &storage,
                                         bool intoPhiOperand);

  SILValue materializeDefProjection(SILValue origValue);

protected:
  SILValue materializeStructExtract(SILInstruction *extractInst,
                                    SILValue elementValue, unsigned fieldIdx);

  SILValue materializeTupleExtract(SILInstruction *extractInst,
                                   SILValue elementValue, unsigned fieldIdx);
  SILValue materializeTuplePackExtract(SILInstruction *extractInst,
                                       SILValue elementValue, SILValue index);

  SILValue materializeProjectionIntoUse(Operand *operand, bool intoPhiOperand);
  SILValue materializeProjectionIntoUseImpl(Operand *operand,
                                            bool intoPhiOperand);

  SILValue materializeComposingUser(SingleValueInstruction *user,
                                    bool intoPhiOperand) {
    return recursivelyMaterializeStorage(pass.valueStorageMap.getStorage(user),
                                         intoPhiOperand);
  }

  /// Where to insert the instructions by means of which the address
  /// corresponding to userValue should be materialized.
  ///
  /// Related to getDominandsForUseProjection.  Specifically, the dominands that
  /// it discovers must all be rediscovered here and must all be dominated by
  /// the returned insertion point.
  ///
  /// @returns nonnull instruction
  static SILInstruction *
  getProjectionInsertionPoint(SILValue userValue, AddressLoweringState &pass);
};
} // anonymous namespace

/// Given the operand of an aggregate instruction (struct, tuple, enum), ensure
/// that the in-memory subobject is initialized. Generates an address
/// projection and copy if needed.
///
/// If the operand projects into its use, then the memory was already
/// initialized when visiting the use.
///
/// It's ok for the builder to reuse the user's SILLocation because
/// initializeComposingUse always inserts code immediately before the user.
void AddressMaterialization::initializeComposingUse(Operand *operand) {
  SILValue def = operand->get();
  if (def->getType().isAddressOnly(*pass.function)) {
    ValueStorage &storage = pass.valueStorageMap.getStorage(def);
    assert(storage.isRewritten && "Source value should be rewritten");

    // If the operand projects into one of its users and this user is that one
    // into which it projects, then the memory was already initialized.  If it's
    // another user, however, that memory is _not_initialized.
    if (storage.isUseProjection) {
      auto *aggregate = dyn_cast<SingleValueInstruction>(operand->getUser());
      if (aggregate && (storage.projectedStorageID ==
                        pass.valueStorageMap.getOrdinal(aggregate))) {
        return;
      }
    }

    auto destAddr =
        materializeProjectionIntoUse(operand, /*intoPhiOperand*/ false);
    moveBuilder.createCopyAddr(operand->getUser()->getLoc(),
                               storage.storageAddress, destAddr,
                               getMoveKind(def->getType(), pass.function),
                               IsInitialization);
    return;
  }
  SILValue destAddr = materializeProjectionIntoUse(operand,
                                                   /*intoPhiOperand*/ false);
  moveBuilder.createTrivialStoreOr(operand->getUser()->getLoc(), operand->get(),
                                   destAddr, StoreOwnershipQualifier::Init);
}

// Recursively materialize the address for storage at the point that an operand
// may project into it via either a composing-use (struct, tuple, enum) or phi
// projection.
//
// Precondition: \p storage is not a def-projection.
//
// If \p intoPhiOperand is true, this materializes the address in the path that
// reaches a phi operand, not the phi block itself. Do not map the storage onto
// the materialized address.
//
// If \p intoPhiOperand is false, then the materialized address is guaranteed to
// dominate the composing user. Map the user onto this address to avoid
// rematerialization.
//
// Note: This only materializes the address for the purpose of projection an
// operand into the storage. It does not materialize the final address of
// storage after materializing the result. In particular, it materializes
// init_enum_data_addr, but not inject_enum_addr.
//
SILValue
AddressMaterialization::recursivelyMaterializeStorage(ValueStorage &storage,
                                                      bool intoPhiOperand) {
  // If this storage is already materialized, then simply return its
  // address. This not only avoids redundant projections, but is necessary for
  // correctness when emitting init_enum_data_addr.
  if (!intoPhiOperand && storage.storageAddress)
    return storage.storageAddress;

  auto recordAddress = [&](SILValue address) {
    if (!intoPhiOperand)
      storage.storageAddress = address;
    return address;
  };
  if (storage.isComposingUseProjection()) {
    // Handle chains of composing users.
    auto &useStorage = pass.valueStorageMap.getProjectedStorage(storage);
    SILValue useVal = useStorage.value;
    if (auto *defInst = useVal->getDefiningInstruction()) {
      Operand *useOper =
          &defInst->getAllOperands()[storage.projectedOperandNum];
      return recordAddress(
          materializeProjectionIntoUse(useOper, intoPhiOperand));
    }
    // For indirect function results, projectedOperandNum is the index into
    // the tuple of opaque results, which isn't useful here.
    assert(isa<SILFunctionArgument>(useVal) && useStorage.storage.isRewritten);
    return recordAddress(useStorage.storage.storageAddress);
  }
  if (storage.isPhiProjection()) {
    return recordAddress(recursivelyMaterializeStorage(
        pass.valueStorageMap.getProjectedStorage(storage).storage,
        /*intoPhiOperand*/ true));
  }
  assert(!storage.isProjection() &&
         "a composing user may not also be a def projection");
  return storage.storageAddress;
}

/// Materialize the address of a subobject.
///
/// \param origValue is a value associated with the subobject storage. It is
/// either a SingleValueInstruction projection or a terminator result.
SILValue AddressMaterialization::materializeDefProjection(SILValue origValue) {
  switch (origValue->getKind()) {
  default:
    llvm_unreachable("Unexpected projection from def.");

  case ValueKind::CopyValueInst:
    assert(isStoreCopy(origValue) || isMarkUnresolvedCopy(origValue));
    return pass.getMaterializedAddress(
        cast<CopyValueInst>(origValue)->getOperand());

  case ValueKind::MultipleValueInstructionResult: {
    auto *result = cast<MultipleValueInstructionResult>(origValue);
    SILInstruction *destructure = result->getParent();
    switch (destructure->getKind()) {
    default:
      llvm_unreachable("Unexpected projection from def.");

    case SILInstructionKind::DestructureStructInst: {
      return materializeStructExtract(destructure, origValue,
                                      result->getIndex());
      break;
    }
    case SILInstructionKind::DestructureTupleInst: {
      return materializeTupleExtract(destructure, origValue,
                                     result->getIndex());
      break;
    }
    }
  }
  case ValueKind::StructExtractInst: {
    auto *extractInst = cast<StructExtractInst>(origValue);
    return materializeStructExtract(extractInst, origValue,
                                    extractInst->getFieldIndex());
  }
  case ValueKind::TupleExtractInst: {
    auto *extractInst = cast<TupleExtractInst>(origValue);
    return materializeTupleExtract(extractInst, origValue,
                                   extractInst->getFieldIndex());
  }
  case ValueKind::TuplePackExtractInst: {
    auto *extractInst = cast<TuplePackExtractInst>(origValue);
    return materializeTuplePackExtract(extractInst, origValue,
                                       extractInst->getIndex());
  }
  case ValueKind::SILPhiArgument: {
    // Handle this in the caller. unchecked_take_enum_data_addr is
    // destructive. It cannot be materialized on demand.
    llvm_unreachable("Unimplemented switch_enum optimization");
  }
  }
}

// \p structInst is a unary instruction whose first operand is a struct.
SILValue AddressMaterialization::materializeStructExtract(
    SILInstruction *extractInst, SILValue elementValue, unsigned fieldIdx) {
  auto structVal = extractInst->getOperand(0);
  SILValue srcAddr = pass.getMaterializedAddress(structVal);
  auto *structType = structVal->getType().getStructDecl();
  auto *varDecl = structType->getStoredProperties()[fieldIdx];
  return projectionBuilder.createStructElementAddr(
      pass.genLoc(), srcAddr, varDecl,
      elementValue->getType().getAddressType());
}

// \p tupleInst is a unary instruction whose first operand is a tuple.
SILValue AddressMaterialization::materializeTupleExtract(
    SILInstruction *extractInst, SILValue elementValue, unsigned fieldIdx) {
  SILValue srcAddr = pass.getMaterializedAddress(extractInst->getOperand(0));
  return projectionBuilder.createTupleElementAddr(
      pass.genLoc(), srcAddr, fieldIdx,
      elementValue->getType().getAddressType());
}

SILValue AddressMaterialization::materializeTuplePackExtract(
    SILInstruction *extractInst, SILValue elementValue, SILValue fieldIdx) {
  SILValue srcAddr = pass.getMaterializedAddress(extractInst->getOperand(1));
  return projectionBuilder.createTuplePackElementAddr(
      pass.genLoc(), fieldIdx, srcAddr,
      elementValue->getType().getAddressType());
}

SILValue
AddressMaterialization::materializeProjectionIntoUse(Operand *operand,
                                                     bool intoPhiOperand) {
  auto projection = materializeProjectionIntoUseImpl(operand, intoPhiOperand);
  pass.useProjections.push_back(projection);
  return projection;
}

/// Recursively materialize the address of a subobject that is a member of the
/// operand's user. The operand's user must be an aggregate struct, tuple, enum,
/// init_existential_value.
SILValue
AddressMaterialization::materializeProjectionIntoUseImpl(Operand *operand,
                                                         bool intoPhiOperand) {
  SILInstruction *user = operand->getUser();
  switch (user->getKind()) {
  default:
    LLVM_DEBUG(user->dump());
    llvm_unreachable("Unexpected projection from use.");
  case SILInstructionKind::EnumInst: {
    auto *enumInst = cast<EnumInst>(user);
    SILValue enumAddr = materializeComposingUser(enumInst, intoPhiOperand);
    return projectionBuilder.createInitEnumDataAddr(
        pass.genLoc(), enumAddr, enumInst->getElement(),
        operand->get()->getType().getAddressType());
  }
  case SILInstructionKind::InitExistentialValueInst: {
    auto *initExistentialValue = cast<InitExistentialValueInst>(user);
    SILValue containerAddr =
        materializeComposingUser(initExistentialValue, intoPhiOperand);
    auto canTy = initExistentialValue->getFormalConcreteType();
    auto opaque = Lowering::AbstractionPattern::getOpaque();
    auto &concreteTL = pass.function->getTypeLowering(opaque, canTy);
    return projectionBuilder.createInitExistentialAddr(
        pass.genLoc(), containerAddr, canTy, concreteTL.getLoweredType(),
        initExistentialValue->getConformances());
  }
  case SILInstructionKind::StructInst: {
    auto *structInst = cast<StructInst>(user);

    auto fieldIter = structInst->getStructDecl()->getStoredProperties().begin();
    std::advance(fieldIter, operand->getOperandNumber());

    SILValue structAddr = materializeComposingUser(structInst, intoPhiOperand);
    return projectionBuilder.createStructElementAddr(
        pass.genLoc(), structAddr, *fieldIter,
        operand->get()->getType().getAddressType());
  }
  case SILInstructionKind::TupleInst: {
    auto *tupleInst = cast<TupleInst>(user);
    if (isPseudoReturnValue(tupleInst)) {
      return getIndirectResultArgForDirectResult(
          pass.function, tupleInst->getElementIndex(operand));
    }
    SILValue tupleAddr = materializeComposingUser(tupleInst, intoPhiOperand);
    return projectionBuilder.createTupleElementAddr(
        pass.genLoc(), tupleAddr, operand->getOperandNumber(),
        operand->get()->getType().getAddressType());
  }
  }
}

SILInstruction *AddressMaterialization::getProjectionInsertionPoint(
    SILValue userValue, AddressLoweringState &pass) {
  SILInstruction *latestOpeningInst = nullptr;
  SILInstruction *retval = userValue->getDefiningInsertionPoint();
  for (auto *pair : pass.valueStorageMap.getProjections(userValue)) {
    auto const &storage = pair->storage;
    if (storage.storageAddress) {
      // There's already an address.  Projections should be inserted after it.
      retval = storage.storageAddress->getNextInstruction();
      break;
    }
    // It's necessary to consider obstructions at every level of aggregation*
    // because there is no ordering among the opening instructions which
    // define the types used in the aggregate.
    //
    // * Levels above the first projection for which storage has already been
    //   allocated, however, do not need to be considered _here_ because they
    //   were already considered when determining where to create that
    //   instruction, either in getProjectionInsertionPoint or in
    //   OpaqueStorageAllocation::createStackAllocation.
    if (auto *loi = pass.getLatestOpeningInst(pair)) {
      if (latestOpeningInst) {
        if (pass.domInfo->dominates(loi, latestOpeningInst)) {
          continue;

          assert(pass.domInfo->dominates(latestOpeningInst, loi));
        }
      }
      latestOpeningInst = loi->getNextInstruction();
    }
  }
  assert(retval);
  if (latestOpeningInst) {
    if (pass.domInfo->dominates(retval, latestOpeningInst))
      retval = latestOpeningInst;
    else
      assert(pass.domInfo->dominates(latestOpeningInst, retval));
  }
  return retval;
}

//===----------------------------------------------------------------------===//
//                              PhiRewriter
//
// Insert moves on CFG edges to break phi operand interferences.
//===----------------------------------------------------------------------===//

namespace {

// To materialize a phi operand in the corresponding phi predecessor block:
//
// 1. Materialize the phi address. If the phi projects into a use, this requires
// initialization of the user's storage in each predecessor.
//
// 2. If the phi operand is not coalesced, then move the operand into the
// materialized phi address.
//
// For blocks with multiple phis, all moves of phi operands semantically occur
// in parallel on the CFG edge from the predecessor to the phi block. As these
// moves are inserted into the predecessor's instruction list, maintain the
// illusion of parallel moves by resolving any interference between the phi
// moves. This is done by checking for anti-dependencies to or from other phi
// moves. If one phi move's source reads from another phi move's dest, then the
// read must occur before the write.
//
// Insert a second move to break an anti-dependence cycle when both the source
// and destination of the new phi interferes with other phis (the classic
// phi-swap problem).
//
// Input:
//     addr0 = alloc_stack // storage for val0
//     addr1 = alloc_stack // storage for val1
//   bb1:
//     br bb3(val0, val1)
//   bb2:
//     br bb3(val1, val0)
//   bb3(phi0, phi1):
//
// Output:
//
//   bb1:
//     br bb3(val0, val1)
//   bb2:
//     temp = alloc_stack
//     copy_addr [take] addr0 to [init] temp
//     copy_addr [take] addr1 to [init] addr0
//     copy_addr [take] temp to [init] addr1
//     dealloc_stack temp
//     br bb3(val1, val1)
//   bb3(phi0, phi1):
class PhiRewriter {
  AddressLoweringState &pass;

  // A set of moves from a phi operand storage to phi storage. These logically
  // occur on the CFG edge. Keep track of them to resolve anti-dependencies.
  SmallPtrSet<CopyAddrInst *, 16> phiMoves;

public:
  PhiRewriter(AddressLoweringState &pass) : pass(pass) {}

  void materializeOperand(PhiOperand phiOperand);

protected:
  PhiRewriter(const PhiRewriter &) = delete;
  PhiRewriter &operator=(const PhiRewriter &) = delete;

  CopyAddrInst *createPhiMove(SILBuilder &builder, SILValue from, SILValue to) {
    auto *move = builder.createCopyAddr(
        pass.genLoc(), from, to,
        getMoveKind(from->getType(), pass.function), IsInitialization);
    phiMoves.insert(move);
    return move;
  }

  struct MovePosition {
    SILBasicBlock::iterator latestMovePos;
    bool foundAntiDependenceCycle = false;
  };
  MovePosition findPhiMovePosition(PhiOperand phiOper);
};
} // anonymous namespace

void PhiRewriter::materializeOperand(PhiOperand phiOper) {
  auto &operStorage =
      pass.valueStorageMap.getStorage(phiOper.getOperand()->get());
  if (operStorage.isPhiProjection()) {
    if (operStorage.projectedStorageID ==
        pass.valueStorageMap.getOrdinal(phiOper.getValue())) {
      // This operand was coalesced with this particular phi. No move needed.
      return;
    }
  }
  auto phiOperAddress = operStorage.getMaterializedAddress();

  auto movePos = findPhiMovePosition(phiOper);

  auto builder = pass.getBuilder(movePos.latestMovePos);
  AddressMaterialization addrMat(pass, phiOper.getValue(), builder);

  auto &phiStorage = pass.valueStorageMap.getStorage(phiOper.getValue());
  SILValue phiAddress =
      addrMat.recursivelyMaterializeStorage(phiStorage,
                                            /*intoPhiOperand*/ true);

  if (!movePos.foundAntiDependenceCycle) {
    createPhiMove(builder, phiOperAddress, phiAddress);
    return;
  }
  AllocStackInst *alloc =
      builder.createAllocStack(pass.genLoc(), phiOper.getValue()->getType());
  createPhiMove(builder, phiOperAddress, alloc);

  auto tempBuilder = pass.getBuilder(phiOper.getBranch()->getIterator());
  createPhiMove(tempBuilder, alloc, phiAddress);
  tempBuilder.createDeallocStack(pass.genLoc(), alloc);
}

PhiRewriter &AddressLoweringState::getPhiRewriter() {
  if (!this->phiRewriter) {
    this->phiRewriter = std::make_unique<PhiRewriter>(*this);
  }
  return *(this->phiRewriter.get());
}

// Return the latest position at which a move into this phi may be emitted
// without violating an anti-dependence on another phi move.
PhiRewriter::MovePosition PhiRewriter::findPhiMovePosition(PhiOperand phiOper) {
  auto phiBaseAddress =
      pass.valueStorageMap.getBaseStorage(phiOper.getValue()).storageAddress;

  auto operBaseAddress =
      pass.valueStorageMap.getBaseStorage(phiOper.getOperand()->get())
          .storageAddress;

  auto insertPt = phiOper.getBranch()->getIterator();
  bool foundEarliestInsertPoint = false;

  MovePosition movePos;
  movePos.latestMovePos = insertPt;

  // Continue scanning until all phi moves have been checked for interference.
  for (auto beginIter = phiOper.predBlock->begin(); insertPt != beginIter;) {
    --insertPt;

    auto *phiMove = dyn_cast<CopyAddrInst>(&*insertPt);
    if (!phiMove || !phiMoves.contains(phiMove))
      break;

    if (!foundEarliestInsertPoint &&
        getAccessBase(phiMove->getSrc()) == phiBaseAddress) {
      // Anti-dependence from the phi move to the phi value. Do not move into
      // the phi storage before this point.
      foundEarliestInsertPoint = true;
    }
    if (getAccessBase(phiMove->getDest()) == operBaseAddress) {
      // Anti-dependence from the phi operand to the phi move. Do not move out
      // of the operand storage after this point.
      movePos.latestMovePos = insertPt;
      // If the earliest and latest points conflict, allocate a temporary.
      if (foundEarliestInsertPoint) {
        movePos.foundAntiDependenceCycle = true;
      }
    }
  }
  return movePos;
}

//===----------------------------------------------------------------------===//
//                              CallArgRewriter
//
//  Rewrite call arguments for indirect parameters.
//===----------------------------------------------------------------------===//

namespace {
/// This rewrites one parameter at a time, replacing the incoming
/// object arguments with address-type arguments.
class CallArgRewriter {
  AddressLoweringState &pass;
  ApplySite apply;
  SILLocation callLoc;
  SILBuilder argBuilder;

public:
  CallArgRewriter(ApplySite apply, AddressLoweringState &pass)
      : pass(pass), apply(apply), callLoc(apply.getLoc()),
        argBuilder(pass.getBuilder(apply.getInstruction()->getIterator())) {}

  bool rewriteArguments();

  void rewriteIndirectArgument(Operand *operand);
};
} // end anonymous namespace

/// Rewrite all incoming indirect arguments in place without modifying the call.
bool CallArgRewriter::rewriteArguments() {
  bool changed = false;

  auto origConv = apply.getSubstCalleeConv();
  assert((apply.getNumArguments() == origConv.getNumSILArguments() &&
          apply.asFullApplySite()) ||
         (apply.getNumArguments() <= origConv.getNumParameters() &&
          !apply.asFullApplySite()) &&
             "results should not yet be rewritten");

  for (unsigned argIdx = apply.getSubstCalleeArgIndexOfFirstAppliedArg(),
                endArgIdx = argIdx + apply.getNumArguments();
       argIdx < endArgIdx; ++argIdx) {

    Operand &operand = apply.getArgumentRefAtCalleeArgIndex(argIdx);
    // Ignore arguments that have already been rewritten with an address.
    if (operand.get()->getType().isAddress())
      continue;

    auto argConv = apply.getSubstCalleeConv().getSILArgumentConvention(argIdx);
    if (argConv.isIndirectConvention()) {
      rewriteIndirectArgument(&operand);
      changed |= true;
    }
  }
  return changed;
}

/// Return true if the scope of \p root, the stable source of a trivial load, is
/// still open when \p user runs. \p root is a 'store_borrow' or a read access.
///
/// A 'load_borrow' keeps its address valid and unmodified for as long as the
/// borrow is used, but a trivial load only copies the value. The copy may be
/// used long after the memory it came from is no longer accessible, so the
/// address can be forwarded only when the load and the call are close enough to
/// be sure of that: in the same block, with nothing in between that ends the
/// scope of the source.
static bool isRootScopeOpenBetween(SILInstruction *load, SILInstruction *user,
                                   SILValue root) {
  SILBasicBlock *block = load->getParent();
  if (user->getParent() != block)
    return false;
  for (auto iter = std::next(load->getIterator()); iter != block->end();
       ++iter) {
    if (&*iter == user)
      return true;
    if (auto *endAccess = dyn_cast<EndAccessInst>(&*iter)) {
      if (endAccess->getBeginAccess() == root)
        return false;
    } else if (auto *endBorrow = dyn_cast<EndBorrowInst>(&*iter)) {
      if (endBorrow->getOperand() == root)
        return false;
    }
  }
  // \p user does not follow \p load in this block.
  return false;
}

/// If \p argValue is a guaranteed load from an address that cannot change for as
/// long as the load is used, return that load.
///
/// SILGen loads the addressable buffer of an addressable parameter under opaque
/// values, because the callee's parameter is a by-value object at that point.
/// Passing the buffer's address back to the callee preserves the stable address
/// that addressable parameters promise. Forwarding an arbitrary address would
/// not be sound, since a plain load of mutable memory must not observe writes
/// that happen during the call, so only sources that are immutable for the
/// duration of their scope are recognized.
///
/// \p user is the call that takes \p argValue. Only full calls qualify, since
/// they are finished with their arguments when they return. A partial
/// application or a coroutine could keep using the address.
///
/// \p guaranteedIndirectArgs are the address arguments that replaced the
/// function's guaranteed object arguments.
static SingleValueInstruction *
getLoadFromStableAddress(SILValue argValue, SILInstruction *user,
                         ArrayRef<SILValue> guaranteedIndirectArgs) {
  if (!isa<ApplyInst>(user) && !isa<TryApplyInst>(user))
    return nullptr;

  // A move-only wrapped binding converts the loaded value back to its copyable
  // type before the call.
  if (auto *unwrap = dyn_cast<MoveOnlyWrapperToCopyableValueInst>(argValue)) {
    if (!unwrap->hasGuaranteedInitialKind())
      return nullptr;
    argValue = unwrap->getOperand();
  }
  SILValue addr;
  bool isTrivialLoad = false;
  if (auto *lbi = dyn_cast<LoadBorrowInst>(argValue)) {
    addr = lbi->getAddress();
  } else if (auto *li = dyn_cast<LoadInst>(argValue)) {
    if (li->getOwnershipQualifier() != LoadOwnershipQualifier::Trivial)
      return nullptr;
    addr = li->getOperand();
    isTrivialLoad = true;
  } else {
    return nullptr;
  }
  SILValue root = addr;
  while (true) {
    if (auto *mark = dyn_cast<MarkUnresolvedNonCopyableValueInst>(root)) {
      root = mark->getOperand();
    } else if (auto *wrapper = dyn_cast<MoveOnlyWrapperToCopyableAddrInst>(root)) {
      root = wrapper->getOperand();
    } else if (auto *wrapper =
                   dyn_cast<CopyableToMoveOnlyWrapperAddrInst>(root)) {
      // SILGen wraps the address of a loadable argument for a no-implicit-copy
      // parameter.
      root = wrapper->getOperand();
    } else {
      break;
    }
  }
  bool isStable = isa<StoreBorrowInst>(root);
  if (auto *access = dyn_cast<BeginAccessInst>(root)) {
    isStable = access->getAccessKind() == SILAccessKind::Read;
  }
  // A guaranteed indirect argument is immutable and outlives the call. This is
  // the address that value_to_address of a loadable argument resolves to.
  if (isa<SILFunctionArgument>(root))
    isStable = llvm::is_contained(guaranteedIndirectArgs, root);
  if (!isStable)
    return nullptr;
  auto *load = cast<SingleValueInstruction>(argValue);
  if (isTrivialLoad && !isRootScopeOpenBetween(load, user, root))
    return nullptr;
  return load;
}

/// Return \p addr as the address of an argument of object type \p argTy, or an
/// invalid value if the types are not related by a move-only wrapper.
static SILValue getAddressForArgument(SILValue addr, SILType argTy,
                                      SILBuilder &builder, SILLocation loc) {
  SILType addrTy = argTy.getAddressType();
  if (addr->getType() == addrTy)
    return addr;
  if (addr->getType().isMoveOnlyWrapped() &&
      addr->getType().removingMoveOnlyWrapper() == addrTy) {
    return builder.createMoveOnlyWrapperToCopyableAddr(loc, addr);
  }
  return SILValue();
}

/// A lifetime dependence on a value that was loaded from \p addr is a
/// dependence on that address, as it is when the address itself is passed.
/// LifetimeDependenceInsertion runs before this pass and takes the call
/// argument as the base.
static void redirectDependenceBases(SILValue value, SILValue addr) {
  SmallVector<Operand *, 2> uses(value->getUses());
  for (Operand *use : uses) {
    if (auto *mdi = dyn_cast<MarkDependenceInst>(use->getUser())) {
      if (mdi->getBase() == value)
        mdi->setBase(addr);
    }
  }
}

/// Delete \p loadedValue, a load or a conversion of one that no longer feeds a
/// call, unless it still has uses other than its own end_borrows.
static void deleteDeadLoadedArgument(AddressLoweringState &pass,
                                     SILValue loadedValue) {
  auto *load = cast<SingleValueInstruction>(loadedValue);
  SmallVector<EndBorrowInst *, 2> endBorrows;
  for (Operand *use : load->getUses()) {
    auto *endBorrow = dyn_cast<EndBorrowInst>(use->getUser());
    if (!endBorrow)
      return;
    endBorrows.push_back(endBorrow);
  }
  for (auto *endBorrow : endBorrows) {
    pass.deleter.forceDelete(endBorrow);
  }
  pass.deleter.forceDelete(load);
}

/// Rewrite a formally indirect argument in place.
/// Update the operand to the incoming value's storage address.
/// After this, the SIL argument types no longer match SIL function conventions.
///
/// Temporary argument storage may be created for loadable values.
void CallArgRewriter::rewriteIndirectArgument(Operand *operand) {
  SILValue argValue = operand->get();

  if (argValue->getType().isAddressOnly(*pass.function)) {
    ValueStorage &storage = pass.valueStorageMap.getStorage(argValue);
    assert(storage.isRewritten && "arg source should be rewritten");
    operand->set(storage.storageAddress);
    // An on-stack closure now captures the argument's storage. Mark the closure
    // dependent on it, as ClosureLifetimeFixup does for address captures.
    auto *pai = dyn_cast<PartialApplyInst>(apply.getInstruction());
    if (pai && pai->isOnStack()) {
      SmallVector<Operand *, 4> closureUses(pai->getUses());
      auto *mdi = pass.getBuilder(std::next(pai->getIterator()))
                      .createMarkDependence(callLoc, pai,
                                            storage.storageAddress,
                                            MarkDependenceKind::NonEscaping);
      for (auto *use : closureUses)
        use->set(mdi);
    }
    return;
  }
  // A guaranteed argument that was loaded from a stable address, such as an
  // addressable parameter's buffer, is passed by that same address rather than
  // by a copy.
  if (!apply.getCaptureConvention(*operand).isOwnedConventionInCaller()) {
    if (auto *load = getLoadFromStableAddress(argValue, apply.getInstruction(),
                                              pass.guaranteedIndirectArgs)) {
      if (SILValue addr = getAddressForArgument(
              load->getOperand(0), argValue->getType(), argBuilder, callLoc)) {
        operand->set(addr);
        redirectDependenceBases(argValue, addr);
        redirectDependenceBases(load, addr);
        deleteDeadLoadedArgument(pass, argValue);
        if (argValue != SILValue(load))
          deleteDeadLoadedArgument(pass, load);
        return;
      }
    }
  }
  // Allocate temporary storage for a loadable operand.
  // The call location may be a VarDecl (e.g. a default-argument generator),
  // but this buffer is a compiler temporary, not that variable's storage.
  AllocStackInst *allocInst = argBuilder.createAllocStack(
      callLoc, argValue->getType(), {}, DoesNotHaveDynamicLifetime,
      IsNotLexical, IsNotFromVarDecl, DoesNotUseMoveableValueDebugInfo,
      /* skipVarDeclAssert = */ true);
  if (apply.getCaptureConvention(*operand).isOwnedConventionInCaller()) {
    argBuilder.createTrivialStoreOr(apply.getLoc(), argValue, allocInst,
                                    StoreOwnershipQualifier::Init);
    apply.insertAfterApplication([&](SILBuilder &callBuilder) {
      callBuilder.createDeallocStack(callLoc, allocInst);
    });
    operand->set(allocInst);
  } else {
    auto borrow = argBuilder.emitBeginBorrowOperation(callLoc, argValue);
    auto *store =
        argBuilder.emitStoreBorrowOperation(callLoc, borrow, allocInst);
    auto *storeBorrow = dyn_cast<StoreBorrowInst>(store);
    apply.insertAfterApplication([&](SILBuilder &callBuilder) {
      if (storeBorrow) {
        callBuilder.emitEndBorrowOperation(callLoc, storeBorrow);
      }
      if (borrow != argValue) {
        callBuilder.emitEndBorrowOperation(callLoc, borrow);
      }
      callBuilder.createDeallocStack(callLoc, allocInst);
    });
    if (storeBorrow) {
      operand->set(storeBorrow);
    } else {
      operand->set(allocInst);
    }
  }
}

//===----------------------------------------------------------------------===//
//                               ApplyRewriter
//
//                 Rewrite call sites with indirect results.
// ===---------------------------------------------------------------------===//

namespace {
/// Once any result needs to be rewritten, then the entire apply is
/// replaced. Creates new indirect result arguments for this function to
/// represent the caller's storage.
///
/// TODO: Multi-Result - this is complicated because calls are not properly
/// represented as multi-value instructions.
class ApplyRewriter {
  AddressLoweringState &pass;

  // This apply site mutates when the new apply instruction is generated.
  FullApplySite apply;
  SILLocation callLoc;

  // For building incoming arguments and materializing addresses.
  SILBuilder argBuilder;

  // For loading results.
  SILBuilder resultBuilder;

  SILFunctionConventions opaqueCalleeConv;
  SILFunctionConventions loweredCalleeConv;

public:
  ApplyRewriter(FullApplySite oldCall, AddressLoweringState &pass)
      : pass(pass), apply(oldCall), callLoc(oldCall.getLoc()),
        argBuilder(pass.getBuilder(oldCall.getInstruction()->getIterator())),
        resultBuilder(pass.getBuilder(getCallResultInsertionPoint())),
        opaqueCalleeConv(oldCall.getSubstCalleeConv()),
        loweredCalleeConv(getLoweredCallConv(oldCall)) {}

  void convertApplyWithIndirectResults();
  void convertBeginApplyWithOpaqueYield();
  void convertLoadableGuaranteedAddressApply();

protected:
  SILBasicBlock::iterator getCallResultInsertionPoint() {
    if (isa<ApplyInst>(apply) || isa<BeginApplyInst>(apply))
      return std::next(SILBasicBlock::iterator(apply.getInstruction()));

    auto *bb = cast<TryApplyInst>(apply)->getNormalBB();
    return bb->begin();
  }

  SILBasicBlock::iterator getErrorInsertionPoint() {
    switch (apply.getKind()) {
      case FullApplySiteKind::ApplyInst:
      case FullApplySiteKind::BeginApplyInst:
        llvm_unreachable("no error block exists for these instructions");

      case FullApplySiteKind::TryApplyInst:
        return cast<TryApplyInst>(apply)->getErrorBB()->begin();
    }
    llvm_unreachable("covered switch");
  }

  void makeIndirectArgs(MutableArrayRef<SILValue> newCallArgs);

  SILBasicBlock::iterator getResultInsertionPoint();

  /// Indicator for the kind of output value from apply instructions.
  enum class ApplyOutput {
    Result,  // A returned value
    Error    // A thrown error
  };

  SILValue materializeIndirectOutputAddress(ApplyOutput kind,
                                            SILValue oldResult, SILType argTy);

  void reloadGuaranteedAddressResult(SILValue oldResult, SILValue resultAddr);

  void createLoweredApply(ArrayRef<SILValue> newCallArgs);

  void rewriteApply(ArrayRef<SILValue> newCallArgs);

  void rewriteTryApply(ArrayRef<SILValue> newCallArgs);

  void replaceBlockArg(SILArgument *arg, SILType newType, SILValue repl);

  void replaceDirectResults(DestructureTupleInst *oldDestructure);
};
} // end anonymous namespace

/// Top-level entry: Allocate storage for formally indirect results at a call
/// site. Create a new apply instruction with indirect SIL arguments.  The
/// original apply instruction remains in place, unless it is a try_apply.
///
/// Input (T = address-only, L=Loadable):
///
///   %addr = alloc_stack $T                    // storage for %oldResult
///   ...
///   %oldResult = apply : $() -> @out T
///
/// Output:
///
///   %addr = alloc_stack $T                    // storage for %oldResult
///   ...
///   %newCall   = apply(%addr) : $() -> @out T // no uses
///   %oldResult = apply() : $() -> @out T      // original apply
///
/// Input:
///
///   %result = apply : $() -> @out L
///
/// Output:
///
///   %addr = alloc_stack $L                  // unmapped temp storage
///   %newCall = apply(%addr) : $() -> @out L // no uses
///   %oldCall = apply() : $() -> @out L      // original apply, no uses
///   %result = load %addr : $*L
///   dealloc_stack %addr
///
/// Input:
///
///   %addr0 = alloc_stack $T                 // storage for %result0
///   ...
///   %tuple = apply : $() -> (@out T, @out L, L)
///   (%r0, %r1, %r2) = destructure_tuple %tuple : $(T, T, T)
///
/// Output:
///
///   %addr0 = alloc_stack $T                 // storage for %r0
///   ...
///   %addr1   = alloc_stack                    // unmapped temp storage
///   %r2      = apply(%addr0, %addr1) : $() -> (@out T, @out L, L)
///   %oldCall = apply() : $() -> (@out T, @out L, L)
///   %r1      = load %addr1 : $*L
///   (%r0, %d1, %d2) = destructure_tuple %tuple : $(T, T, T)
///   // no uses of %d1, %d2
///
void ApplyRewriter::convertApplyWithIndirectResults() {
  // Gather information from the old apply before rewriting it and mutating
  // this->apply.

  // Avoid revisiting this apply.
  bool erased = pass.indirectApplies.erase(apply);
  assert((erased || loweredCalleeConv.hasGuaranteedAddressResult()) &&
         "all results should be rewritten at the same time");
  (void)erased;

  // List of new call arguments.
  SmallVector<SILValue, 8> newCallArgs(loweredCalleeConv.getNumSILArguments());

  // Materialize and map the address of each opaque indirect result, possibly
  // creating alloc_stacks.
  //
  // Create a load for each loadable indirect result.
  //
  // Populate newCallArgs.
  makeIndirectArgs(newCallArgs);

  // Record the original result destructure before deleting a try_apply.
  auto *destructure = getCallDestructure(apply);

  switch (apply.getKind()) {
  case FullApplySiteKind::ApplyInst: {
    // this->apply will be updated with the new apply instruction.
    rewriteApply(newCallArgs);
    break;
  }
  case FullApplySiteKind::TryApplyInst: {
    // this->apply will be updated with the new try_apply instruction.
    rewriteTryApply(newCallArgs);
    break;
  }
  case FullApplySiteKind::BeginApplyInst:
    // BeginApply does not need to be rewritten. It's argument list is not
    // polluted with indirect results.
    break;
  };

  // Replace all results of the original call that remain direct. ApplyRewriter
  // is only used when at least one result is indirect. So any direct results
  // require a destructure.
  if (destructure) {
    replaceDirectResults(destructure);
  }
}

// Populate \p newCallArgs with the new call instruction's SIL argument list.
// Materialize temporary storage for loadable indirect results.
//
// Input (T = address-only, L=Loadable):
//
//   %addr = alloc_stack $T                    // storage for %oldResult
//   ...
//   %oldResult = apply : $() -> @out T
//
// Output (newCallArgs = [%addr]):
//
// Input:
//
//   %result = apply : $() -> @out L
//
// Output (newCallArgs = [%addr]):
//
//   %addr = alloc_stack $L                    // unmapped temp storage
//   %oldCall = apply() : $() -> @out L        // no uses
//   %result = load %addr : $*L
//   dealloc_stack %addr
//
// Input:
//
//   %addr0 = alloc_stack $T                   // storage for %r0
//   ...
//   %tuple  = apply : $() -> (@out T, @out L, L)
//   (%r0, %r1, %r2) = destructure_tuple %tuple : $(T, L, L)
//
// Output (newCallArgs = [%addr0, %addr1]):
//
//   %addr0 = alloc_stack $T                   // storage for %r0
//   ...
//   %addr1 = alloc_stack                      // unmapped temp storage
//   %tuple = apply() : $() -> (@out T, @out L, L)
//   %r1    = load %addr1 : $*L
//   dealloc_stack %addr1
//   (%r0, %d1, %r2) = destructure_tuple %tuple : $(T, L, L)
//   // no uses of %d1
//
void ApplyRewriter::makeIndirectArgs(MutableArrayRef<SILValue> newCallArgs) {

  auto typeCtx = pass.function->getTypeExpansionContext();

  // The index of the next indirect result argument.
  unsigned newResultArgIdx =
      loweredCalleeConv.getSILArgIndexOfFirstIndirectResult();

  // The address for each direct call result that becomes indirect, in the
  // order of direct results.
  SmallVector<SILValue, 4> directResultAddrs;
  auto visitCallResult = [&](SILValue result, SILResultInfo resultInfo) {
    assert(!opaqueCalleeConv.isSILIndirect(resultInfo) &&
           "canonical call results are always direct");

    if (loweredCalleeConv.isSILIndirect(resultInfo)) {
      SILValue indirectResultAddr = materializeIndirectOutputAddress(
          ApplyOutput::Result,
          result, loweredCalleeConv.getSILType(resultInfo, typeCtx));
      directResultAddrs.push_back(indirectResultAddr);
    }
    return true;
  };
  visitCallResults(apply, visitCallResult);

  // Record the new indirect result call arguments, keeping the existing ones.
  // FIXME: Only pack results are indirect before address lowering. Drop this
  // once packs are opaque values.
  unsigned oldResultArgIdx =
      opaqueCalleeConv.getSILArgIndexOfFirstIndirectResult();
  auto directResultAddrIter = directResultAddrs.begin();
  for (SILResultInfo resultInfo : loweredCalleeConv.getIndirectSILResults()) {
    if (resultInfo.isPack()) {
      newCallArgs[newResultArgIdx++] = apply.getArgument(oldResultArgIdx++);
      continue;
    }
    assert(directResultAddrIter != directResultAddrs.end());
    newCallArgs[newResultArgIdx++] = *directResultAddrIter++;
  }

  // Handle a try_apply for @error_indirect, who in the opaque convention has
  // a direct error result, but needs an indirect error result when lowered.
  if (auto errResult = apply.getDirectErrorResult()) {
    if (auto errorInfo = loweredCalleeConv.getIndirectErrorResult()) {
      SILValue indirectErrorAddr = materializeIndirectOutputAddress(
          ApplyOutput::Error,
          errResult, loweredCalleeConv.getSILType(*errorInfo, typeCtx));
      // Record the new indirect call argument.
      newCallArgs[newResultArgIdx++] = indirectErrorAddr;
    }
  }

  // Append the existing call arguments to the SIL argument list. They were
  // already lowered to addresses by CallArgRewriter.
  assert(newResultArgIdx == loweredCalleeConv.getSILArgIndexOfFirstParam());
  unsigned origArgIdx = apply.getSubstCalleeConv().getSILArgIndexOfFirstParam();
  for (unsigned endIdx = newCallArgs.size(); newResultArgIdx < endIdx;
       ++newResultArgIdx, ++origArgIdx) {
    newCallArgs[newResultArgIdx] = apply.getArgument(origArgIdx);
  }
}

SILBasicBlock::iterator ApplyRewriter::getResultInsertionPoint() {
  switch (apply.getKind()) {
  case FullApplySiteKind::ApplyInst: {
    return std::next(apply.getInstruction()->getIterator());
  }
  case FullApplySiteKind::TryApplyInst: {
    auto *tryApply = cast<TryApplyInst>(apply.getInstruction());
    return tryApply->getNormalBB()->begin();
  }
  case FullApplySiteKind::BeginApplyInst: {
    llvm_unreachable("coroutines don't have indirect results");
  }
  }
  llvm_unreachable("covered switch");
}

/// Return the storage address for the indirect output corresponding to the
/// \p oldResult. Allocate temporary argument storage for an
/// indirect output that isn't mapped to storage because it is either loadable
/// or unused.
///
/// \p oldResult is invalid for an unused result.
///
/// \param kind is the kind of output we're materializing an address for.
SILValue ApplyRewriter::materializeIndirectOutputAddress(ApplyOutput kind,
                                                         SILValue oldResult,
                                                         SILType argTy) {
  if (oldResult && oldResult->getType().isAddressOnly(*pass.function)) {
    // Results that project into their uses have not yet been materialized.
    AddressMaterialization addrMat(pass, oldResult, argBuilder);
    addrMat.materializeAddress(oldResult);

    auto &storage = pass.valueStorageMap.getStorage(oldResult);
    storage.markRewritten();
    return storage.storageAddress;
  }
  // Allocate temporary call-site storage for an unused or loadable result.
  // The call location may be a VarDecl (e.g. a default-argument generator),
  // but this buffer is a compiler temporary, not that variable's storage.
  auto *allocInst = argBuilder.createAllocStack(
      callLoc, argTy, {}, DoesNotHaveDynamicLifetime, IsNotLexical,
      IsNotFromVarDecl, DoesNotUseMoveableValueDebugInfo,
      /* skipVarDeclAssert = */ true);

  // Instead of using resultBuilder, insert dealloc immediately after the call
  // for stack discipline across loadable indirect results.
  apply.insertAfterApplication([&](SILBuilder &callBuilder) {
    callBuilder.createDeallocStack(callLoc, allocInst);
  });

  if (oldResult && !oldResult->use_empty()) {
    // Insert reloads immediately after the call. Get the reload insertion
    // point after emitting dealloc to ensure the reload happens first.
    auto insertionPt = kind == ApplyOutput::Result
                           ? getResultInsertionPoint()
                           : getErrorInsertionPoint();
    auto reloadBuilder = pass.getBuilder(insertionPt);

    // This is a formally indirect argument, but is loadable.
    auto *loadInst = reloadBuilder.createTrivialLoadOr(
        callLoc, allocInst, LoadOwnershipQualifier::Take);
    oldResult->replaceAllUsesWith(loadInst);
  }
  return SILValue(allocInst);
}

/// Replace the apply with one that passes \p newCallArgs and returns its
/// results in lowered form. Updates `this->apply` to the new instruction; the
/// old one remains in place.
void ApplyRewriter::createLoweredApply(ArrayRef<SILValue> newCallArgs) {
  auto *oldCall = cast<ApplyInst>(apply.getInstruction());

  // Address lowering may change the rewritten apply's argument count
  // when opaque-value lowering inserts or merges operands. Forward the
  // original per-argument SILLocations only when the count is preserved;
  // otherwise pass nullopt and the new apply has no per-argument storage.
  // (The SILBuilder factory asserts on size mismatch by design — that's
  // why this guard is at the call site rather than inside the factory.)
  std::optional<ArrayRef<SILLocation>> argLocs =
      ApplySite(oldCall).getArgumentLocs();
  if (argLocs && argLocs->size() != newCallArgs.size())
    argLocs = std::nullopt;

  auto *newCall = argBuilder.createApply(
      callLoc, apply.getCallee(), apply.getSubstitutionMap(), newCallArgs,
      oldCall->getApplyOptions(), oldCall->getSpecializationInfo(),
      /*isolationCrossing=*/std::nullopt, argLocs);

  this->apply = FullApplySite(newCall);
}

void ApplyRewriter::rewriteApply(ArrayRef<SILValue> newCallArgs) {
  // A borrow accessor's @guaranteed_address result changes to returning a
  // single direct address after lowering. We capture the old result value
  // so that uses of it are redirected to that returned address.
  SILValue guaranteedResult;
  if (loweredCalleeConv.hasGuaranteedAddressResult()) {
    guaranteedResult = apply.getResult();
  }

  createLoweredApply(newCallArgs);

  // No need to delete this apply. It either has a single address-only result
  // and will be deleted at the end of the pass. Or it has multiple results and
  // will be deleted with its destructure_tuple.

  // Redirect uses of the old @guaranteed_address result so it uses the
  // address returned by the apply after lowering.
  if (guaranteedResult) {
    SILValue newResult = apply.getResult();
    pass.valueStorageMap.setStorageAddress(guaranteedResult, newResult);
    pass.valueStorageMap.getStorage(guaranteedResult).markRewritten();
  }
}

/// Emit end_borrows for an incomplete BorrowedValue with only nonlifetime
/// ending uses.
static void emitEndBorrows(SILValue value, AddressLoweringState &pass);

/// Emit end_borrows at the lifetime ends of the guaranteed value which
/// encloses \p enclosingValue.
static void
emitEndBorrowsAtEnclosingGuaranteedBoundary(SILValue lifetimeToEnd,
                                            SILValue enclosingValue,
                                            AddressLoweringState &pass);

/// Top-level entry: Replace an apply of a loadable @guaranteed_address result
/// with an apply that returns the address, and reload the result from it. The
/// original apply remains in place, with no uses.
///
/// Input (L = Loadable):
///
///   %result = apply : $() -> @guaranteed_address L  // %result is an object
///
/// Output:
///
///   %addr    = apply() : $() -> @guaranteed_address L  // %addr is an address
///   %result  = <load, copy or borrow of %addr>
///   %oldCall = apply() : $() -> @guaranteed_address L  // original, no uses
///
/// The call has no other results, so there is no indirect result to allocate
/// storage for.
void ApplyRewriter::convertLoadableGuaranteedAddressApply() {
  SILValue oldResult = apply.getResult();

  // The arguments were already lowered to addresses by CallArgRewriter.
  SmallVector<SILValue, 8> newCallArgs;
  for (SILValue arg : apply.getArguments())
    newCallArgs.push_back(arg);

  createLoweredApply(newCallArgs);

  reloadGuaranteedAddressResult(oldResult, apply.getResult());
}

/// Reload the loadable value that \p resultAddr, the address returned by the
/// lowered call, points at and redirect the uses of \p oldResult to it.
///
/// The reload goes immediately after the call, ahead of the teardown of any
/// temporary that was materialized for an argument: the returned address may
/// point into one. Subscripting an InlineArray held in a register does exactly
/// that -- self is materialized into a store_borrow temporary whose
/// dealloc_stack follows the call, and the element address points into it.
///
/// So a non-trivial value cannot be borrowed in place; it has to be copied out
/// of the address while that address is still valid. Uses that expect the
/// guaranteed ownership of the original result get a borrow of the copy.
void ApplyRewriter::reloadGuaranteedAddressResult(SILValue oldResult,
                                                  SILValue resultAddr) {
  // SILGen ends the borrow scope of a non-trivial result with an end_borrow
  // right after its uses. The reloaded value gets its own scope ends below, at
  // the boundary of the uses it is rewritten for, so drop the old ones. Left in
  // place they would move onto the new borrow, which would then be ended
  // twice, and they would also hide a lone copy behind a second use.
  SmallVector<EndBorrowInst *, 2> oldScopeEnds;
  for (auto *use : oldResult->getUses()) {
    if (auto *endBorrow = dyn_cast<EndBorrowInst>(use->getUser()))
      oldScopeEnds.push_back(endBorrow);
  }
  for (auto *endBorrow : oldScopeEnds)
    pass.deleter.forceDelete(endBorrow);

  if (oldResult->use_empty())
    return;

  auto reloadBuilder = pass.getBuilder(getResultInsertionPoint());

  if (oldResult->getType().isTrivial(*pass.function)) {
    auto *load = reloadBuilder.createLoad(callLoc, resultAddr,
                                          LoadOwnershipQualifier::Trivial);
    oldResult->replaceAllUsesWith(load);
    return;
  }

  // A lone copy of the result is served by loading that copy directly.
  if (auto *use = oldResult->getSingleUse()) {
    if (auto *copy = dyn_cast<CopyValueInst>(use->getUser())) {
      auto *load = reloadBuilder.createLoad(copy->getLoc(), resultAddr,
                                            LoadOwnershipQualifier::Copy);
      copy->replaceAllUsesWith(load);
      pass.deleter.forceDelete(copy);
      return;
    }
  }

  // Otherwise the uses expect a guaranteed value. Borrow the copy for as long
  // as they need it, then destroy it.
  auto *load = reloadBuilder.createLoad(callLoc, resultAddr,
                                        LoadOwnershipQualifier::Copy);
  auto *borrow = reloadBuilder.createBeginBorrow(callLoc, load);
  oldResult->replaceAllUsesWith(borrow);

  emitEndBorrows(borrow, pass);

  SmallVector<EndBorrowInst *, 4> scopeEnds;
  for (auto *use : borrow->getUses()) {
    if (auto *endBorrow = dyn_cast<EndBorrowInst>(use->getUser()))
      scopeEnds.push_back(endBorrow);
  }
  for (auto *endBorrow : scopeEnds) {
    pass.getBuilder(std::next(endBorrow->getIterator()))
        .createDestroyValue(pass.genLoc(), load);
  }
}

void ApplyRewriter::convertBeginApplyWithOpaqueYield() {
  // Avoid revisiting this apply.
  bool erased = pass.indirectApplies.erase(apply);
  assert(erased && "all begin_applies should be rewritten at the same time");
  (void)erased;

  auto *origCall = cast<BeginApplyInst>(apply.getInstruction());
  SmallVector<SILValue, 4> opValues;

  for (auto &oper : origCall->getArgumentOperands()) {
    opValues.push_back(oper.get());
  }

  // begin_apply yield-rewrite is a strict argument-preserving rewrite: we
  // copy every operand through unchanged and only the result conventions
  // change. The original per-argument SILLocations remain positionally
  // valid 1:1 with `opValues`; just pass them through.

  // Recreate the begin_apply so that the instruction results have the right
  // ownership kind as per the lowered addresses convention.
  auto *newCall = argBuilder.createBeginApply(
      callLoc, apply.getCallee(), apply.getSubstitutionMap(), opValues,
      origCall->getApplyOptions(), origCall->getSpecializationInfo(),
      /*isolationCrossing=*/std::nullopt,
      ApplySite(origCall).getArgumentLocs());
  this->apply = FullApplySite(newCall);

  // Replace uses of orig begin_apply with the new begin_apply
  auto oldResults = origCall->getAllResultsBuffer();
  auto newResults = newCall->getAllResultsBuffer();
  assert(oldResults.size() == newResults.size());
  for (auto i : indices(oldResults)) {
    auto &oldResult = oldResults[i];
    auto &newResult = newResults[i];
    if (oldResult.getType().isObject() && newResult.getType().isObject()) {
      // Handle direct conventions.
      oldResult.replaceAllUsesWith(&newResult);
      continue;
    }
    if (oldResult.getType().isAddress()) {
      // Handle inout convention.
      assert(newResult.getType().isAddress());
      oldResult.replaceAllUsesWith(&newResult);
      continue;
    }
    if (oldResult.getType().isAddressOnly(*pass.function)) {
      auto info = newCall->getSubstCalleeConv().getYieldInfoForOperandIndex(i);
      assert(info.isFormalIndirect());
      if (info.isConsumedInCaller()) {
        // Because it is legal to have uses of an owned value produced by a
        // begin_apply after a coroutine's range, AddressLowering must move the
        // value into local storage so that such out-of-coroutine-range uses can
        // be rewritten in terms of that address (instead of being rewritten in
        // terms of the yielded owned storage which is no longer valid beyond
        // the coroutine's range).
        auto &storage = pass.valueStorageMap.getStorage(&oldResult);
        AddressMaterialization addrMat(pass, &oldResult, argBuilder);
        auto destAddr = addrMat.materializeAddress(&oldResult);
        storage.storageAddress = destAddr;
        storage.markRewritten();
        resultBuilder.createCopyAddr(
            callLoc, &newResult, destAddr,
            info.isConsumedInCaller() ? IsTake : IsNotTake, IsInitialization);
      } else {
        // [in_guaranteed_begin_apply_results] Because OSSA ensures that all
        // uses of a guaranteed value produced by a begin_apply are used within
        // the coroutine's range, AddressLowering will not introduce uses of
        // invalid memory by rewriting the uses of a yielded guaranteed opaque
        // value as uses of yielded guaranteed storage.  However, it must
        // allocate storage for copies of [projections of] such values.
        pass.valueStorageMap.setStorageAddress(&oldResult, &newResult);
        pass.valueStorageMap.getStorage(&oldResult).markRewritten();
      }
      continue;
    }
    assert(oldResult.getType().isObject());
    assert(newResult.getType().isAddress());
    if (oldResult.getOwnershipKind() == OwnershipKind::Guaranteed) {
      SILValue load =
          resultBuilder.emitLoadBorrowOperation(callLoc, &newResult);
      oldResult.replaceAllUsesWith(load);
      for (auto *use : origCall->getEndApplyUses()) {
        pass.getBuilder(use->getUser()->getIterator())
            .createEndBorrow(pass.genLoc(), load);
      }
    } else {
      auto *load = resultBuilder.createTrivialLoadOr(
          callLoc, &newResult, LoadOwnershipQualifier::Take);
      oldResult.replaceAllUsesWith(load);
    }
  }
}

/// Utility to replace all uses of a block's argument with a SILValue,
/// preserving the argument by creating a fresh, unused argument of the given
/// type.
///
/// \param arg the block argument to be replaced
/// \param newType the type of the fresh block argument to be created
/// \param repl the value to replace uses of the old argument with
void ApplyRewriter::replaceBlockArg(SILArgument *arg, SILType newType,
                                    SILValue repl) {
  const unsigned idx = arg->getIndex();
  auto ownership = newType.isTrivial(*pass.function) ? OwnershipKind::None
                                                     : OwnershipKind::Owned;
  arg->replaceAllUsesWith(repl);
  arg->getParent()->replacePhiArgument(idx, newType, ownership, arg->getDecl());
}

// Replace \p tryApply with a new try_apply using \p newCallArgs.
//
// If the old result was a single opaque value, then create and return a
// fake load that takes its place in the storage map. Otherwise, return an
// invalid SILValue.
//
// Update this->apply with the new call instruction.
//
// Input (T = address-only, L=Loadable):
//
//   %addr = alloc_stack $T                    // storage for %oldResult
//   ...
//   try_apply : $() -> @out T
//  bbNormal(%oldResult : $T):
//
// Output (return %oldResult - ApplyRewriter final)):
//
//   %addr = alloc_stack $T                    // storage for %oldResult
//   ...
//   try_apply(%addr) : $() -> @out T
//  bbNormal(%newResult : $()):
//   %oldResult = load undef
//
// Input:
//
//   %addr = alloc_stack $L                    // unmapped temp storage
//   try_apply() : $() -> @out L
//  bbNormal(%oldResult : $L):                 // no uses
//   %result = load %addr : $*L
//   dealloc_stack %addr
//
// Output (return invalid - ApplyRewriter final):
//
//   %addr = alloc_stack $L                    // unmapped temp storage
//   try_apply(%addr) : $() -> @out L
//  bbNormal(%oldResult : $()):                 // no uses
//   %result = load %addr : $*L
//   dealloc_stack %addr
//
// Input:
//
//   %addr0 = alloc_stack $T                   // storage for %result0
//   ...
//   %addr1 = alloc_stack                      // unmapped temp storage
//   try_apply() : $() -> (@out T, @out L, L)
//  bbNormal(%tuple : $(T, L, L)):
//   %r1 = load %addr1 : $*L
//   dealloc_stack %addr1
//   (%r0, %d1, %r2) = destructure_tuple %tuple : $(T, T, T)
//   // no uses of %d1
//
// Output (return invalid):
//
//   %addr0 = alloc_stack $T                   // storage for %result0
//   ...
//   %addr1 = alloc_stack                      // unmapped temp storage
//   try_apply(%addr0, %addr1) : $() -> (@out T, @out L, L)
//  bbNormal(%newResult : $L):                 // no uses yet
//   %r1 = load %addr1 : $*L
//   dealloc_stack %addr1
//   (%r0, %d1, %r2) = destructure_tuple undef : $(T, T, T)
//   // no uses of %d1
//
void ApplyRewriter::rewriteTryApply(ArrayRef<SILValue> newCallArgs) {
  // Util to rewrite the argument to one of the successor blocks of a try_apply.
  auto rewriteTryApplySuccBlockArg = [&](SILArgument *arg, SILType newArgTy,
                                         SILBuilder &builder) {
    assert(arg);
    assert(arg->getIndex() == 0);

    // Handle a single opaque result value.
    if (pass.valueStorageMap.contains(arg)) {
      // Storage was materialized by materializeIndirectOutputAddress.
      auto &origStorage = pass.valueStorageMap.getStorage(arg);
      assert(origStorage.isRewritten);
      (void)origStorage;

      // Rewriting try_apply with a new function type requires erasing the opaque
      // block argument.  Create a dummy load-copy until all uses have been
      // rewritten.
      LoadInst *loadArg = builder.createLoad(
          callLoc, origStorage.storageAddress, LoadOwnershipQualifier::Copy);

      pass.valueStorageMap.replaceValue(arg, loadArg);
      replaceBlockArg(arg, newArgTy, loadArg);
      return;
    }
    // Loadable results were loaded by materializeIndirectOutputAddress.
    // Temporarily redirect all uses to Undef. They will be fixed in
    // replaceDirectResults().
    auto undefVal =
        SILUndef::get(pass.function, arg->getType().getAddressType());
    replaceBlockArg(arg, newArgTy, undefVal);
  };

  auto *tryApply = cast<TryApplyInst>(apply.getInstruction());

  // Same shape as rewriteApply above: forward per-argument SILLocations
  // only when the rewritten try_apply has the same argument count as the
  // original; otherwise pass nullopt and the new try_apply has no
  // per-argument storage. The SILBuilder factory asserts on size mismatch
  // by design, so the guard has to live here.
  std::optional<ArrayRef<SILLocation>> argLocs =
      ApplySite(tryApply).getArgumentLocs();
  if (argLocs && argLocs->size() != newCallArgs.size())
    argLocs = std::nullopt;

  auto *newCallInst = argBuilder.createTryApply(
      callLoc, apply.getCallee(), apply.getSubstitutionMap(), newCallArgs,
      tryApply->getNormalBB(), tryApply->getErrorBB(),
      tryApply->getApplyOptions(), tryApply->getSpecializationInfo(),
      /*isolationCrossing=*/std::nullopt,
      /*normalCount=*/ProfileCounter(),
      /*errorCount=*/ProfileCounter(), argLocs);

  // Immediately delete the old try_apply (old applies hang around until
  // dead code removal because they directly define values).
  pass.deleter.forceDelete(tryApply);
  this->apply = FullApplySite(newCallInst);

  auto typeCtx = pass.function->getTypeExpansionContext();
  auto &astCtx = pass.getModule()->getASTContext();
  auto calleeFnTy = apply.getSubstCalleeType();
  SILArgument *resultArg = nullptr, *errorArg = nullptr;

  if (calleeFnTy->hasIndirectFormalResults()) {
    resultArg = cast<SILArgument>(apply.getResult());
    SILType resultTy = loweredCalleeConv.getSILResultType(typeCtx);
    rewriteTryApplySuccBlockArg(resultArg, resultTy, resultBuilder);
  }

  if (calleeFnTy->hasIndirectErrorResult()) {
    errorArg = cast<SILArgument>(apply.getDirectErrorResult());
    auto *errBB = errorArg->getParentBlock();
    SILBuilder errorBuilder = pass.getBuilder(getErrorInsertionPoint());

    // A made-up type, since we're going to delete the argument.
    auto dummyTy = SILType::getEmptyTupleType(astCtx);
    rewriteTryApplySuccBlockArg(errorArg, dummyTy, errorBuilder);

    // We must delete the error block's argument for an @error_indirect
    assert(errBB->getNumArguments() == 1);
    errBB->eraseArgument(0);
  }

  assert((resultArg || errorArg) && "should have rewritten something?");
}

// Replace all formally direct results by rewriting the destructure_tuple.
//
// Input:
//
//   %addr0 = alloc_stack $T                   // storage for %r0
//   ...
//   %addr1 = alloc_stack                      // unmapped temp storage
//   %newPseudoResult = apply(%addr0, %addr1) : $() -> (@out T, @out L, L)
//   %tuple = apply() : $() -> (@out T, @out L, L)
//   %r1 = load %addr1 : $*L
//   dealloc_stack %addr1
//   (%r0, %d1, %r2) = destructure_tuple %tuple : $(T, T, T)
//   // no uses of %d1
//
// Output:
//
//   %addr0 = alloc_stack $T                   // storage for %r0
//   ...
//   %addr1 = alloc_stack                      // unmapped temp storage
//   %r2 = apply(%addr0, %addr1) : $() -> (@out T, @out L, L)
//   %tuple = apply() : $() -> (@out T, @out L, L)
//   %r1  = load %addr1 : $*L
//   dealloc_stack %addr1
//   (%r0, %d1, %d2) = destructure_tuple %tuple : $(T, T, T)
//   // no uses of %d1, %d2
//
void ApplyRewriter::replaceDirectResults(DestructureTupleInst *oldDestructure) {
  SILValue newPseudoResult = apply.getResult();

  DestructureTupleInst *newDestructure = nullptr;
  if (loweredCalleeConv.getNumDirectSILResults() > 1) {
    newDestructure =
        resultBuilder.createDestructureTuple(callLoc, newPseudoResult);
  }
  unsigned newDirectResultIdx = 0;

  auto visitOldCallResult = [&](SILValue result, SILResultInfo resultInfo) {
    assert(!opaqueCalleeConv.isSILIndirect(resultInfo) &&
           "canonical call results are always direct");

    if (loweredCalleeConv.isSILIndirect(resultInfo)) {
      if (result->getType().isAddressOnly(*pass.function)) {
        // Mark the extract as rewritten now so we don't attempt to convert the
        // call again.
        pass.valueStorageMap.getStorage(result).markRewritten();
        return true;
      }
      // This loadable indirect use should already be redirected to a load from
      // the argument storage and marked dead.
      assert(result->use_empty());
      return true;
    }
    auto newResult = newDestructure
                         ? newDestructure->getResult(newDirectResultIdx)
                         : newPseudoResult;
    ++newDirectResultIdx;
    result->replaceAllUsesWith(newResult);
    return true;
  };
  visitCallMultiResults(oldDestructure, opaqueCalleeConv, visitOldCallResult);
  assert(newDirectResultIdx == loweredCalleeConv.getNumDirectSILResults());

  // If the oldDestructure produces any address-only results, then it will still
  // have uses, those results are mapped to storage, and the destructure will be
  // force-deleted later during deleteRewrittenInstructions. But if there are no
  // address-only results, then all of the old destructure's uses will already
  // be replaced. It must be force deleted now to avoid deleting it later as
  // regular dead code and emitting a bad lifetime fixup for its owned operand.
  if (isInstructionTriviallyDead(oldDestructure)) {
    pass.deleter.forceDelete(oldDestructure);
  }
}

//===----------------------------------------------------------------------===//
//                               CheckedCastBrRewriter
//
//    Utilities for rewriting checked_cast_br with opaque source/target type
// ===---------------------------------------------------------------------===//
class CheckedCastBrRewriter {
  CheckedCastBranchInst *ccb;
  AddressLoweringState &pass;
  SILLocation castLoc;
  SILFunction *func;
  SILBasicBlock *successBB;
  SILBasicBlock *failureBB;
  SILArgument *origSuccessVal;
  SILArgument *origFailureVal;
  SILBuilder termBuilder;
  SILBuilder successBuilder;
  SILBuilder failureBuilder;

public:
  CheckedCastBrRewriter(CheckedCastBranchInst *ccb, AddressLoweringState &pass)
      : ccb(ccb), pass(pass), castLoc(ccb->getLoc()), func(ccb->getFunction()),
        successBB(ccb->getSuccessBB()), failureBB(ccb->getFailureBB()),
        origSuccessVal(successBB->getArgument(0)),
        origFailureVal(failureBB->getArgument(0)),
        termBuilder(pass.getTermBuilder(ccb)),
        successBuilder(pass.getBuilder(successBB->begin())),
        failureBuilder(pass.getBuilder(failureBB->begin())) {}

  /// Rewrite checked_cast_br with opaque source/target operands to
  /// checked_cast_addr_br
  void rewrite() {
    auto srcAddr =
        getAddressForCastEntity(ccb->getOperand(), /* needsInit */ true);
    auto destAddr =
        getAddressForCastEntity(origSuccessVal, /* needsInit */ false);

    // getReusedStorageOperand() ensured we do not allocate a separate address
    // for failure block arg. Set the storage address of the failure block arg
    // to be source address here.
    if (origFailureVal->getType().isAddressOnly(*func)) {
      pass.valueStorageMap.setStorageAddress(origFailureVal, srcAddr);
    }

    termBuilder.createCheckedCastAddrBranch(
        castLoc, ccb->getCheckedCastOptions(),
        CastConsumptionKind::TakeOnSuccess, srcAddr,
        ccb->getSourceFormalType(), destAddr, ccb->getTargetFormalType(),
        successBB, failureBB, ccb->getTrueBBCount(), ccb->getFalseBBCount());

    replaceBlockArg(origSuccessVal, destAddr);
    replaceBlockArg(origFailureVal, srcAddr);

    pass.deleter.forceDelete(ccb);
  }

private:
  /// Return the storageAddress if \p value is opaque, otherwise create and
  /// return a stack temporary.
  SILValue getAddressForCastEntity(SILValue value, bool needsInit) {
    if (value->getType().isAddressOnly(*func)) {
      auto builder = pass.getBuilder(ccb->getIterator());
      AddressMaterialization addrMat(pass, value, builder);
      return addrMat.materializeAddress(value);
    }

    // Create a stack temporary for a loadable value
    auto *addr = termBuilder.createAllocStack(castLoc, value->getType());
    if (needsInit) {
      termBuilder.createStore(castLoc, value, addr,
                              value->getType().isTrivial(*func)
                                  ? StoreOwnershipQualifier::Trivial
                                  : StoreOwnershipQualifier::Init);
    }
    successBuilder.createDeallocStack(castLoc, addr);
    failureBuilder.createDeallocStack(castLoc, addr);
    return addr;
  }

  void replaceBlockArg(SILArgument *blockArg, SILValue addr) {
    // Replace all uses of the opaque block arg with a load from its
    // storage address.
    auto load =
        pass.getBuilder(blockArg->getParent()->begin())
            .createTrivialLoadOr(castLoc, addr, LoadOwnershipQualifier::Take);
    blockArg->replaceAllUsesWith(load);

    blockArg->getParent()->eraseArgument(blockArg->getIndex());

    if (blockArg->getType().isAddressOnly(*func)) {
      // In case of opaque block arg, replace the block arg with the dummy load
      // in the valueStorageMap. DefRewriter::visitLoadInst will then rewrite
      // the dummy load to copy_addr.
      pass.valueStorageMap.replaceValue(blockArg, load);
    }
  }
};

//===----------------------------------------------------------------------===//
//                 unconditional_checked_cast rewriting
//
//      Rewrites an unconditional_checked_cast to an address instruction.
//===----------------------------------------------------------------------===//

static UnconditionalCheckedCastAddrInst *rewriteUnconditionalCheckedCastInst(
    UnconditionalCheckedCastInst *uncondCheckedCast,
    AddressLoweringState &pass) {
  auto srcVal = uncondCheckedCast->getOperand();
  auto destVal = SILValue(uncondCheckedCast);
  auto srcType = srcVal->getType();
  auto destType = destVal->getType();
  // There are four cases to handle:
  // - source address-only, target address-only
  // - source address-only, target loadable
  // - source loadable,     target address-only
  // - source loadable,     target loadable
  auto srcAddrOnly = srcType.isAddressOnly(*pass.function);
  auto destAddrOnly = destType.isAddressOnly(*pass.function);
  SILValue srcAddr;

  auto loc = uncondCheckedCast->getLoc();

  auto builder = pass.getBuilder(uncondCheckedCast->getIterator());
  if (srcAddrOnly) {
    srcAddr = pass.valueStorageMap.getStorage(srcVal).storageAddress;
  } else {
    srcAddr = builder.createAllocStack(loc, srcType);
    builder.createStore(loc, srcVal, srcAddr,
                        srcType.isTrivial(*pass.function)
                            ? StoreOwnershipQualifier::Trivial
                            : StoreOwnershipQualifier::Init);
  }
  assert(srcAddr);
  SILValue destAddr;
  if (destAddrOnly) {
    AddressMaterialization addrMat(pass, destVal, builder);
    destAddr = addrMat.materializeAddress(destVal);
  } else {
    destAddr = builder.createAllocStack(loc, destType);
  }
  assert(destAddr);
  auto *uccai = builder.createUnconditionalCheckedCastAddr(
      uncondCheckedCast->getLoc(), uncondCheckedCast->getCheckedCastOptions(),
      srcAddr, uncondCheckedCast->getSourceFormalType(), destAddr,
      uncondCheckedCast->getTargetFormalType());
  auto afterBuilder =
      pass.getBuilder(uncondCheckedCast->getNextInstruction()->getIterator());
  if (srcAddrOnly) {
    // No cleanup to do.
  } else {
    afterBuilder.createDeallocStack(loc, srcAddr);
  }
  if (destAddrOnly) {
    // No cleanup to do.
  } else {
    auto *load = afterBuilder.createLoad(loc, destAddr,
                                         destType.isTrivial(*pass.function)
                                             ? LoadOwnershipQualifier::Trivial
                                             : LoadOwnershipQualifier::Take);
    destVal->replaceAllUsesWith(load);
    afterBuilder.createDeallocStack(loc, destAddr);
  }
  if (!srcAddrOnly && !destAddrOnly) {
    pass.deleter.forceDelete(uncondCheckedCast);
  }
  return uccai;
}

//===----------------------------------------------------------------------===//
//                               ReturnRewriter
//
//             Rewrite return instructions for indirect results.
//===----------------------------------------------------------------------===//

class ReturnRewriter {
  AddressLoweringState &pass;
  SILFunctionConventions opaqueFnConv;

public:
  ReturnRewriter(AddressLoweringState &pass)
      : pass(pass), opaqueFnConv(pass.function->getConventions()) {}

  void rewriteReturns();
  void rewriteThrows();

protected:
  void rewriteReturn(ReturnInst *returnInst);
  void rewriteReturnBorrow(ReturnBorrowInst *returnBorrowInst);
  void rewriteThrow(ThrowInst *throwInst);

  void rewriteElement(SILValue oldResult, SILArgument *newResultArg,
                      SILBuilder &returnBuilder);
};

void ReturnRewriter::rewriteReturns() {
  for (SILInstruction *termInst : pass.exitingInsts) {
    if (auto *returnInst = dyn_cast<ReturnInst>(termInst))
      rewriteReturn(returnInst);
    else if (auto *returnBorrowInst = dyn_cast<ReturnBorrowInst>(termInst))
      rewriteReturnBorrow(returnBorrowInst);
    else
      assert(isa<ThrowInst>(termInst));
  }
}

void ReturnRewriter::rewriteThrows() {
  for (SILInstruction *termInst : pass.exitingInsts) {
    if (auto *throwInst = dyn_cast<ThrowInst>(termInst))
      rewriteThrow(throwInst);
    else
      assert(isa<ReturnInst>(termInst));
  }
}

// Find the point just before allocated storage has been deallocated,
// immediately prior to this instruction.
static SILBasicBlock::iterator beforeStorageDeallocs(SILInstruction *inst) {
  auto insertPt = SILBasicBlock::iterator(inst);
  for (auto bbStart = inst->getParent()->begin(); insertPt != bbStart;
       --insertPt) {
    if (!isa<DeallocStackInst>(*std::prev(insertPt)))
      break;
  }
  return insertPt;
}

void ReturnRewriter::rewriteThrow(ThrowInst *throwInst) {
  auto idx = pass.loweredFnConv.getArgumentIndexOfIndirectErrorResult();
  SILArgument *errorResultAddr = pass.function->getArgument(idx.value());

  // Copy the error into the indirect error result argument.
  auto elementBuilder = pass.getBuilder(beforeStorageDeallocs(throwInst));
  rewriteElement(throwInst->getOperand(), errorResultAddr, elementBuilder);

  // A throw_addr replaces the direct throw.
  auto throwBuilder = pass.getBuilder(throwInst->getIterator());
  throwBuilder.createThrowAddr(throwInst->getLoc());
  pass.deleter.forceDelete(throwInst);
}

// Find the address that a @guaranteed_address result's returned value was
// borrowed from. If the value is opaque, it has an entry in the value-storage
// map recording the address it was rewritten to. Otherwise (e.g. the loadable
// referent of an @_addressableForDependencies `Builtin.Borrow`, or a trivial
// referent), it was never entered into that map, so its address is simply the
// operand it was loaded from.
static SILValue getGuaranteedAddressResultAddress(SILValue oldResult,
                                                  AddressLoweringState &pass) {
  if (pass.valueStorageMap.contains(oldResult)) {
    ValueStorage &storage = pass.valueStorageMap.getStorage(oldResult);
    assert(storage.isRewritten);
    return storage.storageAddress;
  }
  if (auto *lbi = dyn_cast<LoadBorrowInst>(oldResult))
    return lbi->getAddress();
  return cast<LoadInst>(oldResult)->getOperand();
}

void ReturnRewriter::rewriteReturn(ReturnInst *returnInst) {
  auto &astCtx = pass.getModule()->getASTContext();
  auto typeCtx = pass.function->getTypeExpansionContext();

  auto returnBuilder = pass.getBuilder(beforeStorageDeallocs(returnInst));

  // Gather direct function results.
  unsigned numOldResults = opaqueFnConv.getNumDirectSILResults();
  // Every result is already indirect.
  // FIXME: Drop this, and the pack case below, once packs are opaque values.
  if (numOldResults == 0)
    return;
  SmallVector<SILValue, 8> oldResults;
  TupleInst *pseudoReturnVal = nullptr;
  if (numOldResults == 1)
    oldResults.push_back(returnInst->getOperand());
  else {
    pseudoReturnVal = cast<TupleInst>(returnInst->getOperand());
    oldResults.append(pseudoReturnVal->getElements().begin(),
                      pseudoReturnVal->getElements().end());
    assert(oldResults.size() == numOldResults);
  }

  SmallVector<SILValue, 8> newDirectResults;
  unsigned newResultArgIdx =
      pass.loweredFnConv.getSILArgIndexOfFirstIndirectResult();

  // Initialize the indirect result arguments and populate newDirectResults.
  auto oldResultIter = oldResults.begin();
  for (SILResultInfo resultInfo :
       pass.function->getLoweredFunctionType()->getResults()) {
    if (resultInfo.isPack()) {
      ++newResultArgIdx;
      continue;
    }
    SILValue oldResult = *oldResultIter++;
    if (!pass.loweredFnConv.isSILIndirect(resultInfo)) {
      // A @guaranteed_address's lowering directly returns an address.
      if (pass.loweredFnConv.isAddressResult(resultInfo) &&
          oldResult->getType().isObject()) {
        newDirectResults.push_back(
            getGuaranteedAddressResultAddress(oldResult, pass));
        continue;
      }
      newDirectResults.push_back(oldResult);
      continue;
    }
    SILArgument *newResultArg = pass.function->getArgument(newResultArgIdx);
    rewriteElement(oldResult, newResultArg, returnBuilder);
    ++newResultArgIdx;
  }
  assert(oldResultIter == oldResults.end());

  assert(newDirectResults.size() ==
         pass.loweredFnConv.getNumDirectSILResults());
  assert(newResultArgIdx == pass.loweredFnConv.getNumIndirectSILResults());

  // Generate a new return_inst for the new direct results.
  SILValue newReturnVal;
  if (newDirectResults.empty()) {
    SILType emptyTy = SILType::getPrimitiveObjectType(astCtx.TheEmptyTupleType);
    newReturnVal = returnBuilder.createTuple(pass.genLoc(), emptyTy, {});
  } else if (newDirectResults.size() == 1) {
    newReturnVal = newDirectResults[0];
  } else {
    newReturnVal = returnBuilder.createTuple(
        pass.genLoc(), pass.loweredFnConv.getSILResultType(typeCtx),
        newDirectResults);
  }
  // Rewrite the returned value.
  SILValue origFullResult = returnInst->getOperand();
  assert(isPseudoReturnValue(origFullResult) == (pseudoReturnVal != nullptr));

  returnInst->setOperand(newReturnVal);
  // A pseudo return value is not be deleted during deleteRewrittenInstructions
  // because it is not mapped ValueStorage. Delete it now since it's value are
  // all consumed by newReturnVal.
  if (pseudoReturnVal) {
    pass.deleter.forceDelete(pseudoReturnVal);
  }
}

// A return_borrow returns a borrowed (guaranteed) value; under opaque values
// its operand is an opaque object (e.g. a load_borrow of the borrowed storage).
// After lowering, a @guaranteed_address result is returned directly as the
// borrowed address, so replace the return_borrow with a return of the operand's
// storage address.
void ReturnRewriter::rewriteReturnBorrow(ReturnBorrowInst *returnBorrowInst) {
  assert(pass.loweredFnConv.hasGuaranteedAddressResult() &&
         "return_borrow requires a @guaranteed_address result");
  SILValue oldResult = returnBorrowInst->getReturnValue();
  SILValue resultAddr = getGuaranteedAddressResultAddress(oldResult, pass);

  auto returnBuilder = pass.getBuilder(returnBorrowInst->getIterator());
  returnBuilder.createReturn(returnBorrowInst->getLoc(), resultAddr);
  pass.deleter.forceDelete(returnBorrowInst);
}

void ReturnRewriter::rewriteElement(SILValue oldResult,
                                    SILArgument *newResultArg,
                                    SILBuilder &returnBuilder) {
  SILType resultTy = oldResult->getType();
  if (resultTy.isAddressOnly(*pass.function)) {
    ValueStorage &storage = pass.valueStorageMap.getStorage(oldResult);
    assert(storage.isRewritten);
    SILValue resultAddr = storage.storageAddress;
    if (resultAddr != newResultArg) {
      // Copy the result from local storage into the result argument.
      returnBuilder.createCopyAddr(pass.genLoc(), resultAddr, newResultArg,
                                   getMoveKind(resultTy, pass.function),
                                   IsInitialization);
    }
  } else {
    // Store the result into the result argument.
    returnBuilder.createTrivialStoreOr(pass.genLoc(), oldResult, newResultArg,
                                       StoreOwnershipQualifier::Init);
  }
}

//===----------------------------------------------------------------------===//
//                               YieldRewriter
//
//             Rewrite return instructions for indirect results.
//===----------------------------------------------------------------------===//

class YieldRewriter {
  AddressLoweringState &pass;
  SILFunctionConventions opaqueFnConv;

public:
  YieldRewriter(AddressLoweringState &pass)
      : pass(pass), opaqueFnConv(pass.function->getConventions()) {}

  void rewriteYields();

  void rewriteYield(YieldInst *yieldInst);

protected:
  void rewriteOperand(YieldInst *yieldInst, unsigned index);
};

void YieldRewriter::rewriteYields() {
  for (auto *yield : pass.yieldInsts) {
    rewriteYield(yield);
  }
}

void YieldRewriter::rewriteYield(YieldInst *yieldInst) {
  for (unsigned index = 0, count = yieldInst->getNumOperands(); index < count;
       ++index) {
    rewriteOperand(yieldInst, index);
  }
}
void YieldRewriter::rewriteOperand(YieldInst *yieldInst, unsigned index) {
  auto info = opaqueFnConv.getYieldInfoForOperandIndex(index);
  auto convention = info.getConvention();
  auto ty = pass.function->mapTypeIntoEnvironment(
      opaqueFnConv.getSILType(info, pass.function->getTypeExpansionContext()));
  if (ty.isAddressOnly(*pass.function)) {
    assert(yieldInst->getOperand(index)->getType().isAddress() &&
           "rewriting yield of of address-only value after use rewriting!?");
    return;
  }

  OwnershipKind ownership = OwnershipKind::None;
  switch (convention) {
  case ParameterConvention::Direct_Unowned:
  case ParameterConvention::Direct_Guaranteed:
  case ParameterConvention::Direct_Owned:
  case ParameterConvention::Pack_Guaranteed:
  case ParameterConvention::Pack_Owned:
  case ParameterConvention::Pack_Inout:
    return;
  case ParameterConvention::Indirect_Inout:
  case ParameterConvention::Indirect_InoutAliasable:
    return;
  case ParameterConvention::Indirect_In_CXX:
  case ParameterConvention::Indirect_In:
    ownership = OwnershipKind::Owned;
    break;
  case ParameterConvention::Indirect_In_Guaranteed:
    ownership = OwnershipKind::Guaranteed;
  }

  if (ty.isTrivial(*pass.function))
    ownership = OwnershipKind::None;

  auto operand = yieldInst->getOperand(index);

  auto builder = pass.getBuilder(yieldInst->getIterator());

  auto *asi = builder.createAllocStack(yieldInst->getLoc(), ty);

  auto withSuccessorBuilders = [&](auto perform) {
    auto *resumeBB = &yieldInst->getResumeBB()->front();
    auto *unwindBB = &yieldInst->getUnwindBB()->front();
    auto resumeBuilder = pass.getBuilder(resumeBB->getIterator());
    auto unwindBuilder = pass.getBuilder(unwindBB->getIterator());
    perform(resumeBuilder, resumeBB->getLoc());
    perform(unwindBuilder, unwindBB->getLoc());
  };

  switch (ownership) {
  case OwnershipKind::Owned:
  case OwnershipKind::None:
    builder.createStore(yieldInst->getLoc(), operand, asi,
                        ownership == OwnershipKind::None
                            ? StoreOwnershipQualifier::Trivial
                            : StoreOwnershipQualifier::Init);
    yieldInst->setOperand(index, asi);
    withSuccessorBuilders(
        [&](auto builder, auto loc) { builder.createDeallocStack(loc, asi); });
    break;
  case OwnershipKind::Guaranteed: {
    BeginBorrowInst *bbi = nullptr;
    if (operand->getOwnershipKind() == OwnershipKind::Owned) {
      bbi = builder.createBeginBorrow(yieldInst->getLoc(), operand);
    }
    auto *storeBorrow = builder.createStoreBorrow(yieldInst->getLoc(),
                                                  bbi ? bbi : operand, asi);
    yieldInst->setOperand(index, storeBorrow);
    withSuccessorBuilders([&](auto builder, auto loc) {
      builder.createEndBorrow(loc, storeBorrow);
      if (bbi)
        builder.createEndBorrow(loc, bbi);
      builder.createDeallocStack(loc, asi);
    });
    break;
  }
  case OwnershipKind::Unowned:
  case OwnershipKind::Any:
    llvm_unreachable("unexpected ownership kind!?");
  }
}

//===----------------------------------------------------------------------===//
//                           Builtin Classification
//===----------------------------------------------------------------------===//

namespace {
enum class OpaqueBuiltinKind {
  NeverOpaque,
  /// Opaque operands are replaced by their storage address. The result is
  /// never opaque.
  OperandsByAddress,
  PolymorphicBinary,
  AddressOfBorrow,
  UnprotectedAddressOfBorrow,
  ZeroInitializer,
  TaskRunInline,
  /// May use or define an opaque value, but has no rewrite yet. This lists
  /// known gaps only: a new builtin needs a rewrite, or NeverOpaque if none
  /// of its operands or results can be opaque.
  Unimplemented,
};
} // end anonymous namespace

static OpaqueBuiltinKind classifyOpaqueBuiltin(BuiltinInst *bi) {
  auto kind = bi->getBuiltinKind();
  // LLVM intrinsics. Overloaded ones accept any type named in their suffix.
  if (!kind)
    return OpaqueBuiltinKind::Unimplemented;

  switch (*kind) {
  // Operate on builtin scalars and vectors, or never appear in SIL as a
  // builtin instruction.
#define BUILTIN(Id, Name, Attrs)
#define BUILTIN_CAST_OPERATION(Id, Name, Attrs) case BuiltinValueKind::Id:
#define BUILTIN_CAST_OR_BITCAST_OPERATION(Id, Name, Attrs)                     \
  case BuiltinValueKind::Id:
#define BUILTIN_BINARY_OPERATION_OVERLOADED_STATIC(Id, Name, Attrs, Overload)  \
  case BuiltinValueKind::Id:
#define BUILTIN_BINARY_OPERATION_POLYMORPHIC(Id, Name)
#define BUILTIN_BINARY_OPERATION_WITH_OVERFLOW(Id, Name, UncheckedID, Attrs,   \
                                               Overload)                       \
  case BuiltinValueKind::Id:
#define BUILTIN_BINARY_OPERATION_RELAXED(Id, Name, StrictID, Attrs, Overload)  \
  case BuiltinValueKind::Id:
#define BUILTIN_UNARY_OPERATION(Id, Name, Attrs, Overload)                     \
  case BuiltinValueKind::Id:
#define BUILTIN_BINARY_PREDICATE(Id, Name, Attrs, Overload)                    \
  case BuiltinValueKind::Id:
#define BUILTIN_SIL_OPERATION(Id, Name, Overload) case BuiltinValueKind::Id:
#define BUILTIN_TYPE_CHECKER_OPERATION(Id, Name) case BuiltinValueKind::Id:
#include "swift/AST/Builtins.def"

  // No operand or result has a generic or existential type.
  case BuiltinValueKind::AllocErrorBoxTyped:
  case BuiltinValueKind::AllocRaw:
  case BuiltinValueKind::AssertConf:
  case BuiltinValueKind::AssumeAlignment:
  case BuiltinValueKind::AtomicLoad:
  case BuiltinValueKind::AtomicRMW:
  case BuiltinValueKind::AtomicStore:
  case BuiltinValueKind::AutoDiffProjectTopLevelSubcontext:
  case BuiltinValueKind::BitWidth:
  case BuiltinValueKind::BuildMainActorExecutorRef:
  case BuiltinValueKind::CmpXChg:
  case BuiltinValueKind::CondFailMessage:
  case BuiltinValueKind::CondUnreachable:
  case BuiltinValueKind::ConvertTaskToJob:
  case BuiltinValueKind::DeallocErrorBoxTyped:
  case BuiltinValueKind::DeallocRaw:
  case BuiltinValueKind::Dereferenceable:
  case BuiltinValueKind::DestroyDefaultActor:
  case BuiltinValueKind::DestroyTaskGroup:
  case BuiltinValueKind::EndAsyncLetLifetime:
  case BuiltinValueKind::Fence:
  case BuiltinValueKind::FinishAsyncLet:
  case BuiltinValueKind::GetCurrentAsyncTask:
  case BuiltinValueKind::GetCurrentExecutor:
  case BuiltinValueKind::GlobalStringTablePointer:
  case BuiltinValueKind::Ifdef:
  case BuiltinValueKind::InfiniteLoopTrueCondition:
  case BuiltinValueKind::InitializeDefaultActor:
  case BuiltinValueKind::InitializeNonDefaultDistributedActor:
  case BuiltinValueKind::IntToFPWithOverflow:
  case BuiltinValueKind::IsNegative:
  case BuiltinValueKind::OnFastPath:
  case BuiltinValueKind::Once:
  case BuiltinValueKind::OnceWithContext:
  case BuiltinValueKind::PoundAssert:
  case BuiltinValueKind::RemoveTaskLocalValue:
  case BuiltinValueKind::SToSCheckedTrunc:
  case BuiltinValueKind::SToUCheckedTrunc:
  case BuiltinValueKind::StackAlloc:
  case BuiltinValueKind::StackDealloc:
  case BuiltinValueKind::StaticReport:
  case BuiltinValueKind::StringObjectOr:
  case BuiltinValueKind::TargetOSVersionAtLeast:
  case BuiltinValueKind::TargetOSVersionOrVariantOSVersionAtLeast:
  case BuiltinValueKind::TargetVariantOSVersionAtLeast:
  case BuiltinValueKind::TaskAddCancellationHandler:
  case BuiltinValueKind::TaskAddCancellationHandlerWithReason:
  case BuiltinValueKind::TaskAddPriorityEscalationHandler:
  case BuiltinValueKind::TaskCancellationScopePop:
  case BuiltinValueKind::TaskCancellationScopePush:
  case BuiltinValueKind::TaskCancellationShieldPop:
  case BuiltinValueKind::TaskCancellationShieldPush:
  case BuiltinValueKind::TaskLocalValuePop:
  case BuiltinValueKind::TaskPopDeadline:
  case BuiltinValueKind::TaskRemoveCancellationHandler:
  case BuiltinValueKind::TaskRemovePriorityEscalationHandler:
  case BuiltinValueKind::UToSCheckedTrunc:
  case BuiltinValueKind::UToUCheckedTrunc:
  case BuiltinValueKind::Unreachable:
  case BuiltinValueKind::UnprotectedStackAlloc:
  case BuiltinValueKind::WordAtIndex:
  // Operands and results are builtin vectors, which are always loadable.
  case BuiltinValueKind::Deinterleave:
  case BuiltinValueKind::Interleave:
  case BuiltinValueKind::ShuffleVector:
  // Generic or existential only within metatypes, inouts, or function types.
  case BuiltinValueKind::Alignof:
  case BuiltinValueKind::AllocRawTyped:
  case BuiltinValueKind::AllocVector:
  case BuiltinValueKind::AssignCopyArrayBackToFront:
  case BuiltinValueKind::AssignCopyArrayFrontToBack:
  case BuiltinValueKind::AssignCopyArrayNoAlias:
  case BuiltinValueKind::AssignTakeArray:
  case BuiltinValueKind::AutoDiffAllocateSubcontextWithType:
  case BuiltinValueKind::AutoDiffCreateLinearMapContextWithType:
  case BuiltinValueKind::CanBeObjCClass:
  case BuiltinValueKind::CopyArray:
  case BuiltinValueKind::CreateAsyncTask:
  case BuiltinValueKind::CreateTaskGroup:
  case BuiltinValueKind::CreateTaskGroupWithFlags:
  case BuiltinValueKind::DeallocRawTyped:
  case BuiltinValueKind::DestroyArray:
  case BuiltinValueKind::DestroySplitContinuation:
  case BuiltinValueKind::GetObjCTypeEncoding:
  case BuiltinValueKind::InitializeDistributedRemoteActor:
  case BuiltinValueKind::InjectEnumTag:
  case BuiltinValueKind::IsBitwiseTakable:
  case BuiltinValueKind::IsConcrete:
  case BuiltinValueKind::IsOptionalType:
  case BuiltinValueKind::IsPOD:
  case BuiltinValueKind::IsSameMetatype:
  case BuiltinValueKind::ContinuationHasUnboxedError:
  case BuiltinValueKind::Sizeof:
  case BuiltinValueKind::StartAsyncLetWithLocalBuffer:
  case BuiltinValueKind::Strideof:
  case BuiltinValueKind::TakeArrayBackToFront:
  case BuiltinValueKind::TakeArrayFrontToBack:
  case BuiltinValueKind::TakeArrayNoAlias:
  case BuiltinValueKind::TypePtrAuthDiscriminator:
  case BuiltinValueKind::TypedAllocationID:
  // The existential is always a boxed `any Error`.
  case BuiltinValueKind::ErrorInMain:
  case BuiltinValueKind::InitializeContinuationError:
  case BuiltinValueKind::ResumeThrowingContinuationThrowing:
  case BuiltinValueKind::UnexpectedError:
  case BuiltinValueKind::WillThrow:
  // SILGen lowers these to other instructions.
  case BuiltinValueKind::DistributedActorAsAnyActor:
  case BuiltinValueKind::ExtractFunctionIsolation:
  // SILGen only emits this with an address operand.
  case BuiltinValueKind::TSanInoutAccess:
    return OpaqueBuiltinKind::NeverOpaque;

#define BUILTIN(Id, Name, Attrs)
#define BUILTIN_BINARY_OPERATION_POLYMORPHIC(Id, Name)                         \
  case BuiltinValueKind::Id:
#include "swift/AST/Builtins.def"
    return OpaqueBuiltinKind::PolymorphicBinary;

  case BuiltinValueKind::AddTaskLocalValue:
  case BuiltinValueKind::AddressOfRawLayout:
  case BuiltinValueKind::CreateSplitContinuation:
  case BuiltinValueKind::GetEnumTag:
  case BuiltinValueKind::GetSplitContinuationAddr:
  case BuiltinValueKind::InitializeContinuationResult:
  case BuiltinValueKind::InitializeContinuationUnboxedError:
  case BuiltinValueKind::ResumeNonThrowingContinuationReturning:
  case BuiltinValueKind::ResumeThrowingContinuationReturning:
  case BuiltinValueKind::TaskLocalValuePush:
  case BuiltinValueKind::TaskPushDeadline:
    return OpaqueBuiltinKind::OperandsByAddress;

  case BuiltinValueKind::AddressOfBorrowOpaque:
    return OpaqueBuiltinKind::AddressOfBorrow;
  case BuiltinValueKind::UnprotectedAddressOfBorrowOpaque:
    return OpaqueBuiltinKind::UnprotectedAddressOfBorrow;
  case BuiltinValueKind::ZeroInitializer:
    return OpaqueBuiltinKind::ZeroInitializer;
  case BuiltinValueKind::TaskRunInline:
    return OpaqueBuiltinKind::TaskRunInline;

  case BuiltinValueKind::BuildComplexEqualitySerialExecutorRef:
  case BuiltinValueKind::BuildDefaultActorExecutorRef:
  case BuiltinValueKind::BuildOrdinarySerialExecutorRef:
  case BuiltinValueKind::BuildOrdinaryTaskExecutorRef:
  case BuiltinValueKind::COWBufferForReading:
  case BuiltinValueKind::ExtractElement:
  case BuiltinValueKind::FlowSensitiveDistributedSelfIsolation:
  case BuiltinValueKind::FlowSensitiveSelfIsolation:
  case BuiltinValueKind::InsertElement:
  case BuiltinValueKind::PrepareInitialization:
  case BuiltinValueKind::Select:
  case BuiltinValueKind::InitializeForeignReferenceSubclassVTables:
    return OpaqueBuiltinKind::Unimplemented;

  case BuiltinValueKind::None:
    llvm_unreachable("getBuiltinKind() does not return None");
  }
  llvm_unreachable("covered switch");
}

//===----------------------------------------------------------------------===//
//                                UseRewriter
//
// Rewrite opaque value uses in forward order--uses are rewritten before defs.
//===----------------------------------------------------------------------===//

namespace {

class UseRewriter {
  AddressLoweringState &pass;

  SILBuilder builder;
  AddressMaterialization addrMat;

  Operand *use = nullptr;

  explicit UseRewriter(AddressLoweringState &pass, Operand *use)
      : pass(pass), builder(pass.getBuilder(use->getUser()->getIterator())),
        addrMat(pass, use->get(), builder), use(use) {}

public:
  static void rewriteUse(Operand *use, AddressLoweringState &pass) {
    // Special handling for the broken opened archetypes representation in which
    // a single result represents both a value of the opened type and the
    // metatype itself :/
    if (use->isTypeDependent())
      return;

    UseRewriter(pass, use).visit(use->getUser());
  }

protected:
  // If rewriting a use also rewrites the value defined by the user, then mark
  // the defined value as rewritten. The defined value will not be revisited by
  // DefRewriter.
  void markRewritten(SILValue oldValue, SILValue addr) {
    auto &storage = pass.valueStorageMap.getStorage(oldValue);
    // getReusedStorageOperand() ensures that oldValue does not already have
    // separate storage. So there's no need to delete its alloc_stack.
    assert(!storage.storageAddress || storage.storageAddress == addr);
    storage.storageAddress = addr;
    storage.markRewritten();
  }

  void beforeVisit(SILInstruction *inst) {
    LLVM_DEBUG(llvm::dbgs() << "REWRITE USE "; inst->dump());
  }

  void visit(SILInstruction *inst) {
    beforeVisit(inst);
    switch (inst->getKind()) {
#define INST(CLASS, PARENT)                                                    \
  case SILInstructionKind::CLASS:                                              \
    return visit##CLASS(cast<CLASS>(inst));
#include "swift/SIL/SILNodes.def"
    }
  }

  void unexpectedOpaqueUse(SILInstruction *inst) {
    inst->dump();
    llvm::report_fatal_error("^^^ Unexpected opaque value use.");
  }

  void unimplementedOpaqueUse(SILInstruction *inst) {
    inst->dump();
    llvm::report_fatal_error("^^^ Unimplemented opaque value use.");
  }

  // Opaque call argument.
  void visitApplyInst(ApplyInst *applyInst) {
    CallArgRewriter(applyInst, pass).rewriteIndirectArgument(use);
  }

  void visitPartialApplyInst(PartialApplyInst *pai) {
    CallArgRewriter(pai, pass).rewriteIndirectArgument(use);
  }

  void visitBeginApplyInst(BeginApplyInst *bai) {
    CallArgRewriter(bai, pass).rewriteIndirectArgument(use);
  }

  void visitYieldInst(YieldInst *yield) {
    SILValue addr = addrMat.materializeAddress(use->get());
    yield->setOperand(use->getOperandNumber(), addr);
  }

  // Captured index value of a keypath. The keypath runtime ABI passes each
  // index via address. Rewrite the operand to its storage address now; the
  // pattern's recorded LoweredType is patched up after the main rewrite loop
  // by rebuildKeyPathInstsForAddressOnlyIndices.
  void visitKeyPathInst(KeyPathInst *kpi) {
    SILValue addr = addrMat.materializeAddress(use->get());
    kpi->setOperand(use->getOperandNumber(), addr);
  }

  void visitIgnoredUseInst(IgnoredUseInst *ignored) {
    SILValue addr = addrMat.materializeAddress(use->get());
    ignored->setOperand(addr);
  }

  void visitValueMetatypeInst(ValueMetatypeInst *vmi) {
    SILValue opAddr = addrMat.materializeAddress(use->get());
    vmi->setOperand(opAddr);
  }

  void visitExistentialMetatypeInst(ExistentialMetatypeInst *emi) {
    SILValue opAddr = addrMat.materializeAddress(use->get());
    emi->setOperand(opAddr);
  }

  void visitCOMMethodInst(COMMethodInst *method) {
    SILValue opAddr = addrMat.materializeAddress(use->get());
    method->setOperand(opAddr);
  }

  void visitAddressOfBorrowBuiltinInst(BuiltinInst *bi, bool stackProtected) {
    SILValue value = bi->getOperand(0);
    SILValue addr = pass.valueStorageMap.getStorage(value).storageAddress;
    auto &astCtx = pass.getModule()->getASTContext();
    SILType rawPointerType = SILType::getRawPointerType(astCtx);
    SILValue result = builder.createAddressToPointer(
        bi->getLoc(), addr, rawPointerType, stackProtected);
    bi->replaceAllUsesWith(result);
  }

  void visitBuiltinInst(BuiltinInst *bi) {
    switch (classifyOpaqueBuiltin(bi)) {
    // Polymorphic builtins (e.g. "generic_add") only ever borrow their
    // operands (see the InstantaneousUse classification in
    // OperandOwnershipBuiltinClassifier), so every operand is handled the
    // same way: materialize its address in place.
    case OpaqueBuiltinKind::PolymorphicBinary:
    case OpaqueBuiltinKind::OperandsByAddress: {
      SILValue opAddr = addrMat.materializeAddress(use->get());
      bi->setOperand(use->getOperandNumber(), opAddr);
      break;
    }
    case OpaqueBuiltinKind::AddressOfBorrow:
      visitAddressOfBorrowBuiltinInst(bi, /*stackProtected=*/true);
      break;
    case OpaqueBuiltinKind::UnprotectedAddressOfBorrow:
      visitAddressOfBorrowBuiltinInst(bi, /*stackProtected=*/false);
      break;
    case OpaqueBuiltinKind::NeverOpaque:
    case OpaqueBuiltinKind::ZeroInitializer:
    case OpaqueBuiltinKind::TaskRunInline:
      return unexpectedOpaqueUse(bi);
    case OpaqueBuiltinKind::Unimplemented:
      return unimplementedOpaqueUse(bi);
    }
  }

  template <typename Introducer>
  void visitLifetimeIntroducer(Introducer *introducer);

  void visitBeginBorrowInst(BeginBorrowInst *borrow);

  void visitCopyableToMoveOnlyWrapperValueInst(
      CopyableToMoveOnlyWrapperValueInst *inst) {
    assert(use == getReusedStorageOperand(inst));
    assert(inst->getType().isAddressOnly(*pass.function));
    SILValue srcVal = inst->getOperand();
    SILValue srcAddr = pass.valueStorageMap.getStorage(srcVal).storageAddress;

    auto destAddr =
        builder.createCopyableToMoveOnlyWrapperAddr(inst->getLoc(), srcAddr);

    markRewritten(inst, destAddr);
  }

  void visitEndBorrowInst(EndBorrowInst *end) {}

  void visitEndLifetimeInst(EndLifetimeInst *end) {
    end->setOperand(addrMat.materializeAddress(use->get()));
  }

  void visitMergeIsolationRegionInst(MergeIsolationRegionInst *merge) {
    SILValue addr = addrMat.materializeAddress(use->get());
    merge->setOperand(use->getOperandNumber(), addr);
  }

  void visitDeinitExistentialValueInst(DeinitExistentialValueInst *deinit) {
    SILValue addr = addrMat.materializeAddress(use->get());
    builder.createDeinitExistentialAddr(deinit->getLoc(), addr);
    pass.deleter.forceDelete(deinit);
  }

  // In Raw SIL, extend_lifetime marks the end of a variable's scope for values
  // that have no destroy_value. There is no address form of the instruction:
  // the value's storage is already scoped by its alloc_stack.
  void visitExtendLifetimeInst(ExtendLifetimeInst *eli) {
    pass.deleter.forceDelete(eli);
  }

  void visitFixLifetimeInst(FixLifetimeInst *fli) {
    SILValue value = fli->getOperand();
    SILValue address = pass.valueStorageMap.getStorage(value).storageAddress;
    builder.createFixLifetime(fli->getLoc(), address);
    pass.deleter.forceDelete(fli);
  }

  void visitMakeBorrowInst(MakeBorrowInst *mbi) {
    SILValue addr = addrMat.materializeAddress(use->get());
    if (mbi->getType().isAddressOnly(*mbi->getFunction())) {
      AddressMaterialization resultMat(pass, mbi, builder);
      SILValue borrowAddr = resultMat.materializeAddress(mbi);
      builder.createInitBorrowAddr(mbi->getLoc(), borrowAddr, addr);
      markRewritten(mbi, borrowAddr);
      return;
    }
    auto* makeAddrBorrow = builder.createMakeAddrBorrow(mbi->getLoc(), addr);
    mbi->replaceAllUsesWith(makeAddrBorrow);
    pass.deleter.forceDelete(mbi);
  }

  void visitDereferenceBorrowInst(DereferenceBorrowInst *dbi) {
    SILValue borrowAddr =
        pass.valueStorageMap.getStorage(use->get()).storageAddress;
    markRewritten(dbi,
                  builder.createDereferenceBorrowAddr(dbi->getLoc(), borrowAddr));
  }

  void visitDereferenceAddrBorrowInst(DereferenceAddrBorrowInst *dabi) {
    SILValue borrowAddr =
        pass.valueStorageMap.getStorage(use->get()).storageAddress;
    dabi->replaceAllUsesWith(
        builder.createDereferenceBorrowAddr(dabi->getLoc(), borrowAddr));
    pass.deleter.forceDelete(dabi);
  }

  void visitMarkDependenceInst(MarkDependenceInst *mdi) {
    if (use->getOperandNumber() == MarkDependenceInst::Base) {
      SILValue baseAddr = addrMat.materializeAddress(use->get());
      mdi->setBase(baseAddr);
      return;
    }
    assert(use->getOperandNumber() == MarkDependenceInst::Dependent);
    SILValue valueAddr =
        pass.valueStorageMap.getStorage(use->get()).storageAddress;
    builder.createMarkDependenceAddr(mdi->getLoc(), valueAddr, mdi->getBase(),
                                     mdi->dependenceKind());
    markRewritten(mdi, valueAddr);
  }

  void visitMarkDependenceAddrInst(MarkDependenceAddrInst *mdai) {
    if (use->getOperandNumber() != MarkDependenceAddrInst::Base)
      return unexpectedOpaqueUse(mdai);
    SILValue baseAddr = addrMat.materializeAddress(use->get());
    mdai->setBase(baseAddr);
  }

  void visitBranchInst(BranchInst *) {
    pass.getPhiRewriter().materializeOperand(use);

    use->set(SILUndef::get(use->get()));
  }

  // Copy from an opaque source operand.
  void visitCopyValueInst(CopyValueInst *copyInst) {
    // For the isMarkUnresolvedCopy pattern, the mark's destroy_value is the
    // artificial cleanup of the +1 owned form. Now that the copy and mark
    // both project onto the guaranteed source's storage, that destroy would
    // lower to a destroy_addr of borrowed storage — illegal. Erase it.
    if (isMarkUnresolvedCopy(copyInst)) {
      auto *mark = cast<MarkUnresolvedNonCopyableValueInst>(
          copyInst->getSingleUse()->getUser());
      SmallVector<DestroyValueInst *, 4> destroys;
      for (auto *use : mark->getConsumingUses()) {
        if (auto *d = dyn_cast<DestroyValueInst>(use->getUser()))
          destroys.push_back(d);
      }
      for (auto *d : destroys)
        pass.deleter.forceDelete(d);
    }

    SILValue srcVal = copyInst->getOperand();
    SILValue srcAddr = pass.valueStorageMap.getStorage(srcVal).storageAddress;

    AddressMaterialization addrMat(pass, copyInst, builder);
    SILValue destAddr = addrMat.materializeAddress(copyInst);
    if (destAddr != srcAddr) {
      builder.createCopyAddr(copyInst->getLoc(), srcAddr, destAddr, IsNotTake,
                             IsInitialization);
    }
    markRewritten(copyInst, destAddr);
  }

  // Explicitly copy from an opaque source operand.
  void visitExplicitCopyValueInst(ExplicitCopyValueInst *copyInst) {
    SILValue srcVal = copyInst->getOperand();
    SILValue srcAddr = pass.valueStorageMap.getStorage(srcVal).storageAddress;

    AddressMaterialization addrMat(pass, copyInst, builder);
    SILValue destAddr = addrMat.materializeAddress(copyInst);
    // Unlike copy_value, explicit_copy_value is never a def-projection of its
    // operand, and the operand stays live across it, so they can't share
    // storage.
    assert(destAddr != srcAddr && "explicit_copy_value must not alias source");
    builder.createExplicitCopyAddr(copyInst->getLoc(), srcAddr, destAddr,
                                   IsNotTake, IsInitialization);
    markRewritten(copyInst, destAddr);
  }

  void visitDebugValueInst(DebugValueInst *debugInst) {
    SILValue srcVal = use->get();
    SILValue srcAddr = pass.valueStorageMap.getStorage(srcVal).storageAddress;
    use->set(srcAddr);
    debugInst->prependDeref(use->getOperandNumber());
  }

  void visitDestroyValueInst(DestroyValueInst *destroy) {
    SILValue srcVal = destroy->getOperand();
    SILValue srcAddr = pass.valueStorageMap.getStorage(srcVal).storageAddress;
    builder.createDestroyAddr(destroy->getLoc(), srcAddr);
    pass.deleter.forceDelete(destroy);
  }

  void rewriteDestructure(SILInstruction *destructure);

  void visitDestructureStructInst(DestructureStructInst *destructure) {
    rewriteDestructure(destructure);
  }

  void visitDestructureTupleInst(DestructureTupleInst *destructure) {
    rewriteDestructure(destructure);
  }

  // Enums are rewritten on the def side to handle both address-only and
  // loadable payloads. An address-only payload implies an address-only Enum.
  void visitEnumInst(EnumInst *enumInst) {}

  // Handle InitExistentialValue on the def side because loadable values must
  // also be copied into existential storage.
  void
  visitInitExistentialValueInst(InitExistentialValueInst *initExistential) {}

  // Opening an opaque existential. Rewrite the opened existentials here on
  // the use-side because it may produce either loadable or address-only
  // types.
  void visitOpenExistentialValueInst(OpenExistentialValueInst *openExistential);

  void visitMarkUnresolvedNonCopyableValueInst(
      MarkUnresolvedNonCopyableValueInst *inst) {
    assert(use == getProjectedDefOperand(inst));

    auto address = pass.valueStorageMap.getStorage(use->get()).storageAddress;
    auto *replacement = builder.createMarkUnresolvedNonCopyableValueInst(
        inst->getLoc(), address, inst->getCheckKind());
    markRewritten(inst, replacement);
  }

  void visitUncheckedOwnershipInst(UncheckedOwnershipInst *inst) {
    assert(use == getProjectedDefOperand(inst));
    markRewritten(inst,
                  pass.valueStorageMap.getStorage(use->get()).storageAddress);
  }

  void visitUncheckedOwnershipConversionInst(
      UncheckedOwnershipConversionInst *inst) {
    assert(use == getProjectedDefOperand(inst));
    markRewritten(inst,
                  pass.valueStorageMap.getStorage(use->get()).storageAddress);
  }

  void visitMoveValueInst(MoveValueInst *mvi);

  void visitMoveOnlyWrapperToCopyableValueInst(
      MoveOnlyWrapperToCopyableValueInst *inst) {
    assert(use == getReusedStorageOperand(inst));
    assert(inst->getType().isAddressOnly(*pass.function));
    SILValue srcVal = inst->getOperand();
    SILValue srcAddr = pass.valueStorageMap.getStorage(srcVal).storageAddress;

    auto destAddr =
        builder.createMoveOnlyWrapperToCopyableAddr(inst->getLoc(), srcAddr);

    markRewritten(inst, destAddr);
  }

  void visitReturnInst(ReturnInst *returnInst) {
    // Returns are rewritten for any function with indirect results after
    // opaque value rewriting.
  }

  void visitReturnBorrowInst(ReturnBorrowInst *returnBorrowInst) {
    // Like returns, return_borrows are rewritten by the ReturnRewriter after
    // opaque value rewriting.
  }

  void visitThrowInst(ThrowInst *throwInst) {
    // Throws are rewritten for any function with an @error_indirect after
    // opaque value rewriting.
  }

  void visitStoreBorrowInst(StoreBorrowInst *sbi) {
    auto addr = addrMat.materializeAddress(use->get());
    SmallVector<Operand *, 4> uses(sbi->getUses());
    for (auto *use : uses) {
      if (auto *ebi = dyn_cast<EndBorrowInst>(use->getUser())) {
        pass.deleter.forceDelete(ebi);
      }
    }
    sbi->replaceAllUsesWith(addr);
    pass.deleter.forceDelete(sbi);
  }

  // Whether the storage of \p value is an alloc_stack, an indirect argument,
  // an address that a callee returned or yielded, or a projection of one.
  // Assign that storage and keep it for as long as the value's.
  bool hasStableStorage(SILValue value) {
    while (Operand *reusedOper = getReusedStorageOperand(value))
      value = reusedOper->get();
    SILValue rootAddr =
        pass.valueStorageMap.getBaseStorage(value).storageAddress;
    return rootAddr &&
           (isa<AllocStackInst>(rootAddr) ||
            isa<SILFunctionArgument>(rootAddr) || isa<ApplyInst>(rootAddr) ||
            isa_and_nonnull<BeginApplyInst>(
                rootAddr->getDefiningInstruction()));
  }

  // The address of an opaque value is the address of its storage.
  void visitValueToAddressInst(ValueToAddressInst *vta) {
    SILValue addr = addrMat.materializeAddress(use->get());
    assert(hasStableStorage(use->get()) &&
           "value_to_address operand's storage must be an alloc_stack, an "
           "indirect argument, or an address returned or yielded by a callee, "
           "or a projection of one");
    vta->replaceAllUsesWith(addr);
    pass.deleter.forceDelete(vta);
  }

  void rewriteStore(SILValue srcVal, SILValue destAddr,
                    IsInitialization_t isInit);

  void visitStoreInst(StoreInst *storeInst);

  void emitExtract(SingleValueInstruction *extractInst);

  void visitSelectEnumInst(SelectEnumInst *sei) {
    SmallVector<std::pair<EnumElementDecl *, SILValue>> caseValues;
    for (unsigned index = 0, count = sei->getNumCases(); index < count;
         ++index) {
      caseValues.push_back(sei->getCase(index));
    }

    SILValue opAddr = addrMat.materializeAddress(use->get());
    SILValue addr =
        builder.createSelectEnumAddr(sei->getLoc(), opAddr, sei->getType(),
                                     sei->getDefaultResult(), caseValues);
    sei->replaceAllUsesWith(addr);
    pass.deleter.forceDelete(sei);
  }

  void visitStrongCopyUnownedValueInst(StrongCopyUnownedValueInst *scuvi) {
    auto sourceAddr = addrMat.materializeAddress(use->get());
    SILValue value =
        builder.createLoadUnowned(scuvi->getLoc(), sourceAddr, IsNotTake);
    scuvi->replaceAllUsesWith(value);
    pass.deleter.forceDelete(scuvi);
  }

  void visitStrongCopyWeakValueInst(StrongCopyWeakValueInst *scwvi) {
    auto sourceAddr = addrMat.materializeAddress(use->get());
    SILValue value =
        builder.createLoadWeak(scwvi->getLoc(), sourceAddr, IsNotTake);
    scwvi->replaceAllUsesWith(value);
    pass.deleter.forceDelete(scwvi);
  }

  // Extract from an opaque struct.
  void visitStructExtractInst(StructExtractInst *extractInst);

  // Structs are rewritten on the def-side, where both the address-only and
  // loadable elements that compose a struct can be handled. An address-only
  // member implies an address-only Struct.
  void visitStructInst(StructInst *structInst) {}

  // Opaque enum operand to a switch_enum.
  void visitSwitchEnumInst(SwitchEnumInst *SEI);

  // Opaque call argument.
  void visitTryApplyInst(TryApplyInst *tryApplyInst) {
    CallArgRewriter(tryApplyInst, pass).rewriteIndirectArgument(use);
  }

  // Tuples are rewritten on the def-side, where both the address-only and
  // loadable elements that compose a tuple can be handled. An address-only
  // element implies an address-only Tuple.
  void visitTupleInst(TupleInst *tupleInst) {}

  // Extract from an opaque tuple.
  void visitTupleExtractInst(TupleExtractInst *extractInst);

  // Extract from an opaque pack tuple.
  void visitTuplePackExtractInst(TuplePackExtractInst *extractInst);

  void rewriteOpaqueUncheckedCastUse(SingleValueInstruction *uncheckedCastInst) {
    SILValue srcVal = uncheckedCastInst->getOperand(0);
    SILValue srcAddr = pass.valueStorageMap.getStorage(srcVal).storageAddress;

    auto destAddr = builder.createUncheckedAddrCast(
        uncheckedCastInst->getLoc(), srcAddr,
        uncheckedCastInst->getType().getAddressType());

    if (uncheckedCastInst->getType().isAddressOnly(*pass.function)) {
      markRewritten(uncheckedCastInst, destAddr);
      return;
    }

    // A forwarding cast of an owned source moves it into the result.
    if (use->isLifetimeEnding()) {
      SILValue load = builder.createTrivialLoadOr(
          uncheckedCastInst->getLoc(), destAddr, LoadOwnershipQualifier::Take);
      uncheckedCastInst->replaceAllUsesWith(load);
      pass.deleter.forceDelete(uncheckedCastInst);
      return;
    }

    // For loadable cast destination type, replace copies with load copies.
    if (Operand *use = uncheckedCastInst->getSingleUse()) {
      if (auto *cvi = dyn_cast<CopyValueInst>(use->getUser())) {
        auto *load = builder.createLoad(cvi->getLoc(), destAddr,
                                        LoadOwnershipQualifier::Copy);
        cvi->replaceAllUsesWith(load);
        pass.deleter.forceDelete(cvi);
        return;
      }
    }
    SILValue load =
        builder.emitLoadBorrowOperation(uncheckedCastInst->getLoc(), destAddr);
    uncheckedCastInst->replaceAllUsesWith(load);
    pass.deleter.forceDelete(uncheckedCastInst);
    // emitLoadBorrowOperation only produces a real borrow (needing an
    // end_borrow) for non-trivial types; for trivial types it emits a plain
    // load [trivial], which has no borrow scope to end.
    if (!load->getType().isTrivial(*pass.function))
      emitEndBorrows(load, pass);
  }

  void
  visitUncheckedBitwiseCastInst(UncheckedBitwiseCastInst *uncheckedCastInst) {
    rewriteOpaqueUncheckedCastUse(uncheckedCastInst);
  }

  void visitUncheckedValueCastInst(UncheckedValueCastInst *uncheckedCastInst) {
    rewriteOpaqueUncheckedCastUse(uncheckedCastInst);
  }

  void visitUncheckedTrivialBitCastInst(
      UncheckedTrivialBitCastInst *uncheckedCastInst) {
    rewriteOpaqueUncheckedCastUse(uncheckedCastInst);
  }

  void visitUnconditionalCheckedCastInst(
      UnconditionalCheckedCastInst *uncondCheckedCast) {
    assert(uncondCheckedCast->getOperand()->getType().isAddressOnly(
        *pass.function));
    auto *uccai = rewriteUnconditionalCheckedCastInst(uncondCheckedCast, pass);
    if (uncondCheckedCast->getType().isAddressOnly(*pass.function)) {
      markRewritten(uncondCheckedCast, uccai->getDest());
    }
  }

  void visitCheckedCastBranchInst(CheckedCastBranchInst *checkedCastBranch);

  void visitUncheckedEnumDataInst(UncheckedEnumDataInst *enumDataInst);

#define NO_OPAQUE_OPERAND(INST)                                                \
  void visit##INST##Inst(INST##Inst *inst) { unexpectedOpaqueUse(inst); }
#define UNIMPLEMENTED_OPAQUE_OPERAND(INST)                                     \
  void visit##INST##Inst(INST##Inst *inst) { unimplementedOpaqueUse(inst); }

  // Value operands are addresses, indices, or on-stack closures.
  NO_OPAQUE_OPERAND(AddressToPointer)
  NO_OPAQUE_OPERAND(BeginAccess)
  NO_OPAQUE_OPERAND(BeginUnpairedAccess)
  NO_OPAQUE_OPERAND(CheckedCastAddrBranch)
  NO_OPAQUE_OPERAND(CopyAddr)
  NO_OPAQUE_OPERAND(CopyableToMoveOnlyWrapperAddr)
  NO_OPAQUE_OPERAND(DeallocPack)
  NO_OPAQUE_OPERAND(DeallocStack)
  NO_OPAQUE_OPERAND(DeinitExistentialAddr)
  NO_OPAQUE_OPERAND(DereferenceBorrowAddr)
  NO_OPAQUE_OPERAND(DestroyAddr)
  NO_OPAQUE_OPERAND(EndAccess)
  NO_OPAQUE_OPERAND(EndCOWMutationAddr)
  NO_OPAQUE_OPERAND(EndUnpairedAccess)
  NO_OPAQUE_OPERAND(ExplicitCopyAddr)
  NO_OPAQUE_OPERAND(GetAsyncContinuationAddr)
  NO_OPAQUE_OPERAND(IndexAddr)
  NO_OPAQUE_OPERAND(InitBorrowAddr)
  NO_OPAQUE_OPERAND(InitEnumDataAddr)
  NO_OPAQUE_OPERAND(InitExistentialAddr)
  NO_OPAQUE_OPERAND(InjectEnumAddr)
  NO_OPAQUE_OPERAND(IsUnique)
  NO_OPAQUE_OPERAND(Load)
  NO_OPAQUE_OPERAND(LoadBorrow)
  NO_OPAQUE_OPERAND(LoadUnowned)
  NO_OPAQUE_OPERAND(LoadWeak)
  NO_OPAQUE_OPERAND(MakeAddrBorrow)
  NO_OPAQUE_OPERAND(MarkFunctionEscape)
  NO_OPAQUE_OPERAND(MarkUnresolvedMoveAddr)
  NO_OPAQUE_OPERAND(MoveOnlyWrapperToCopyableAddr)
  NO_OPAQUE_OPERAND(OpenExistentialAddr)
  NO_OPAQUE_OPERAND(PackElementGet)
  NO_OPAQUE_OPERAND(PackElementSet)
  NO_OPAQUE_OPERAND(ProjectBlockStorage)
  NO_OPAQUE_OPERAND(StructElementAddr)
  NO_OPAQUE_OPERAND(SwitchEnumAddr)
  NO_OPAQUE_OPERAND(TailAddr)
  NO_OPAQUE_OPERAND(TupleElementAddr)
  NO_OPAQUE_OPERAND(TuplePackElementAddr)
  NO_OPAQUE_OPERAND(UncheckedAddrCast)
  NO_OPAQUE_OPERAND(UncheckedBorrowEnumDataAddr)
  NO_OPAQUE_OPERAND(UncheckedInPlaceEnumDataAddr)
  NO_OPAQUE_OPERAND(UncheckedRefCastAddr)
  NO_OPAQUE_OPERAND(UncheckedTakeEnumDataAddr)
  NO_OPAQUE_OPERAND(UnconditionalCheckedCastAddr)
  NO_OPAQUE_OPERAND(VectorBaseAddr)

  // No operands, or only type-dependent ones, which rewriteUse skips.
  NO_OPAQUE_OPERAND(AllocBox)
  NO_OPAQUE_OPERAND(AllocExistentialBox)
  NO_OPAQUE_OPERAND(AllocGlobal)
  NO_OPAQUE_OPERAND(AllocPack)
  NO_OPAQUE_OPERAND(AllocPackMetadata)
  NO_OPAQUE_OPERAND(AllocStack)
  NO_OPAQUE_OPERAND(BaseAddrForOffset)
  NO_OPAQUE_OPERAND(DebugStep)
  NO_OPAQUE_OPERAND(DifferentiabilityWitnessFunction)
  NO_OPAQUE_OPERAND(DynamicFunctionRef)
  NO_OPAQUE_OPERAND(FloatLiteral)
  NO_OPAQUE_OPERAND(FunctionRef)
  NO_OPAQUE_OPERAND(GetAsyncContinuation)
  NO_OPAQUE_OPERAND(GlobalValue)
  NO_OPAQUE_OPERAND(HasSymbol)
  NO_OPAQUE_OPERAND(IncrementProfilerCounter)
  NO_OPAQUE_OPERAND(IntegerLiteral)
  NO_OPAQUE_OPERAND(Metatype)
  NO_OPAQUE_OPERAND(ObjCProtocol)
  NO_OPAQUE_OPERAND(PackLength)
  NO_OPAQUE_OPERAND(PreviousDynamicFunctionRef)
  NO_OPAQUE_OPERAND(ScalarPackIndex)
  NO_OPAQUE_OPERAND(SpecifyTest)
  NO_OPAQUE_OPERAND(StringLiteral)
  NO_OPAQUE_OPERAND(ThrowAddr)
  NO_OPAQUE_OPERAND(TypeValue)
  NO_OPAQUE_OPERAND(Unreachable)
  NO_OPAQUE_OPERAND(Unwind)
  NO_OPAQUE_OPERAND(WitnessMethod)

  // Operands are addresses, class references, boxes, metatypes, functions,
  // tokens, or builtin types.
  NO_OPAQUE_OPERAND(AbortApply)
  NO_OPAQUE_OPERAND(AllocRef)
  NO_OPAQUE_OPERAND(AllocRefDynamic)
  NO_OPAQUE_OPERAND(AwaitAsyncContinuation)
  NO_OPAQUE_OPERAND(BindMemory)
  NO_OPAQUE_OPERAND(BridgeObjectToRef)
  NO_OPAQUE_OPERAND(BridgeObjectToWord)
  NO_OPAQUE_OPERAND(ClassMethod)
  NO_OPAQUE_OPERAND(ClassifyBridgeObject)
  NO_OPAQUE_OPERAND(CondBranch)
  NO_OPAQUE_OPERAND(CondFail)
  NO_OPAQUE_OPERAND(ConvertEscapeToNoEscape)
  NO_OPAQUE_OPERAND(ConvertFunction)
  NO_OPAQUE_OPERAND(CopyBlock)
  NO_OPAQUE_OPERAND(CopyBlockWithoutEscaping)
  NO_OPAQUE_OPERAND(DeallocBox)
  NO_OPAQUE_OPERAND(DeallocExistentialBox)
  NO_OPAQUE_OPERAND(DeallocPartialRef)
  NO_OPAQUE_OPERAND(DeallocRef)
  NO_OPAQUE_OPERAND(DeallocStackRef)
  NO_OPAQUE_OPERAND(DestroyNotEscapedClosure)
  NO_OPAQUE_OPERAND(DifferentiableFunction)
  NO_OPAQUE_OPERAND(DifferentiableFunctionExtract)
  NO_OPAQUE_OPERAND(DynamicMethodBranch)
  NO_OPAQUE_OPERAND(DynamicPackIndex)
  NO_OPAQUE_OPERAND(EndApply)
  NO_OPAQUE_OPERAND(FunctionExtractIsolation)
  NO_OPAQUE_OPERAND(GlobalAddr)
  NO_OPAQUE_OPERAND(ImplicitActorToOpaqueIsolationCast)
  NO_OPAQUE_OPERAND(IndexRawPointer)
  NO_OPAQUE_OPERAND(InitBlockStorageHeader)
  NO_OPAQUE_OPERAND(InitExistentialMetatype)
  NO_OPAQUE_OPERAND(LinearFunction)
  NO_OPAQUE_OPERAND(LinearFunctionExtract)
  NO_OPAQUE_OPERAND(MarkUninitialized)
  NO_OPAQUE_OPERAND(MarkUnresolvedReferenceBinding)
  NO_OPAQUE_OPERAND(MoveOnlyWrapperToCopyableBox)
  NO_OPAQUE_OPERAND(ObjCExistentialMetatypeToObject)
  NO_OPAQUE_OPERAND(ObjCMetatypeToObject)
  NO_OPAQUE_OPERAND(ObjCMethod)
  NO_OPAQUE_OPERAND(ObjCSuperMethod)
  NO_OPAQUE_OPERAND(ObjCToThickMetatype)
  NO_OPAQUE_OPERAND(OpenCOMExistential)
  NO_OPAQUE_OPERAND(OpenExistentialBox)
  NO_OPAQUE_OPERAND(OpenExistentialBoxValue)
  NO_OPAQUE_OPERAND(OpenExistentialMetatype)
  NO_OPAQUE_OPERAND(OpenExistentialRef)
  NO_OPAQUE_OPERAND(OpenPackElement)
  NO_OPAQUE_OPERAND(PackPackIndex)
  NO_OPAQUE_OPERAND(PointerToAddress)
  NO_OPAQUE_OPERAND(ProjectBox)
  NO_OPAQUE_OPERAND(ProjectExistentialBox)
  NO_OPAQUE_OPERAND(RawPointerToRef)
  NO_OPAQUE_OPERAND(RebindMemory)
  NO_OPAQUE_OPERAND(RefElementAddr)
  NO_OPAQUE_OPERAND(RefTailAddr)
  NO_OPAQUE_OPERAND(RefToUnmanaged)
  NO_OPAQUE_OPERAND(RefToUnowned)
  NO_OPAQUE_OPERAND(StrongCopyUnmanagedValue)
  NO_OPAQUE_OPERAND(SuperMethod)
  NO_OPAQUE_OPERAND(SwitchValue)
  NO_OPAQUE_OPERAND(ThickToObjCMetatype)
  NO_OPAQUE_OPERAND(ThinToThickFunction)
  NO_OPAQUE_OPERAND(Thunk)
  NO_OPAQUE_OPERAND(UnmanagedToRef)
  NO_OPAQUE_OPERAND(UnownedToRef)
  NO_OPAQUE_OPERAND(Upcast)
  NO_OPAQUE_OPERAND(ValueToBridgeObject)

  // Not valid in OSSA.
  NO_OPAQUE_OPERAND(ReleaseValue)
  NO_OPAQUE_OPERAND(ReleaseValueAddr)
  NO_OPAQUE_OPERAND(RetainValue)
  NO_OPAQUE_OPERAND(RetainValueAddr)
  NO_OPAQUE_OPERAND(StrongRelease)
  NO_OPAQUE_OPERAND(StrongRetain)
  NO_OPAQUE_OPERAND(StrongRetainUnowned)
  NO_OPAQUE_OPERAND(UnownedRelease)
  NO_OPAQUE_OPERAND(UnownedRetain)

  // Only valid in static initializers or after this pass.
  NO_OPAQUE_OPERAND(DeallocPackMetadata)
  NO_OPAQUE_OPERAND(Object)
  NO_OPAQUE_OPERAND(TupleAddrConstructor)
  NO_OPAQUE_OPERAND(Vector)

  // Removed before this pass in the default pipeline.
  NO_OPAQUE_OPERAND(Assign)
  NO_OPAQUE_OPERAND(AssignOrInit)
  NO_OPAQUE_OPERAND(Diagnose)
  NO_OPAQUE_OPERAND(EndFormalScope)

  // Can see an opaque operand, but has no rewrite yet. This lists known gaps
  // only: a new instruction needs a rewrite, or a NO_OPAQUE_OPERAND entry
  // with a reason if none of its operands can be opaque.
  UNIMPLEMENTED_OPAQUE_OPERAND(AutoreleaseValue)
  UNIMPLEMENTED_OPAQUE_OPERAND(BeginCOWMutation)
  UNIMPLEMENTED_OPAQUE_OPERAND(BeginDeallocRef)
  UNIMPLEMENTED_OPAQUE_OPERAND(BorrowedFrom)
  UNIMPLEMENTED_OPAQUE_OPERAND(DropDeinit)
  UNIMPLEMENTED_OPAQUE_OPERAND(EndCOWMutation)
  UNIMPLEMENTED_OPAQUE_OPERAND(EndInitLetRef)
  UNIMPLEMENTED_OPAQUE_OPERAND(ExtractExecutor)
  UNIMPLEMENTED_OPAQUE_OPERAND(HopToExecutor)
  UNIMPLEMENTED_OPAQUE_OPERAND(InitExistentialRef)
  UNIMPLEMENTED_OPAQUE_OPERAND(RefToBridgeObject)
  UNIMPLEMENTED_OPAQUE_OPERAND(RefToRawPointer)
  UNIMPLEMENTED_OPAQUE_OPERAND(SelectEnumAddr)
  UNIMPLEMENTED_OPAQUE_OPERAND(StoreUnowned)
  UNIMPLEMENTED_OPAQUE_OPERAND(StoreWeak)
  UNIMPLEMENTED_OPAQUE_OPERAND(UncheckedRefCast)
  UNIMPLEMENTED_OPAQUE_OPERAND(UnmanagedAutoreleaseValue)
  UNIMPLEMENTED_OPAQUE_OPERAND(UnmanagedReleaseValue)
  UNIMPLEMENTED_OPAQUE_OPERAND(UnmanagedRetainValue)
  UNIMPLEMENTED_OPAQUE_OPERAND(UnownedCopyValue)
  UNIMPLEMENTED_OPAQUE_OPERAND(WeakCopyValue)

#undef NO_OPAQUE_OPERAND
#undef UNIMPLEMENTED_OPAQUE_OPERAND
};
} // end anonymous namespace

void UseRewriter::rewriteDestructure(SILInstruction *destructure) {
  for (auto result : destructure->getResults()) {
    AddressMaterialization addrMat(pass, result, builder);
    SILValue extractAddr = addrMat.materializeDefProjection(result);
    if (result->getType().isAddressOnly(*pass.function)) {
      assert(use == getProjectedDefOperand(result));
      markRewritten(result, extractAddr);
    } else {
      assert(!pass.valueStorageMap.contains(result));
      auto guaranteed = !result->getType().isTrivial(*pass.function) &&
                        destructure->getOperand(0)->getOwnershipKind() ==
                            OwnershipKind::Guaranteed;
      SILValue loadElement;
      if (guaranteed) {
        loadElement =
            builder.emitLoadBorrowOperation(destructure->getLoc(), extractAddr);
      } else {
        loadElement = builder.createTrivialLoadOr(
            destructure->getLoc(), extractAddr, LoadOwnershipQualifier::Take);
      }
      result->replaceAllUsesWith(loadElement);
      if (guaranteed) {
        emitEndBorrowsAtEnclosingGuaranteedBoundary(
            loadElement, destructure->getOperand(0), pass);
      }
    }
  }
}

static void markStorageLexical(SILValue address) {
  SILValue base = getAccessBase(address);
  while (auto *initExistential = dyn_cast_or_null<InitExistentialAddrInst>(base))
    base = getAccessBase(initExistential->getOperand());

  if (base) {
    if (auto *allocStack = dyn_cast<AllocStackInst>(base)) {
      allocStack->setIsLexical();
      return;
    }
    // Function arguments are inherently lexical.
    if (isa<SILFunctionArgument>(base))
      return;
  }

  SWIFT_ASSERT_ONLY(address->dump());
  llvm_unreachable("^^^ unknown lexical address producer");
}

template <typename Introducer>
void UseRewriter::visitLifetimeIntroducer(Introducer *introducer) {
  assert(use == getProjectedDefOperand(introducer));

  // Mark the value as rewritten and use the operand's storage.
  auto address = pass.valueStorageMap.getStorage(use->get()).storageAddress;
  markRewritten(introducer, address);

  // Lifetime introducers are irrelevant unless they are marked lexical.
  if (introducer->isLexical())
    markStorageLexical(address);
}

void UseRewriter::visitBeginBorrowInst(BeginBorrowInst *borrow) {
  visitLifetimeIntroducer(borrow);
}

void UseRewriter::visitMoveValueInst(MoveValueInst *mvi) {
  SILValue srcAddr = pass.valueStorageMap.getStorage(use->get()).storageAddress;
  SILValue destAddr = srcAddr;
  if (!pass.valueStorageMap.getStorage(mvi).isDefProjection) {
    AddressMaterialization addrMat(pass, mvi, builder);
    destAddr = addrMat.materializeAddress(mvi);
    builder.createCopyAddr(mvi->getLoc(), srcAddr, destAddr, IsTake,
                           IsInitialization);
  }
  markRewritten(mvi, destAddr);
  if (mvi->isLexical())
    markStorageLexical(destAddr);
}

// Opening an opaque existential. Rewrite the opened existentials here on
// the use-side because it may produce either loadable or address-only
// types.
void UseRewriter::visitOpenExistentialValueInst(
    OpenExistentialValueInst *openExistential) {
  assert(use == getReusedStorageOperand(openExistential));
  SILValue srcAddr = pass.valueStorageMap.getStorage(use->get()).storageAddress;

  // Replace the module's openedArchetypesDef
  pass.getModule()->willDeleteInstruction(openExistential);

  // Mutable access is always by address.
  auto *openAddr = builder.createOpenExistentialAddr(
      openExistential->getLoc(), srcAddr,
      openExistential->getType().getAddressType(),
      OpenedExistentialAccess::Immutable);

  openExistential->replaceAllTypeDependentUsesWith(openAddr);
  markRewritten(openExistential, openAddr);
}

void UseRewriter::rewriteStore(SILValue srcVal, SILValue destAddr,
                               IsInitialization_t isInit) {
  assert(use->get() == srcVal);
  auto *storeInst = use->getUser();
  auto loc = storeInst->getLoc();

  ValueStorage &storage = pass.valueStorageMap.getStorage(srcVal);
  SILValue srcAddr = storage.storageAddress;

  IsTake_t isTake = getMoveKind(srcVal->getType(), pass.function);
  if (auto *copy = dyn_cast<CopyValueInst>(srcVal)) {
    if (storage.isDefProjection) {
      SILValue copySrcAddr =
          pass.valueStorageMap.getStorage(copy->getOperand()).storageAddress;
      assert(srcAddr == copySrcAddr && "folded copy should borrow storage");
      (void)copySrcAddr;
      isTake = IsNotTake;
    }
  }
  SILBuilderWithScope::insertAfter(storeInst, [&](auto &builder) {
    builder.createCopyAddr(loc, srcAddr, destAddr, isTake, isInit);
  });
  storeInst->eraseFromParent();
}

// If the source is a copy that projects storage from its def, then the copy
// semantics are handled here (by omitting the [take] flag from copy_addr).
void UseRewriter::visitStoreInst(StoreInst *storeInst) {
  IsInitialization_t isInit;
  auto qualifier = storeInst->getOwnershipQualifier();
  if (qualifier == StoreOwnershipQualifier::Init)
    isInit = IsInitialization;
  else {
    assert(qualifier == StoreOwnershipQualifier::Assign ||
           qualifier == StoreOwnershipQualifier::Trivial);
    isInit = IsNotInitialization;
  }
  rewriteStore(storeInst->getSrc(), storeInst->getDest(), isInit);
}

/// Emit end_borrows for a an incomplete BorrowedValue with only nonlifetime
/// ending uses. This function inserts end_borrows on the lifetime boundary.
static void emitEndBorrows(SILValue value, AddressLoweringState &pass) {
  assert(BorrowedValue(value));

  // Place end_borrows that cover the load_borrow uses. It is not necessary to
  // cover the outer borrow scope of the extract's operand. If a lexical
  // borrow scope exists for the outer value, which is now in memory, then
  // its alloc_stack will be marked lexical, and the in-memory values will be
  // kept alive until the end of the outer scope.
  SmallVector<Operand *, 4> usePoints;
  findInnerTransitiveGuaranteedUses(value, &usePoints);

  SmallVector<SILBasicBlock *, 4> discoveredBlocks;
  SSAPrunedLiveness liveness(value->getFunction(), &discoveredBlocks);
  liveness.initializeDef(value);
  for (auto *use : usePoints) {
    assert(!use->isLifetimeEnding() || isa<EndBorrowInst>(use->getUser()));
    liveness.updateForUse(use->getUser(), /*lifetimeEnding*/ false);
  }
  PrunedLivenessBoundary guaranteedBoundary;
  liveness.computeBoundary(guaranteedBoundary);
  guaranteedBoundary.visitInsertionPoints(
      [&](SILBasicBlock::iterator insertPt) {
        pass.getBuilder(insertPt).createEndBorrow(pass.genLoc(), value);
      });
}

/// Emit end_borrows at the lifetime ends of the guaranteed value which
/// encloses \p enclosingValue.
///
/// precondition: \p enclosingValue must be of opaque type
static void
emitEndBorrowsAtEnclosingGuaranteedBoundary(SILValue lifetimeToEnd,
                                            SILValue enclosingValue,
                                            AddressLoweringState &pass) {
  /// It's necessary that enclosingValue be of opaque type.  In practice, this
  /// is the only situation in which AddressLowering needs to create a borrow
  /// scope corresponding to some guaranteed value: the enclosingValue is the
  /// opaque value that AddressLowering is rewriting.
  ///
  /// It's required in order to ensure that no introducer of enclosingValue has
  /// a phi scope-ending use.  That enables just visiting the local scope ending
  /// uses.
  ///
  /// Given: enclosingValue is opaque.
  ///
  /// Then every introducer is opaque.  In fact every introducer's type is some
  /// aggregate in which enclosingValue's type appears.  The reason is that
  /// representation-changing forwarding guaranteed operations are not allowed
  /// on opaque values.  (See SIL.rst, Forwarding Address-Only Values).
  ///
  /// Thus no introducer is reborrowed.  For suppose that some introducer were
  /// reborrowed.  Then it would appear as an operand of some phi with
  /// guaranteed ownership. And that phi would be of opaque type. But that's
  /// invalid! (See SILVerifier::visitSILPhiArgument.)
  assert(enclosingValue->getType().isAddressOnly(*pass.function));
  TinyPtrVector<SILValue> introducers;
  visitBorrowIntroducers(enclosingValue, [&](SILValue introducer) {
    introducers.push_back(introducer);
    return true;
  });
  /// Since aggregating instructions (struct, tuple, enum) change
  /// representation, there can only be a single introducer.
  assert(introducers.size() == 1);
  auto introducer = introducers[0];
  assert(introducer->getType().isAddressOnly(*pass.function));
  auto borrow = BorrowedValue(introducer);
  borrow.visitLocalScopeEndingUses([&](Operand *use) {
    assert(!PhiOperand(use));
    pass.getBuilder(use->getUser()->getIterator())
        .createEndBorrow(pass.genLoc(), lifetimeToEnd);
    return true;
  });
}

// Extract from an opaque struct or tuple.
void UseRewriter::emitExtract(SingleValueInstruction *extractInst) {
  AddressMaterialization addrMat(pass, extractInst, builder);
  SILValue extractAddr = addrMat.materializeDefProjection(extractInst);

  if (extractInst->getType().isAddressOnly(*pass.function)) {
    assert(use == getProjectedDefOperand(extractInst));
    markRewritten(extractInst, extractAddr);
    return;
  }
  auto replaceUsesWithLoad = [&](SingleValueInstruction *oldInst,
                                 SILValue load) {
    oldInst->replaceAllUsesWith(load);
    pass.deleter.forceDelete(oldInst);
  };
  auto loc = extractInst->getLoc();
  if (extractInst->getType().isTrivial(*pass.function)) {
    auto *load =
        builder.createLoad(loc, extractAddr, LoadOwnershipQualifier::Trivial);
    replaceUsesWithLoad(extractInst, load);
    return;
  }
  if (Operand *use = extractInst->getSingleUse()) {
    if (auto *copy = dyn_cast<CopyValueInst>(use->getUser())) {
      auto *load =
          builder.createLoad(loc, extractAddr, LoadOwnershipQualifier::Copy);
      replaceUsesWithLoad(copy, load);
      return;
    }
  }
  SILValue loadElement =
      builder.emitLoadBorrowOperation(extractInst->getLoc(), extractAddr);
  replaceUsesWithLoad(extractInst, loadElement);
  // End the borrow at the load_borrow's liveness boundary.
  emitEndBorrows(loadElement, pass);
}

void UseRewriter::visitStructExtractInst(StructExtractInst *extractInst) {
  emitExtract(extractInst);
}

// Extract from an opaque tuple.
void UseRewriter::visitTupleExtractInst(TupleExtractInst *extractInst) {
  emitExtract(extractInst);
}

void UseRewriter::visitTuplePackExtractInst(TuplePackExtractInst *extractInst) {
  emitExtract(extractInst);
}

// Rewrite switch_enum to switch_enum_addr. All associated block arguments are
// removed.
void UseRewriter::visitSwitchEnumInst(SwitchEnumInst * switchEnum) {
  SILValue enumVal = switchEnum->getOperand();
  assert(use->get() == enumVal);

  SILValue enumAddr = pass.getMaterializedAddress(enumVal);
  auto loc = switchEnum->getLoc();
  bool borrowed = enumVal->getOwnershipKind() == OwnershipKind::Guaranteed;
  bool borrowIntoScratch =
      borrowed && UncheckedEnumDataAddrInstBase::isDestructive(
                      enumVal->getType().getEnumDecl(),
                      pass.function);

  BeginAccessInst *access = nullptr;
  if (borrowed && enumVal->getType().isMoveOnly()) {
    access = pass.getBuilder(switchEnum->getIterator())
                 .createBeginAccess(loc, enumAddr, SILAccessKind::Read,
                                    SILAccessEnforcement::Static,
                                    /*noNestedConflict=*/true,
                                    /*fromBuiltin=*/false);
    enumAddr = access;
  }

  auto createCaseLoad = [&](SILBuilder &caseBuilder, SILValue addr) {
    if (borrowed && !addr->getType().isTrivial(*pass.function))
      return caseBuilder.emitLoadBorrowOperation(loc, addr);
    return SILValue(caseBuilder.createTrivialLoadOr(
        loc, addr, LoadOwnershipQualifier::Take));
  };

  SmallPtrSet<SILInstruction *, 8> enumScopeEnds;
  if (borrowed) {
    visitBorrowIntroducers(enumVal, [&](SILValue introducer) {
      auto borrow = BorrowedValue(introducer);
      if (borrow.isLocalScope()) {
        borrow.visitLocalScopeEndingUses([&](Operand *scopeEnd) {
          enumScopeEnds.insert(scopeEnd->getUser());
          return true;
        });
      }
      return true;
    });
  }

  // Visit each point where the enum's borrow ends within a case, or where
  // control leaves the case.
  auto visitCaseExits = [&](SILBasicBlock *caseBB,
                            llvm::function_ref<void(SILBuilder &)> visit) {
    BasicBlockWorklist worklist(caseBB);
    while (SILBasicBlock *block = worklist.pop()) {
      auto scopeEnd = llvm::find_if(*block, [&](SILInstruction &inst) {
        return enumScopeEnds.contains(&inst);
      });
      if (scopeEnd != block->end()) {
        SILBuilder builder = pass.getBuilder(scopeEnd);
        visit(builder);
        continue;
      }
      SILBasicBlock *succ = block->getSingleSuccessorBlock();
      if (block->getNumSuccessors() == 0 ||
          (succ && !pass.domInfo->properlyDominates(caseBB, succ))) {
        SILBuilder builder = pass.getBuilder(block->back().getIterator());
        visit(builder);
        continue;
      }
      for (SILBasicBlock *next : block->getSuccessorBlocks())
        worklist.pushIfNotVisited(next);
    }
  };

  // The move-only checker relies on a payload's borrow ending at the case
  // exits when it removes copies of the payload.
  auto endCaseBorrow = [&](SILValue caseBorrow) {
    if (!borrowed)
      return;
    visitCaseExits(caseBorrow->getParentBlock(), [&](SILBuilder &builder) {
      builder.createEndBorrow(pass.genLoc(), caseBorrow);
    });
  };

  auto rewriteCase = [&](EnumElementDecl *caseDecl, SILBasicBlock *caseBB) {
    // Nothing to do for unused case payloads.
    if (caseBB->getArguments().size() == 0)
      return;

    assert(caseBB->getArguments().size() == 1);
    SILArgument *caseArg = caseBB->getArgument(0);

    assert(&switchEnum->getOperandRef() == getReusedStorageOperand(caseArg));
    assert(caseDecl->hasAssociatedValues() && "caseBB has a payload argument");

    SILBuilder caseBuilder = pass.getBuilder(caseBB->begin());
    SILValue caseAddr;
    if (borrowIntoScratch) {
      auto *scratch = caseBuilder.createAllocStack(
          pass.genLoc(), enumAddr->getType().getObjectType());
      pass.enumScratchAllocs.push_back(scratch);
      caseAddr = caseBuilder.createUncheckedBorrowEnumDataAddr(
          loc, enumAddr, scratch, caseDecl);
    } else {
      // A consuming switch over a non-Copyable enum consumes the entire enum in
      // each case. Enter a deinit access for the case, as for an owned
      // unchecked_enum_data.
      SILValue caseEnumAddr = enumAddr;
      if (!borrowed && enumAddr->getType().isMoveOnly(/*orWrapped*/ false)) {
        auto *deinitAccess = caseBuilder.createBeginAccess(
            loc, enumAddr, SILAccessKind::Deinit, SILAccessEnforcement::Static,
            /*noNestedConflict*/ true, /*fromBuiltin*/ false);
        pass.enumDeinitAccesses.push_back(deinitAccess);
        caseEnumAddr = deinitAccess;
      }
      caseAddr = caseBuilder.createUncheckedEnumDataAddrForTake(
          loc, caseEnumAddr, caseDecl);
    }
    SILValue caseLoad = createCaseLoad(caseBuilder, caseAddr);
    caseArg->replaceAllUsesWith(caseLoad);
    if (caseArg->getType().isAddressOnly(*pass.function)) {
      // Remap caseArg to the new dummy load which will be deleted during
      // deleteRewrittenInstructions.
      pass.valueStorageMap.replaceValue(caseArg, caseLoad);
      markRewritten(caseLoad, caseAddr);
      // emitEndBorrowsAtEnclosingGuaranteedBoundary ends borrows of
      // destructured payload elements where the dummy load's borrow ends.
      endCaseBorrow(caseLoad);
    } else if (isa<LoadBorrowInst>(caseLoad)) {
      endCaseBorrow(caseLoad);
    }
    caseBB->eraseArgument(0);
  };

  // TODO: The case list does not change. We should be able to avoid copying.
  SmallVector<std::pair<EnumElementDecl *, SILBasicBlock *>, 8> cases;
  SmallVector<ProfileCounter, 8> caseCounters;

  // Collect switch cases for rewriting and remove block arguments.
  for (unsigned caseIdx : range(switchEnum->getNumCases())) {
    auto caseDeclAndBB = switchEnum->getCase(caseIdx);
    EnumElementDecl *caseDecl = caseDeclAndBB.first;
    SILBasicBlock *caseBB = caseDeclAndBB.second;

    cases.push_back(caseDeclAndBB);
    caseCounters.push_back(switchEnum->getCaseCount(caseIdx));

    rewriteCase(caseDecl, caseBB);
  }
  SILBasicBlock *defaultBB = nullptr;
  auto defaultCounter = ProfileCounter();
  if (switchEnum->hasDefault()) {
    defaultBB = switchEnum->getDefaultBB();
    defaultCounter = switchEnum->getDefaultCount();
    if (auto defaultDecl = switchEnum->getUniqueCaseForDefault()) {
      rewriteCase(defaultDecl.get(), defaultBB);
    } else {
      assert(defaultBB->getArguments().size() == 1);
      SILArgument *arg = defaultBB->getArgument(0);
      assert(arg->getType().isAddressOnly(*pass.function));
      auto builder = pass.getBuilder(defaultBB->begin());
      auto addr = enumAddr;
      SILValue load = createCaseLoad(builder, addr);
      // Remap arg to the new dummy load which will be deleted during
      // deleteRewrittenInstructions.
      arg->replaceAllUsesWith(load);
      pass.valueStorageMap.replaceValue(arg, load);
      markRewritten(load, addr);
      endCaseBorrow(load);
      defaultBB->eraseArgument(0);
    }
  }
  if (access) {
    SmallPtrSet<SILBasicBlock *, 8> caseBlocks;
    for (SILBasicBlock *caseBB : switchEnum->getSuccessorBlocks()) {
      if (!caseBlocks.insert(caseBB).second)
        continue;
      visitCaseExits(caseBB, [&](SILBuilder &builder) {
        builder.createEndAccess(pass.genLoc(), access, /*aborted=*/false);
      });
    }
  }
  auto builder = pass.getTermBuilder(switchEnum);
  pass.deleter.forceDelete(switchEnum);
  builder.createSwitchEnumAddr(loc, enumAddr, defaultBB, cases,
                               ArrayRef<ProfileCounter>(caseCounters),
                               defaultCounter);
}

void UseRewriter::visitCheckedCastBranchInst(CheckedCastBranchInst *ccb) {
  CheckedCastBrRewriter(ccb, pass).rewrite();
}

void UseRewriter::visitUncheckedEnumDataInst(
    UncheckedEnumDataInst *enumDataInst) {
  assert(use == getReusedStorageOperand(enumDataInst));

  assert(enumDataInst->getOwnershipKind() != OwnershipKind::Guaranteed);

  SILValue srcAddr =
      pass.valueStorageMap.getStorage(use->get()).storageAddress;

  auto loc = enumDataInst->getLoc();
  auto elt = enumDataInst->getElement();
  auto destTy = enumDataInst->getType().getAddressType();

  // An owned unchecked_enum_data consumes the whole enum. Start a
  // deinit access to properly record this for the move checker
  // (only for noncopyable enums).
  if (srcAddr->getType().isMoveOnly(/*orWrapped*/ false)) {
    auto *access = builder.createBeginAccess(
        loc, srcAddr, SILAccessKind::Deinit, SILAccessEnforcement::Static,
        /*noNestedConflict*/ true, /*fromBuiltin*/ false);
    pass.enumDeinitAccesses.push_back(access);
    srcAddr = access;
  }

  auto *enumAddrInst =
      builder.createUncheckedEnumDataAddrForTake(loc, srcAddr, elt, destTy);

  if (!enumDataInst->getType().isAddressOnly(*pass.function)) {
    auto *load = builder.createTrivialLoadOr(loc, enumAddrInst,
                                             LoadOwnershipQualifier::Take);
    enumDataInst->replaceAllUsesWith(load);
    pass.deleter.forceDelete(enumDataInst);
    return;
  }
  markRewritten(enumDataInst, enumAddrInst);
}

//===----------------------------------------------------------------------===//
//                                DefRewriter
//
// Rewrite opaque value definitions in forward order--defs are after uses.
//===----------------------------------------------------------------------===//

namespace {
class DefRewriter {
  AddressLoweringState &pass;

  SILBuilder builder;
  AddressMaterialization addrMat;

  ValueStorage &storage;

  explicit DefRewriter(AddressLoweringState &pass, SILValue value,
                       SILBuilder builder, SILValue projectedValue)
      : pass(pass), builder(builder), addrMat(pass, projectedValue, builder),
        storage(pass.valueStorageMap.getStorage(value)) {
    assert(!storage.isRewritten);
  }

public:
  static void rewriteValue(SILValue value, AddressLoweringState &pass) {
    if (auto *inst = value->getDefiningInstruction()) {
      auto builder = pass.getBuilder(inst->getIterator());
      DefRewriter(pass, value, builder, value).visit(inst);
    } else {
      // function args are already rewritten.
      auto *blockArg = cast<SILPhiArgument>(value);
      auto insertPt = blockArg->getParent()->begin();
      auto builder = pass.getBuilder(insertPt);
      DefRewriter(pass, value, builder, blockArg).rewriteArg(blockArg);
    }
  }

protected:
  // Set the storage address for an opaque block arg and mark it rewritten.
  void rewriteArg(SILPhiArgument *arg) {
    if (auto *tai =
            dyn_cast_or_null<TryApplyInst>(arg->getTerminatorForResult())) {
      CallArgRewriter(tai, pass).rewriteArguments();
      ApplyRewriter(tai, pass).convertApplyWithIndirectResults();
      return;
    } else if (auto *ccbi = dyn_cast_or_null<CheckedCastBranchInst>(
                   arg->getTerminatorForResult())) {
      CheckedCastBrRewriter(ccbi, pass).rewrite();
      return;
    }
    LLVM_DEBUG(llvm::dbgs() << "REWRITE ARG "; arg->dump());
    if (storage.storageAddress)
      LLVM_DEBUG(llvm::dbgs() << "  STORAGE "; storage.storageAddress->dump());
    storage.storageAddress = addrMat.materializeAddress(arg);
  }

  void beforeVisit(SILInstruction *inst) {
    LLVM_DEBUG(llvm::dbgs() << "REWRITE DEF "; inst->dump());
    if (storage.storageAddress)
      LLVM_DEBUG(llvm::dbgs() << "  STORAGE "; storage.storageAddress->dump());
  }

  void visit(SILInstruction *inst) {
    beforeVisit(inst);
    switch (inst->getKind()) {
#define INST(CLASS, PARENT)                                                    \
  case SILInstructionKind::CLASS:                                              \
    return visit##CLASS(cast<CLASS>(inst));
#include "swift/SIL/SILNodes.def"
    }
  }

  void unexpectedOpaqueDef(SILInstruction *inst) {
    inst->dump();
    llvm::report_fatal_error("^^^ Unexpected opaque value def.");
  }

  void opaqueDefNotRewrittenByUse(SILInstruction *inst) {
    inst->dump();
    llvm::report_fatal_error(
        "^^^ Opaque value def should have been rewritten with its operand.");
  }

  void unimplementedOpaqueDef(SILInstruction *inst) {
    inst->dump();
    llvm::report_fatal_error("^^^ Unimplemented opaque value def.");
  }

  void visitApplyInst(ApplyInst *applyInst) {
    // Completely rewrite the apply instruction, handling any remaining
    // (loadable) indirect parameters, allocating memory for indirect
    // results, and generating a new apply instruction.
    CallArgRewriter(applyInst, pass).rewriteArguments();
    ApplyRewriter(applyInst, pass).convertApplyWithIndirectResults();
  }

  // Storing through a view of the result's storage keeps MemoryLifetimeVerifier
  // from tracking it, which an unowned or guaranteed result needs because
  // nothing destroys it.
  void rewriteOpaqueUncheckedCastDef(SingleValueInstruction *uncheckedCast) {
    SILValue srcVal = uncheckedCast->getOperand(0);
    assert(!srcVal->getType().isAddressOnly(*pass.function) &&
           "opaque operand should share storage via getReusedStorageOperand");

    addrMat.materializeAddress(uncheckedCast);
    SILValue destAddr = storage.storageAddress;
    auto loc = uncheckedCast->getLoc();
    SILValue srcView = builder.createUncheckedAddrCast(
        loc, destAddr, srcVal->getType().getAddressType());
    if (srcVal->getType().isTrivial(*pass.function)) {
      builder.createStore(loc, srcVal, srcView,
                          StoreOwnershipQualifier::Trivial);
    } else {
      // Store a bitwise copy of a source that the cast does not consume.
      if (!uncheckedCast->getOperandRef(0).isLifetimeEnding()) {
        srcVal = builder.createUncheckedOwnershipConversion(
            loc, srcVal, OwnershipKind::Owned);
      }
      builder.createStore(loc, srcVal, srcView, StoreOwnershipQualifier::Init);
    }
    storage.markRewritten();
  }

  void visitUncheckedBitwiseCastInst(UncheckedBitwiseCastInst *uncheckedCast) {
    rewriteOpaqueUncheckedCastDef(uncheckedCast);
  }

  void visitUncheckedValueCastInst(UncheckedValueCastInst *uncheckedCast) {
    rewriteOpaqueUncheckedCastDef(uncheckedCast);
  }

  void visitBeginApplyInst(BeginApplyInst *bai) {
    CallArgRewriter(bai, pass).rewriteArguments();
    ApplyRewriter(bai, pass).convertBeginApplyWithOpaqueYield();
  }

  void visitBuiltinInst(BuiltinInst *bi) {
    switch (classifyOpaqueBuiltin(bi)) {
    case OpaqueBuiltinKind::ZeroInitializer: {
      // Value-form `builtin "zeroInitializer"() : $T` with an opaque T.
      assert(bi->getNumOperands() == 0 &&
             "address-form zeroInitializer should not appear as an opaque def");
      addrMat.materializeAddress(bi);
      SILValue destAddr = storage.storageAddress;
      builder.createZeroInitAddr(bi->getLoc(), destAddr);
      storage.markRewritten();
      break;
    }
    case OpaqueBuiltinKind::TaskRunInline: {
      addrMat.materializeAddress(bi);
      SmallVector<SILValue, 2> newArgs = {storage.storageAddress};
      llvm::append_range(newArgs, bi->getArguments());
      auto &astCtx = pass.getModule()->getASTContext();
      builder.createBuiltin(bi->getLoc(), bi->getName(),
                            SILType::getEmptyTupleType(astCtx),
                            bi->getSubstitutions(), newArgs);
      storage.markRewritten();
      break;
    }
    case OpaqueBuiltinKind::PolymorphicBinary: {
      // Rewrite the value-form (with already address-converted operands,
      // see UseRewriter::visitBuiltinInst above):
      //   %result = builtin "generic_add"<T>(%0 : $*T, %1 : $*T) : $T
      // into the address-form that non-opaque-values SILGen already emits:
      //   builtin "generic_add"<T>(%dest : $*T, %0 : $*T, %1 : $*T) : $()
      addrMat.materializeAddress(bi);
      SILValue destAddr = storage.storageAddress;
      SmallVector<SILValue, 4> newArgs;
      newArgs.push_back(destAddr);
      for (SILValue arg : bi->getArguments()) {
        // A polymorphic builtin is typed <T> (T, T) -> T, so an opaque result
        // means opaque operands, which the UseRewriter has already given
        // addresses. However, nothing enforces that on parsed SIL, and mixing
        // a value operand into the address form below would go unnoticed.
        assert(arg->getType().isAddress() &&
               "polymorphic builtin operand should already be rewritten");
        newArgs.push_back(arg);
      }
      auto &astCtx = pass.getModule()->getASTContext();
      builder.createBuiltin(bi->getLoc(), bi->getName(),
                            SILType::getEmptyTupleType(astCtx),
                            bi->getSubstitutions(), newArgs);
      storage.markRewritten();
      break;
    }
    case OpaqueBuiltinKind::NeverOpaque:
    case OpaqueBuiltinKind::OperandsByAddress:
    case OpaqueBuiltinKind::AddressOfBorrow:
    case OpaqueBuiltinKind::UnprotectedAddressOfBorrow:
      return unexpectedOpaqueDef(bi);
    case OpaqueBuiltinKind::Unimplemented:
      return unimplementedOpaqueDef(bi);
    }
  }

  void visitDereferenceBorrowInst(DereferenceBorrowInst *dbi) {
    auto *addr = builder.createDereferenceAddrBorrow(dbi->getLoc(), dbi->getOperand());
    pass.valueStorageMap.setStorageAddress(dbi, addr);
  }

  void visitMakeAddrBorrowInst(MakeAddrBorrowInst *mabi) {
    SILValue destAddr = addrMat.materializeAddress(mabi);
    builder.createInitBorrowAddr(mabi->getLoc(), destAddr, mabi->getOperand());
    storage.markRewritten();
  }

  // Rewrite the apply for an indirect result.
  void visitDestructureTupleInst(DestructureTupleInst *destructure) {
    SILValue srcVal = destructure->getOperand();
    assert(isPseudoCallResult(srcVal) && "destructure use should be rewritten");

    FullApplySite apply;
    if (auto *applyInst = dyn_cast<ApplyInst>(srcVal)) {
      apply = FullApplySite::isa(applyInst);
    } else {
      auto *termInst =
          SILArgument::isTerminatorResult(srcVal)->getTerminatorForResult();
      apply = FullApplySite::isa(termInst);
    }
    CallArgRewriter(apply, pass).rewriteArguments();
    ApplyRewriter(apply, pass).convertApplyWithIndirectResults();
  }

  // Define an opaque enum value.
  void visitEnumInst(EnumInst *enumInst) {
    AddressMaterialization addrMat(pass, enumInst, builder);
    if (enumInst->hasOperand()) {
      // Handle operands here because loadable operands must also be copied.
      addrMat.initializeComposingUse(&enumInst->getOperandRef());
    }
    SILValue enumAddr = addrMat.materializeAddress(enumInst);

    builder.createInjectEnumAddr(enumInst->getLoc(), enumAddr,
                                 enumInst->getElement());
  }

  // Define an existential.
  void visitInitExistentialValueInst(
      InitExistentialValueInst *initExistentialValue) {

    AddressMaterialization addrMat(pass, initExistentialValue, builder);
    // Initialize memory for the operand which may be opaque or loadable.
    addrMat.initializeComposingUse(&initExistentialValue->getOperandRef());
  }

  void visitOpenExistentialBoxValueInst(
      OpenExistentialBoxValueInst *openExistentialBoxValue) {
    // Replace the module's openedArchetypesDef
    pass.getModule()->willDeleteInstruction(openExistentialBoxValue);

    auto *openAddr = builder.createOpenExistentialBox(
        openExistentialBoxValue->getLoc(),
        openExistentialBoxValue->getOperand(),
        openExistentialBoxValue->getType().getAddressType());

    openExistentialBoxValue->replaceAllTypeDependentUsesWith(openAddr);
    pass.valueStorageMap.setStorageAddress(openExistentialBoxValue, openAddr);
  }

  // Load an opaque value.
  void visitLoadInst(LoadInst *loadInst) {
    SILValue addr = addrMat.materializeAddress(loadInst);
    IsTake_t isTake;
    if (loadInst->getOwnershipQualifier() == LoadOwnershipQualifier::Take)
      isTake = IsTake;
    else {
      assert(
          loadInst->getOwnershipQualifier() == LoadOwnershipQualifier::Copy ||
          loadInst->getOwnershipQualifier() == LoadOwnershipQualifier::Trivial);
      isTake = IsNotTake;
    }
    // Dummy loads are already mapped to their storage address.
    if (addr != loadInst->getOperand()) {
      builder.createCopyAddr(loadInst->getLoc(), loadInst->getOperand(), addr,
                             isTake, IsInitialization);
    }
  }

  void visitLoadBorrowInst(LoadBorrowInst *lbi) {
    pass.valueStorageMap.setStorageAddress(lbi, lbi->getAddress());
  }

  // Define an opaque struct.
  void visitStructInst(StructInst *structInst) {
    // For each element, initialize the operand's memory. Some struct elements
    // may be loadable types.
    for (Operand &operand : structInst->getAllOperands())
      addrMat.initializeComposingUse(&operand);
  }

  // Define an opaque tuple.
  void visitTupleInst(TupleInst *tupleInst) {
    // For each element, initialize the operand's memory. Some tuple elements
    // may be loadable types.
    for (Operand &operand : tupleInst->getAllOperands())
      addrMat.initializeComposingUse(&operand);
  }

  void visitUnconditionalCheckedCastInst(
      UnconditionalCheckedCastInst *uncondCheckedCast) {
    assert(!uncondCheckedCast->getOperand()->getType().isAddressOnly(
        *pass.function));
    assert(uncondCheckedCast->getType().isAddressOnly(*pass.function));

    rewriteUnconditionalCheckedCastInst(uncondCheckedCast, pass);
  }

  void visitUnownedCopyValueInst(UnownedCopyValueInst *uci) {
    auto &storage = pass.valueStorageMap.getStorage(uci);
    auto destAddr = addrMat.recursivelyMaterializeStorage(
        storage, /*intoPhiOperand=*/false);

    builder.createStoreUnowned(uci->getLoc(), uci->getOperand(), destAddr,
                               IsInitialization);
  }

  void visitWeakCopyValueInst(WeakCopyValueInst *wcsvi) {
    auto &storage = pass.valueStorageMap.getStorage(wcsvi);
    auto destAddr = addrMat.recursivelyMaterializeStorage(
        storage, /*intoPhiOperand=*/false);

    builder.createStoreWeak(wcsvi->getLoc(), wcsvi->getOperand(), destAddr,
                            IsInitialization);
  }

#define NO_OPAQUE_RESULT(INST)                                                 \
  void visit##INST##Inst(INST##Inst *inst) { unexpectedOpaqueDef(inst); }
#define REWRITTEN_BY_USE(INST)                                                 \
  void visit##INST##Inst(INST##Inst *inst) { opaqueDefNotRewrittenByUse(inst); }
#define UNIMPLEMENTED_OPAQUE_RESULT(INST)                                      \
  void visit##INST##Inst(INST##Inst *inst) { unimplementedOpaqueDef(inst); }

  // No results. Terminator results are block arguments, see rewriteArg.
#define INST(ID, PARENT)
#define NON_VALUE_INST(ID, NAME, PARENT, MEMBEHAVIOR, MAYRELEASE)              \
  void visit##ID(ID *inst) { unexpectedOpaqueDef(inst); }
#include "swift/SIL/SILNodes.def"

  // Results are addresses.
  NO_OPAQUE_RESULT(AllocPack)
  NO_OPAQUE_RESULT(AllocPackMetadata)
  NO_OPAQUE_RESULT(AllocStack)
  NO_OPAQUE_RESULT(BaseAddrForOffset)
  NO_OPAQUE_RESULT(BeginAccess)
  NO_OPAQUE_RESULT(CopyableToMoveOnlyWrapperAddr)
  NO_OPAQUE_RESULT(DereferenceAddrBorrow)
  NO_OPAQUE_RESULT(DereferenceBorrowAddr)
  NO_OPAQUE_RESULT(GlobalAddr)
  NO_OPAQUE_RESULT(IndexAddr)
  NO_OPAQUE_RESULT(InitEnumDataAddr)
  NO_OPAQUE_RESULT(InitExistentialAddr)
  NO_OPAQUE_RESULT(MoveOnlyWrapperToCopyableAddr)
  NO_OPAQUE_RESULT(OpenExistentialAddr)
  NO_OPAQUE_RESULT(OpenExistentialBox)
  NO_OPAQUE_RESULT(PackElementGet)
  NO_OPAQUE_RESULT(PointerToAddress)
  NO_OPAQUE_RESULT(ProjectBlockStorage)
  NO_OPAQUE_RESULT(ProjectBox)
  NO_OPAQUE_RESULT(ProjectExistentialBox)
  NO_OPAQUE_RESULT(RefElementAddr)
  NO_OPAQUE_RESULT(RefTailAddr)
  NO_OPAQUE_RESULT(StoreBorrow)
  NO_OPAQUE_RESULT(StructElementAddr)
  NO_OPAQUE_RESULT(TailAddr)
  NO_OPAQUE_RESULT(TupleElementAddr)
  NO_OPAQUE_RESULT(TuplePackElementAddr)
  NO_OPAQUE_RESULT(UncheckedAddrCast)
  NO_OPAQUE_RESULT(UncheckedBorrowEnumDataAddr)
  NO_OPAQUE_RESULT(UncheckedInPlaceEnumDataAddr)
  NO_OPAQUE_RESULT(UncheckedTakeEnumDataAddr)
  NO_OPAQUE_RESULT(ValueToAddress)
  NO_OPAQUE_RESULT(VectorBaseAddr)

  // Results are references, boxes, metatypes, functions, or other loadable
  // types.
  NO_OPAQUE_RESULT(AllocBox)
  NO_OPAQUE_RESULT(AllocExistentialBox)
  NO_OPAQUE_RESULT(AllocRef)
  NO_OPAQUE_RESULT(AllocRefDynamic)
  NO_OPAQUE_RESULT(COMMethod)
  NO_OPAQUE_RESULT(ClassMethod)
  NO_OPAQUE_RESULT(ConvertEscapeToNoEscape)
  NO_OPAQUE_RESULT(ConvertFunction)
  NO_OPAQUE_RESULT(CopyBlock)
  NO_OPAQUE_RESULT(CopyBlockWithoutEscaping)
  NO_OPAQUE_RESULT(DifferentiabilityWitnessFunction)
  NO_OPAQUE_RESULT(DifferentiableFunction)
  NO_OPAQUE_RESULT(DifferentiableFunctionExtract)
  NO_OPAQUE_RESULT(DynamicFunctionRef)
  NO_OPAQUE_RESULT(ExistentialMetatype)
  NO_OPAQUE_RESULT(FunctionExtractIsolation)
  NO_OPAQUE_RESULT(FunctionRef)
  NO_OPAQUE_RESULT(GlobalValue)
  NO_OPAQUE_RESULT(ImplicitActorToOpaqueIsolationCast)
  NO_OPAQUE_RESULT(InitBlockStorageHeader)
  NO_OPAQUE_RESULT(InitExistentialMetatype)
  NO_OPAQUE_RESULT(InitExistentialRef)
  NO_OPAQUE_RESULT(KeyPath)
  NO_OPAQUE_RESULT(LinearFunction)
  NO_OPAQUE_RESULT(LinearFunctionExtract)
  NO_OPAQUE_RESULT(MarkUninitialized)
  NO_OPAQUE_RESULT(MarkUnresolvedReferenceBinding)
  NO_OPAQUE_RESULT(Metatype)
  NO_OPAQUE_RESULT(MoveOnlyWrapperToCopyableBox)
  NO_OPAQUE_RESULT(ObjCExistentialMetatypeToObject)
  NO_OPAQUE_RESULT(ObjCMetatypeToObject)
  NO_OPAQUE_RESULT(ObjCMethod)
  NO_OPAQUE_RESULT(ObjCProtocol)
  NO_OPAQUE_RESULT(ObjCSuperMethod)
  NO_OPAQUE_RESULT(ObjCToThickMetatype)
  NO_OPAQUE_RESULT(OpenCOMExistential)
  NO_OPAQUE_RESULT(OpenExistentialMetatype)
  NO_OPAQUE_RESULT(OpenExistentialRef)
  NO_OPAQUE_RESULT(PartialApply)
  NO_OPAQUE_RESULT(PreviousDynamicFunctionRef)
  NO_OPAQUE_RESULT(RefToBridgeObject)
  NO_OPAQUE_RESULT(RefToUnmanaged)
  NO_OPAQUE_RESULT(RefToUnowned)
  NO_OPAQUE_RESULT(SuperMethod)
  NO_OPAQUE_RESULT(ThickToObjCMetatype)
  NO_OPAQUE_RESULT(ThinToThickFunction)
  NO_OPAQUE_RESULT(Thunk)
  NO_OPAQUE_RESULT(TypeValue)
  NO_OPAQUE_RESULT(UnmanagedToRef)
  NO_OPAQUE_RESULT(UnownedToRef)
  NO_OPAQUE_RESULT(Upcast)
  NO_OPAQUE_RESULT(ValueMetatype)
  NO_OPAQUE_RESULT(ValueToBridgeObject)
  NO_OPAQUE_RESULT(WitnessMethod)

  // Results have builtin types.
  NO_OPAQUE_RESULT(AddressToPointer)
  NO_OPAQUE_RESULT(BindMemory)
  NO_OPAQUE_RESULT(BridgeObjectToWord)
  NO_OPAQUE_RESULT(ClassifyBridgeObject)
  NO_OPAQUE_RESULT(DestroyNotEscapedClosure)
  NO_OPAQUE_RESULT(DynamicPackIndex)
  NO_OPAQUE_RESULT(ExtractExecutor)
  NO_OPAQUE_RESULT(FloatLiteral)
  NO_OPAQUE_RESULT(GetAsyncContinuation)
  NO_OPAQUE_RESULT(GetAsyncContinuationAddr)
  NO_OPAQUE_RESULT(HasSymbol)
  NO_OPAQUE_RESULT(IndexRawPointer)
  NO_OPAQUE_RESULT(IntegerLiteral)
  NO_OPAQUE_RESULT(IsUnique)
  NO_OPAQUE_RESULT(OpenPackElement)
  NO_OPAQUE_RESULT(PackLength)
  NO_OPAQUE_RESULT(PackPackIndex)
  NO_OPAQUE_RESULT(RebindMemory)
  NO_OPAQUE_RESULT(RefToRawPointer)
  NO_OPAQUE_RESULT(ScalarPackIndex)
  NO_OPAQUE_RESULT(StringLiteral)

  // Only valid in static initializers.
  NO_OPAQUE_RESULT(Object)
  NO_OPAQUE_RESULT(Vector)

  // Only marks guaranteed phis, which cannot be address-only.
  NO_OPAQUE_RESULT(BorrowedFrom)

  // An address-only result implies an address-only operand.
  REWRITTEN_BY_USE(BeginBorrow)
  REWRITTEN_BY_USE(CopyValue)
  REWRITTEN_BY_USE(CopyableToMoveOnlyWrapperValue)
  REWRITTEN_BY_USE(DestructureStruct)
  REWRITTEN_BY_USE(ExplicitCopyValue)
  REWRITTEN_BY_USE(MakeBorrow)
  REWRITTEN_BY_USE(MarkDependence)
  REWRITTEN_BY_USE(MarkUnresolvedNonCopyableValue)
  REWRITTEN_BY_USE(MoveOnlyWrapperToCopyableValue)
  REWRITTEN_BY_USE(MoveValue)
  REWRITTEN_BY_USE(OpenExistentialValue)
  REWRITTEN_BY_USE(StructExtract)
  REWRITTEN_BY_USE(TupleExtract)
  REWRITTEN_BY_USE(TuplePackExtract)
  REWRITTEN_BY_USE(UncheckedEnumData)
  REWRITTEN_BY_USE(UncheckedOwnership)
  REWRITTEN_BY_USE(UncheckedOwnershipConversion)

  // Can define an opaque result, but has no rewrite yet. This lists known
  // gaps only: a new instruction needs a rewrite, or a NO_OPAQUE_RESULT or
  // REWRITTEN_BY_USE entry with a reason.
  UNIMPLEMENTED_OPAQUE_RESULT(BeginCOWMutation)
  UNIMPLEMENTED_OPAQUE_RESULT(BeginDeallocRef)
  UNIMPLEMENTED_OPAQUE_RESULT(BridgeObjectToRef)
  UNIMPLEMENTED_OPAQUE_RESULT(DropDeinit)
  UNIMPLEMENTED_OPAQUE_RESULT(EndApply)
  UNIMPLEMENTED_OPAQUE_RESULT(EndCOWMutation)
  UNIMPLEMENTED_OPAQUE_RESULT(EndInitLetRef)
  UNIMPLEMENTED_OPAQUE_RESULT(LoadUnowned)
  UNIMPLEMENTED_OPAQUE_RESULT(LoadWeak)
  UNIMPLEMENTED_OPAQUE_RESULT(RawPointerToRef)
  UNIMPLEMENTED_OPAQUE_RESULT(SelectEnum)
  UNIMPLEMENTED_OPAQUE_RESULT(SelectEnumAddr)
  UNIMPLEMENTED_OPAQUE_RESULT(StrongCopyUnmanagedValue)
  UNIMPLEMENTED_OPAQUE_RESULT(StrongCopyUnownedValue)
  UNIMPLEMENTED_OPAQUE_RESULT(StrongCopyWeakValue)
  UNIMPLEMENTED_OPAQUE_RESULT(UncheckedRefCast)
  UNIMPLEMENTED_OPAQUE_RESULT(UncheckedTrivialBitCast)

#undef NO_OPAQUE_RESULT
#undef REWRITTEN_BY_USE
#undef UNIMPLEMENTED_OPAQUE_RESULT
};
} // end anonymous namespace

//===----------------------------------------------------------------------===//
//                           Rewrite Opaque Values
//===----------------------------------------------------------------------===//

// Rewrite applies with indirect parameters or results of loadable types which
// were not visited during opaque value rewriting.
static void rewriteIndirectApply(ApplySite anyApply,
                                 AddressLoweringState &pass) {
  // If all indirect args were loadable, then they still need to be rewritten.
  CallArgRewriter(anyApply, pass).rewriteArguments();

  auto apply = anyApply.asFullApplySite();
  if (!apply) {
    // The "result" of the partial_apply isn't rewritten.
    assert(anyApply.getKind() == ApplySiteKind::PartialApplyInst);
    return;
  }

  switch (apply.getKind()) {
  case FullApplySiteKind::ApplyInst:
  case FullApplySiteKind::TryApplyInst: {
    auto calleeFnTy = apply.getSubstCalleeType();
    if (!calleeFnTy->hasIndirectFormalResults() &&
        !calleeFnTy->hasIndirectErrorResult()) {
      return;
    }
    // If the call has indirect results and wasn't already rewritten, rewrite it
    // now. This handles try_apply, which is not rewritten when DefRewriter
    // visits block arguments. It also handles apply with loadable indirect
    // results.
    ApplyRewriter(apply, pass).convertApplyWithIndirectResults();
    break;
  }
  case FullApplySiteKind::BeginApplyInst: {
    if (!apply.getSubstCalleeType()->hasIndirectFormalYields()) {
      return;
    }
    ApplyRewriter(apply, pass).convertBeginApplyWithOpaqueYield();
    break;
  }
  }

  if (!apply.getInstruction()->isDeleted()) {
    assert(!getCallDestructure(apply)
           && "replaceDirectResults deletes the destructure");
    pass.deleter.forceDelete(apply.getInstruction());
  }
}

// Rewrite an apply of a loadable @guaranteed_address result, which is neither
// mapped to storage nor visited as an indirect apply.
static void rewriteLoadableGuaranteedAddressApply(ApplyInst *apply,
                                                  AddressLoweringState &pass) {
  // The arguments may still include loadable indirect parameters.
  CallArgRewriter(apply, pass).rewriteArguments();

  ApplyRewriter(apply, pass).convertLoadableGuaranteedAddressApply();

  pass.deleter.forceDelete(apply);
}

static void rewriteNonopaqueUnconditionalCheckedCast(
    UnconditionalCheckedCastInst *uncondCheckedCast,
    AddressLoweringState &pass) {
  assert(uncondCheckedCast->getOperand()->getType().isLoadable(*pass.function));
  assert(uncondCheckedCast->getType().isLoadable(*pass.function));

  rewriteUnconditionalCheckedCastInst(uncondCheckedCast, pass);
}

static void rewriteFunction(AddressLoweringState &pass) {
  // During rewriting, storage references are stable.
  pass.valueStorageMap.setStable();

  // For each opaque value in forward order, rewrite its users and its defining
  // instruction.
  for (auto &valueAndStorage : pass.valueStorageMap) {
    SILValue valueDef = valueAndStorage.value;
    // Rewrite a def that wasn't already rewritten when handling its operands.
    if (!valueAndStorage.storage.isRewritten) {
      DefRewriter::rewriteValue(valueDef, pass);
      valueAndStorage.storage.markRewritten();
    }
    // The def of interest may have been changed by rewriteValue.  Get that
    // redefinition back out of the ValueStoragePair.
    valueDef = valueAndStorage.value;
    // Rewrite a use of any non-address value mapped to storage (does not
    // include the already rewritten uses of indirect arguments).
    if (valueDef->getType().isAddress())
      continue;

    // Collect end_borrows and rewrite them last so that when rewriting other
    // users the lifetime ends of a borrow introducer can be used.
    StackList<Operand *> lifetimeEndingUses(pass.function);
    SmallPtrSet<Operand *, 8> originalUses;
    SmallVector<Operand *, 8> uses(valueDef->getUses());
    for (auto *oper : uses) {
      originalUses.insert(oper);
      if (oper->isLifetimeEnding()) {
        lifetimeEndingUses.push_back(oper);
        continue;
      }
      UseRewriter::rewriteUse(oper, pass);
    }
    for (auto *oper : lifetimeEndingUses) {
      UseRewriter::rewriteUse(oper, pass);
    }
    // Rewrite every new use that was added.
    uses.clear();
    for (auto *use : valueDef->getUses()) {
      if (originalUses.contains(use))
        continue;
      uses.push_back(use);
    }
    for (auto *oper : uses) {
      assert(oper->getUser() && isa<DebugValueInst>(oper->getUser()));
      UseRewriter::rewriteUse(oper, pass);
    }
  }
  // Rewrite any applies with indirect parameters now that all such parameters
  // are rewritten. If the apply had indirect results, it was already rewritten
  // by the defVisitor.
  for (auto optionalApply : pass.indirectApplies) {
    if (optionalApply) {
      rewriteIndirectApply(optionalApply.value(), pass);
    }
  }

  for (auto *apply : pass.loadableGuaranteedAddressApplies) {
    rewriteLoadableGuaranteedAddressApply(apply, pass);
  }

  for (auto *ucci : pass.nonopaqueResultUCCs) {
    rewriteNonopaqueUnconditionalCheckedCast(ucci, pass);
  }

  for (auto *ccbi : pass.nonopaqueResultCCBs) {
    CheckedCastBrRewriter(ccbi, pass).rewrite();
  }

  // Rewrite `debug_value undef : $T` into the form the address pipeline
  // produces for the same code: `debug_value undef : $*T, ..., expr op_deref`.
  for (Operand *use : pass.undefDebugValueOperands) {
    auto *debugInst = cast<DebugValueInst>(use->getUser());
    SILType addrType = use->get()->getType().getAddressType();
    use->set(SILUndef::get(pass.function, addrType));
    debugInst->prependDeref(use->getOperandNumber());
  }

  // Rewrite this function's return value now that all opaque values within the
  // function are rewritten. This still depends on a valid ValueStorage
  // projection operands.

  if (pass.function->getLoweredFunctionType()->hasIndirectFormalResults() ||
      pass.loweredFnConv.hasAddressResult())
    ReturnRewriter(pass).rewriteReturns();
  if (pass.function->getLoweredFunctionType()->hasIndirectFormalYields())
    YieldRewriter(pass).rewriteYields();
  if (pass.function->getLoweredFunctionType()->hasIndirectErrorResult())
    ReturnRewriter(pass).rewriteThrows();
}

// Given an array of terminator operand values, produce an array of
// operands with those corresponding to deadArgIndices stripped out.
static void filterDeadArgs(OperandValueArrayRef origArgs,
                           ArrayRef<unsigned> deadArgIndices,
                           SmallVectorImpl<SILValue> &newArgs) {
  auto nextDeadArgI = deadArgIndices.begin();
  for (unsigned i : indices(origArgs)) {
    if (i == *nextDeadArgI && nextDeadArgI != deadArgIndices.end()) {
      ++nextDeadArgI;
      continue;
    }
    newArgs.push_back(origArgs[i]);
  }
  assert(nextDeadArgI == deadArgIndices.end());
}

// Rewrite a BranchInst omitting dead arguments.
static void removeBranchArgs(BranchInst *branch,
                             SmallVectorImpl<unsigned> &deadArgIndices,
                             AddressLoweringState &pass) {

  llvm::SmallVector<SILValue, 4> branchArgs;
  filterDeadArgs(branch->getArgs(), deadArgIndices, branchArgs);

  pass.getBuilder(branch->getIterator())
      .createBranch(branch->getLoc(), branch->getDestBB(), branchArgs);
  pass.deleter.forceDelete(branch);
}

// Remove opaque phis. Their inputs have already been substituted with Undef.
static void removeOpaquePhis(SILBasicBlock *bb, AddressLoweringState &pass) {
  if (bb->isEntry())
    return;

  SmallVector<unsigned, 16> deadArgIndices;
  for (auto *bbArg : bb->getArguments()) {
    if (bbArg->getType().isAddressOnly(*pass.function))
      deadArgIndices.push_back(bbArg->getIndex());
  }
  if (deadArgIndices.empty())
    return;

  // Iterate while modifying the predecessor's terminators.
  for (auto *predecessor : bb->getPredecessorBlocks()) {
    auto *branch = cast<BranchInst>(predecessor->getTerminator());
    removeBranchArgs(branch, deadArgIndices, pass);
  }
  // erase in reverse to avoid index invalidation.
  while (!deadArgIndices.empty()) {
    bb->eraseArgument(deadArgIndices.pop_back_val());
  }
}

// A consuming switch must consume the enum at the end of each case block.
static void endEnumDeinitAccesses(AddressLoweringState &pass) {
  SmallVector<SILBasicBlock *, 4> boundary;
  for (auto *access : pass.enumDeinitAccesses) {
    computeDominatedBoundaryBlocks(access->getParent(), pass.domInfo, boundary);
    for (SILBasicBlock *block : boundary) {
      // As with deallocation, paths ending in unreachable need no end.
      if (DeadEndBlocks::triviallyEndsInUnreachable(block))
        continue;
      // End the access before any deallocation of storage at the block's end.
      auto insertPt = block->back().getIterator();
      while (insertPt != block->begin() &&
             isa<DeallocStackInst>(*std::prev(insertPt)))
        --insertPt;
      pass.getBuilder(insertPt).createEndAccess(pass.genLoc(), access,
                                                /*aborted*/ false);
    }
    boundary.clear();
  }
}

// Instructions that use an opaque value without producing one are already
// deleted. The rest of the opaque definitions are now removed bottom-up
// by visiting valuestorageMap.
//
// Phis are removed here after all other instructions.
static void deleteRewrittenInstructions(AddressLoweringState &pass) {
  // Add the rest of the instructions to the dead list in post order.
  for (auto &valueAndStorage : llvm::reverse(pass.valueStorageMap)) {
    SILValue val = valueAndStorage.value;
    ValueStorage &storage = valueAndStorage.storage;

    assert(&pass.valueStorageMap.getStorage(val) == &valueAndStorage.storage
           && "invalid storage map");

    // Returned tuples and multi-result calls are not in the
    // valueStorageMap. Everything else must have been rewritten.
    assert(storage.isRewritten && "opaque value has not been rewritten");

    // If the storage was unused, e.g. because all uses were projected into
    // users, then delete the allocation.
    if (auto *allocInst = storage.storageAddress->getDefiningInstruction()) {
      // Two entries can share a storage address, so this instruction
      // may already have been deleted.
      if (!allocInst->isDeleted())
        pass.deleter.deleteIfDead(allocInst);
    }
    auto *deadInst = val->getDefiningInstruction();
    if (!deadInst || deadInst->isDeleted())
      continue;

    if (auto *destructure = dyn_cast<DestructureTupleInst>(deadInst)) {
      auto tupleVal = destructure->getOperand();
      if (auto *applyInst = dyn_cast<ApplyInst>(tupleVal)) {
        deadInst = applyInst;
      }
    }
    LLVM_DEBUG(llvm::dbgs() << "DEAD "; deadInst->dump());
    if (!isa<OpenExistentialValueInst>(deadInst) &&
        !isa<OpenExistentialBoxValueInst>(deadInst)) {
      pass.deleter.forceDeleteWithUsers(deadInst);
      continue;
    }
    // willDeleteInstruction was already called for open_existential_value to
    // update the registered type. Now fully erase the instruction, which will
    // harmlessly call willDeleteInstruction again.
    deadInst->getParent()->erase(deadInst);
  }

  pass.valueStorageMap.clear();

  // Remove block args after removing all instructions that may use them.
  for (auto &bb : *pass.function)
    removeOpaquePhis(&bb, pass);

  pass.deleter.cleanupDeadInstructions();
}

void swift::lowerAddress(SILPassManager *pm, SILFunction *function) {
  // Skip functions already in lowered-address form: default (non-opaque-values)
  // mode, a function this pass already lowered (pipeline restarts can re-run a
  // function pass), or one deserialized as canonical.
  if (function->hasLoweredAddresses())
    return;

  if (!function->isDefinition()) {
    function->setHasLoweredAddresses(true);
    return;
  }

  assert(function->hasOwnership() && "SIL opaque values requires OSSA");

  PrettyStackTraceSILFunction FuncScope("address-lowering", function);

  LLVM_DEBUG(llvm::dbgs() << "Address Lowering: " << function->getName()
                          << "\n");

  // Ensure that blocks can be processed in RPO order.
  removeUnreachableBlocks(*function);

  auto *dominance = pm->getAnalysis<DominanceAnalysis>();
  auto *SLA = pm->getAnalysis<SILLoopAnalysis>();

  AddressLoweringState pass(function, dominance->get(function), SLA);

  // ## Step #1: Map opaque values
  //
  // First, rewrite this function's arguments and return values, then populate
  // pass.valueStorageMap with an entry for each opaque value.
  prepareValueStorage(pass);

  // ## Step #2: Allocate storage
  //
  // For each opaque value mapped in step #1, either create an
  // alloc_stack/dealloc_stack pair, or mark its ValueStorage entry as a
  // def-projection out of its operand's def or a use projection into its
  // composing use or into a phi (branch operand).
  OpaqueStorageAllocation allocator(pass);
  allocator.allocateOpaqueStorage();

  LLVM_DEBUG(llvm::dbgs() << "Finished allocating storage.\n"; function->dump();
             pass.valueStorageMap.dump());

  // ## Step #3. Rewrite opaque values
  //
  // Rewrite all instructions that either define or use an opaque value.
  // Creates new '_addr' variants of instructions, obtaining the storage
  // address from the 'valueStorageMap'. This materializes projections in
  // forward order, setting 'storageAddress' for each projection as it goes.
  rewriteFunction(pass);

  // Now that call arguments are rewritten, let addressable buffers reuse the
  // incoming argument addresses.
  for (SILValue argAddr : pass.guaranteedIndirectArgs) {
    forwardArgAddressToAddressableBuffers(pass, argAddr);
  }

  endEnumDeinitAccesses(pass);

  allocator.finalizeOpaqueStorage();

  allocator.sinkProjections();

  // Mark the function lowered now, so its conventions and verification see
  // address form immediately.
  //
  // This must happen before deleting the rewritten instructions. Deleting an
  // instruction kills its debug uses, and a killed debug_value of an
  // address-only type keeps its address form only once the function has lowered
  // addresses. Otherwise, it is left as an object-typed undef, which the
  // verifier rejects.
  function->setHasLoweredAddresses(true);

  deleteRewrittenInstructions(pass);

  StackNesting::fixNesting(function);

  // The CFG may change because of criticalEdge splitting during
  // createStackAllocation or StackNesting.
  pm->invalidateAnalysis(
      function, SILAnalysis::InvalidationKind::BranchesAndInstructions);
}

//===----------------------------------------------------------------------===//
//                     AddressLowering: Function Pass
//===----------------------------------------------------------------------===//

namespace {
class AddressLowering : public SILFunctionTransform {
  /// The entry point to this function transformation.
  void run() override;
};
} // end anonymous namespace

/// The entry point to this function transformation.
void AddressLowering::run() { lowerAddress(PM, getFunction()); }

SILTransform *swift::createAddressLowering() { return new AddressLowering(); }
