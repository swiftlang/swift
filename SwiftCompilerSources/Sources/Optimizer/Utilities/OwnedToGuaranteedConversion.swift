//===--- OwnedToGuaranteedConversion.swift --------------------------------===//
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

import SIL

/// A utility for converting an owned value - e.g. a `load [copy]` or `copy_value` - and its
/// forward-extended lifetime to guaranteed ownership.
struct OwnedToGuaranteedConversion {
  let context: FunctionPassContext

  // Operand of all forwarding instructions, which - if possible - are converted from "owned" to "guaranteed"
  private(set) var forwardingUses: Stack<Operand>

  // All destroys of the load/copy_value and its forwarded values.
  // Also, first instructions of exit blocks of the load/copy_value's liverange which don't have a destroy.
  // Those are successor blocks of terminators, like `switch_enum`, which do _not_ forward the value.
  // E.g. the none-case of a switch_enum of an Optional.
  private(set) var ends: IterableInstructionSet

  // Lifetime ending uses which cannot be converted to guaranteed ownership, e.g. an owned argument
  // of an apply. Only collected if `collectUses` is called with `allowConsumingUses`.
  private(set) var consumingUses: StackWithCount<Operand>

  init(_ context: FunctionPassContext) {
    self.context = context
    self.forwardingUses = Stack(context)
    self.ends = IterableInstructionSet(context)
    self.consumingUses = StackWithCount(context)
  }

  /// If `allowConsumingUses` is true, lifetime ending uses which cannot be converted to guaranteed
  /// ownership are collected in `consumingUses` instead of failing.
  mutating func collectUses(of initialValue: SingleValueInstruction, allowConsumingUses: Bool = false) -> Bool {
    var worklist = ValueWorklist(context)
    defer { worklist.deinitialize() }

    worklist.pushIfNotVisited(initialValue)

    while let value = worklist.pop() {
      for use in value.uses.endingLifetime {
        switch use.instruction {
        case let destroy as DestroyValueInst:
          ends.insert(destroy)
          forwardingUses.append(use)

        case let forwardingInst as ForwardingInstruction where forwardingInst.canChangeToGuaranteedOwnership:
          forwardingUses.append(use)
          findNonDestroyingLiverangeExits(of: forwardingInst)
          worklist.pushIfNotVisited(contentsOf: forwardingInst.forwardedResults.lazy.filter { $0.ownership == .owned})

        case let store as StoreInst where canConvertToStoreBorrow(store: store, allowLoads: true, ends: &ends, context):
          assert(use == store.sourceOperand)
          forwardingUses.append(use)
        default:
          if !allowConsumingUses || isEnclosingValueOfOtherPhi(use) ||
             // A copyable value can be forwarded into a non-copyable aggregate, e.g. a `struct`.
             // Such a forwarded value cannot be copied at the consuming use.
             use.value.type.isMoveOnly
          {
            return false
          }
          consumingUses.append(use)
        }
      }
    }
    return true
  }

  /// Returns true if `use` is an incoming operand of an owned phi which is the enclosing value of a
  /// reborrow or guaranteed phi, e.g.
  /// ```
  ///   %1 = copy_value %0
  ///   %2 = begin_borrow %1
  ///   br bb1(%1, %2)
  /// bb1(%3 : @owned $T, %4 : @reborrow $T):
  ///   %5 = borrowed %4 from (%3)
  /// ```
  /// The reborrow's (or guaranteed phi's) incoming value is derived from the original copy and not from
  /// the new copy which would be inserted at the branch. Therefore, it would not be enclosed by the
  /// new copy and its lifetime would extend beyond the source value's borrow scope.
  private func isEnclosingValueOfOtherPhi(_ use: Operand) -> Bool {
    guard let phi = Phi(using: use) else {
      return false
    }
    return phi.value.uses.contains { $0.instruction is BorrowedFromInst && $0.index != 0 }
  }

  /// Creates `end_borrow`s for `beginBorrow` at the ends of `liverange`.
  func createEndBorrows(for beginBorrow: Value,
                        atEndOf liverange: InstructionRange,
                        enclosingBorrow: BeginBorrowValue? = nil
  ) {
    // There can be multiple destroys in a row in case of decomposing an aggregate, e.g.
    //   %1 = load [copy] %0
    //     ...
    //   (%2, %3) = destructure_struct %1
    //   destroy_value %2
    //   destroy_value %3  // The final destroy. Here we need to create the `end_borrow`(s)
    //
    for endInst in ends.atEndOf(liverange) {
      var insertionPoint = endInst
      // If we already inserted `end_borrow`s for an enclosing scope - e.g. when the borrow scope of the
      // load's base and everything enclosing it was extended - we need to make sure that the
      // `end_borrow`s for this (inner) scope are inserted before the `end_borrow`s of those scopes.
      while let prev = insertionPoint.previous, prev.isEndBorrow(ofScope: enclosingBorrow) {
        insertionPoint = prev
      }
      let builder = Builder(before: insertionPoint, context)
      builder.createEndBorrow(of: beginBorrow)
    }
  }

  /// `outerScopes` are the borrow scopes which enclose the new guaranteed liverange.
  func changeOwnedToGuaranteed(outerScopes: [BeginBorrowValue], within liverange: InstructionRange) {
    for forwardingUse in forwardingUses where liverange.inclusiveRangeContains(forwardingUse.instruction) {
      switch forwardingUse.instruction {
      case let store as StoreInst:
        changeStoreToStoreBorrow(store: store, outerScopes: outerScopes, context)
      case let destroy as DestroyValueInst:
        context.erase(instruction: destroy)
      default:
        forwardingUse.changeOwnership(from: .owned, to: .guaranteed, context)
      }
    }
  }

  /// Removing a copy - which has consuming uses - is beneficial if the number of new copies (at the
  /// consuming uses) doesn't exceed the number of removed `destroy_value`s (not counting destroys
  /// in dead-end blocks).
  /// Note that the destroys can be on the same paths as the consuming uses, e.g. a destroy of another
  /// field of a destructured struct. Then the new copy only copies a part of the original value.
  /// Also, a consuming use is executed at most once per execution of the original copy.
  /// Therefore this never increases the number of executed copies.
  var isBeneficialToCopyAtConsumingUses: Bool {
    var numDestroys = 0
    for use in forwardingUses where use.instruction is DestroyValueInst {
      if !context.deadEndBlocks.isDeadEnd(use.instruction.parentBlock) {
        numDestroys += 1
      }
    }
    // Don't increase code size: each new copy should replace at least one destroy.
    return numDestroys >= consumingUses.count
  }

  /// Copies the (now guaranteed) operand values of the `consumingUses`.
  func insertCopiesAtConsumingUses() {
    for use in consumingUses {
      // The consuming instructions are ends of the liverange. Therefore, extending a borrow scope
      // to overlap the liverange inserts `end_borrow`s right before the consuming instructions.
      // The copies must be inserted before those `end_borrow`s to be inside the borrow scopes.
      var insertionPoint = use.instruction
      while let prev = insertionPoint.previous, prev is EndBorrowInst {
        insertionPoint = prev
      }
      let copy = Builder(before: insertionPoint, context).createCopyValue(operand: use.value)
      use.set(to: copy, context)
    }
  }

  private mutating func findNonDestroyingLiverangeExits(of forwardingInst: ForwardingInstruction) {
    if let termInst = forwardingInst as? TermInst {
      // A terminator instruction can implicitly end the lifetime of its operand in a success block,
      // e.g. a `switch_enum` with a non-payload case block. Such success blocks need an `end_borrow`, though.
      for succ in termInst.successors where !succ.arguments.contains(where: {$0.ownership == .owned}) {
        ends.insert(succ.instructions.first!)
      }
    } else if !forwardingInst.forwardedResults.contains(where: { $0.ownership == .owned }) {
      // The forwarding instruction has no owned result, which means it ends the lifetime of its owned operand.
      // This can happen with an `unchecked_enum_data` which extracts a trivial payload out of a
      // non-trivial enum.
      ends.insert(forwardingInst.next!)
    }
  }

  mutating func deinitialize() {
    forwardingUses.deinitialize()
    ends.deinitialize()
    consumingUses.deinitialize()
  }
}

/// Replaces the `store` with a `store_borrow` and its `destroy_addr`s with `end_borrow`s.
/// Note that the stored value is not destroyed: this is the responsibility of the caller.
@discardableResult
func changeStoreToStoreBorrow(store: StoreInst, outerScopes: [BeginBorrowValue],
                              _ context: FunctionPassContext) -> StoreBorrowInst {
  let allocStack = store.destination
  let builder = Builder(before: store, context)
  let storeBorrow = builder.createStoreBorrow(source: store.source, destination: allocStack)

  for use in allocStack.uses {
    switch use.instruction {
    case storeBorrow, is DeallocStackInst:
      break
    case let destroy as DestroyAddrInst:
      // If we already inserted new `end_borrow`s for outer scopes (and their enclosing scopes) we need
      // to make sure that the `end_borrow`s for the `store_borrow` (= an inner scope) are inserted
      // before the `end_borrow`s of the outer scopes.
      var insertionPoint: Instruction = destroy
      while let prev = insertionPoint.previous,
            outerScopes.contains(where: { prev.isEndBorrow(ofScope: $0) })
      {
        insertionPoint = prev
      }
      Builder(before: insertionPoint, context).createEndBorrow(of: storeBorrow)
      context.erase(instruction: destroy)
    case let debugValue as DebugValueInst:
      if debugValue.parentBlock != storeBorrow.parentBlock || !storeBorrow.strictlyDominatesInBlock(debugValue) {
        debugValue.move(before: storeBorrow.next!, context)
      }
      fallthrough
    default:
      use.set(to: storeBorrow, context)
    }
  }
  context.erase(instruction: store)
  return storeBorrow
}

/// Checks if the `store` stores to an `alloc_stack` and that no other instructions (beside `destroy_addr`)
/// modify the stack location.
/// If `allowLoads` is false, the stack location must not be read by any `load`, also not through
/// projections.
func canConvertToStoreBorrow(store: StoreInst,
                             allowLoads: Bool,
                             ends: inout IterableInstructionSet,
                             _ context: FunctionPassContext) -> Bool
{
  guard store.storeOwnership == .initialize,
        let allocStack = store.destination as? AllocStackInst,
        !allocStack.hasDynamicLifetime
  else {
    return false
  }

  // All uses of the `alloc_stack` are replaced by the `store_borrow` (see `changeStoreToStoreBorrow`).
  // Therefore all such uses must be dominated by the `store`. This is not the case, e.g. for an address
  // projection (even if dead) which is located before the `store`.
  // Only `debug_value`s are moved after the `store_borrow`, if necessary.
  let domTree = context.dominatorTree
  for use in allocStack.uses {
    switch use.instruction {
    case store, is DeallocStackInst, is DebugValueInst:
      break
    default:
      if !store.dominates(use.instruction, domTree) {
        return false
      }
    }
  }

  var walker = AllocStackUsesWalker(initialStore: store, allowLoads: allowLoads, context)
  defer { walker.deinitialize() }
  if walker.walkDownUses(ofAddress: allocStack, path: UnusedWalkingPath()) == .abortWalk {
    return false
  }

  guard isDestroyedOnAllPaths(allocStack: allocStack, destroys: walker.destroys, context) else {
    return false
  }

  ends.insert(contentsOf: walker.destroys)
  return true
}

private func isDestroyedOnAllPaths(allocStack: AllocStackInst,
                                   destroys: Stack<Instruction>,
                                   _ context: FunctionPassContext) -> Bool
{
  if destroys.isEmpty {
    return false
  }
  var liverange = BasicBlockRange(begin: allocStack.parentBlock, context)
  defer { liverange.deinitialize() }
  liverange.insert(contentsOf: destroys.lazy.map(\.parentBlock))
  return liverange.exits.isEmpty
}

private struct AllocStackUsesWalker : AddressDefUseWalker {
  let context: FunctionPassContext
  let initialStore: StoreInst
  let allowLoads: Bool
  var destroys: Stack<Instruction>

  init(initialStore: StoreInst, allowLoads: Bool, _ context: FunctionPassContext) {
    self.initialStore = initialStore
    self.allowLoads = allowLoads
    self.context = context
    self.destroys = Stack(context)
  }

  mutating func deinitialize() {
    self.destroys.deinitialize()
  }

  mutating func leafUse(address: Operand, path: UnusedWalkingPath) -> WalkResult {
    switch address.instruction {
    case let load as LoadInst:
      if !allowLoads || load.loadOwnership == .take {
        return .abortWalk
      }
      return .continueWalk
    case let store as StoreInst:
      if store != initialStore {
        return .abortWalk
      }
      return .continueWalk
    case let copy as SourceDestAddrInstruction:
      if address == copy.destinationOperand {
        return .abortWalk
      }
      if address == copy.sourceOperand && copy.isTakeOfSource {
        return .abortWalk
      }
      return .continueWalk
    case let apply as ApplySite:
      switch apply.convention(of: address) {
      case .indirectInGuaranteed:
        if let pa = apply as? PartialApplyInst, !pa.isOnStack {
          return .abortWalk
        }
        if let applyInst = apply as? ApplyInst, applyInst.functionConvention.hasAddressResult {
          return .abortWalk
        }
        return .continueWalk
      default:
        return .abortWalk
      }
    case let destroy as DestroyAddrInst:
      if destroy.destroyedAddress == initialStore.destination {
        destroys.append(destroy)
        return .continueWalk
      }
      return .abortWalk
    case is DeallocStackInst, is DebugValueInst:
      return .continueWalk
    default:
      return .abortWalk
    }
  }
}

private extension ForwardingInstruction {
  var canChangeToGuaranteedOwnership: Bool {
    if !preservesReferenceCounts {
      return false
    }
    if !canForwardGuaranteedValues || !canForwardGuaranteedAddressOnlyValues {
      return false
    }
    // For simplicity only support a single owned operand. Otherwise we would have to check if the other
    // owned operands stem from `load_borrow`s, too, which we can convert, etc.
    let numOwnedOperands = operands.lazy.filter({ $0.value.ownership == .owned }).count
    if numOwnedOperands > 1 {
      return false
    }
    // Destroying a value with a deinit calls the deinit. Such a destroy cannot be removed.
    if forwardedResults.contains(where: { $0.type.isValueTypeWithDeinit }) {
      return false
    }
    return true
  }
}
