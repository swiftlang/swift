//===--- SimplifyPhiArgument.swift ----------------------------------------===//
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

extension Phi {
  // Triggered from `BranchInst.simplify`
  func simplify(_ context: SimplifyContext) {
    canonicalizeOwnershipToNone(context)

    if replacePhiWithIncomingValue(phi: self, context) {
      return
    }
    if replacePhiCycleWithIncomingValue(context) {
      return
    }
    if replaceReborrowOfBeginBorrows(context) {
      return
    }
    if unwrapAggregate(context) {
      return
    }
    if splitAggregate(context) {
      return
    }
    if sinkIncomingAggregates(context) {
      return
    }
  }

  /// If none of the incoming values has ownership, the ownership of an owned phi must be `.none`:
  /// ```
  ///   bb1:
  ///     %1 = enum $Optional<C>, #Optional.none!enumelt   // ownership: none
  ///     br bb3(%1)
  ///   bb2:
  ///     br bb3(%2)                                      // %2 has ownership "none"
  ///   bb3(%3 : @owned $Optional<C>):                    // -> ownership: none
  ///     destroy_value %3                                // removed by SimplifyDestroyValue
  /// ```
  ///
  /// This is similar to `ForwardingInstruction.canonicalizeOwnershipToNone`.
  private func canonicalizeOwnershipToNone(_ context: SimplifyContext) {
    guard value.ownership == .owned,
          // Move-only values are always owned.
          !value.type.isMoveOnly,
          incomingValues.allSatisfy({ $0.ownership == .none })
    else {
      return
    }
    value.set(ownership: .none, context)
    for use in value.uses {
      context.notifyInstructionChanged(use.instruction)
    }
  }

  /// Replaces a phi with a value if the phi is part of a group of phis - typically in nested
  /// loops - whose incoming values are only that value or phis of the group:
  /// ```
  ///   bb1:
  ///     br bb2(%0)
  ///   bb2(%1 : $T):      // Predecessors: bb1, bb4
  ///     cond_br %c, bb3, bb4(%1)
  ///   bb3:
  ///     br bb4(%1)
  ///   bb4(%2 : $T):      // Predecessors: bb2, bb3
  ///     br bb2(%2)
  /// ```
  /// Both, `%1` and `%2`, are always `%0`. Unlike in `replacePhiWithIncomingValue`, this is not
  /// visible by just looking at the incoming values of a single phi.
  ///
  /// This is only done for phis with "none" ownership. For owned phis it would require
  /// copying the incoming value.
  private func replacePhiCycleWithIncomingValue(_ context: SimplifyContext) -> Bool {
    guard value.ownership == .none,
          // For simplicity only handle OSSA, like `replacePhiWithIncomingValue` does.
          // This avoids that we need to handle `cond_br` instructions.
          value.parentFunction.hasOwnership,
          let uniqueIncomingValue = getUniqueIncomingValueOfPhiCycle(context)
    else {
      return false
    }
    // In SSA the unique value which flows into the phi cycle dominates all phis of the cycle.
    value.uses.replaceAll(with: uniqueIncomingValue, context)
    erasePhiArgument(phi: self, context)
    return true
  }

  private func getUniqueIncomingValueOfPhiCycle(_ context: SimplifyContext) -> Value? {
    // Avoid quadratic complexity for large phi webs, because this is done for every phi.
    var phiBudget = 32

    var uniqueIncomingValue: Value? = nil
    var worklist = ValueWorklist(context)
    defer { worklist.deinitialize() }

    worklist.pushIfNotVisited(value)
    while let v = worklist.pop() {
      if let phi = Phi(v) {
        phiBudget -= 1
        if phiBudget < 0 {
          return nil
        }
        worklist.pushIfNotVisited(contentsOf: phi.incomingValues)
        continue
      }
      if let existingValue = uniqueIncomingValue, v != existingValue {
        return nil
      }
      uniqueIncomingValue = v
    }
    return uniqueIncomingValue
  }

  /// If `phi` is a re-borrow phi where all incoming operands are `begin_borrow`s of the same
  /// value, the re-borrow is redundant and can be replaced by a single `begin_borrow` of that
  /// value in the phi's block.
  ///
  /// ```
  ///   bb1:
  ///     %2 = begin_borrow %0
  ///     br bb3(%2)
  ///   bb2:
  ///     %3 = begin_borrow %0
  ///     br bb3(%3)
  ///   bb3(%4 : @reborrow $T):
  ///     %5 = borrowed %4 from (%0)
  ///     // ... uses of %5
  ///     end_borrow %5
  /// ```
  /// ->
  /// ```
  ///   bb1:
  ///     br bb3
  ///   bb2:
  ///     br bb3
  ///   bb3:
  ///     %5 = begin_borrow %0
  ///     // ... uses of %5
  ///     end_borrow %5
  /// ```
  private func replaceReborrowOfBeginBorrows(_ context: SimplifyContext) -> Bool {
    guard isReborrow,
          // All incoming operands must be `begin_borrow`s of the same value. As that value is borrowed
          // in every predecessor, it dominates the phi's block.
          let borrowedValue = getUniqueSourceOfIncomingBeginBorrows()
    else {
      return false
    }

    let block = value.parentBlock

    // Create a new borrow of the common value at the beginning of the phi's block and replace
    // the re-borrow (via its `borrowed_from` user) with it.
    let newBorrow = Builder(atBeginOf: block, context).createBeginBorrow(of: borrowedValue)
    let borrowedFrom = borrowedFrom!
    borrowedFrom.uses.replaceAll(with: newBorrow, context)
    context.erase(instruction: borrowedFrom)

    // Remove the phi operand from all predecessor branches and erase the now-dead incoming
    // `begin_borrow`s.
    erasePhiArgument(phi: self, erasingIncomingInstructions: true, context)
    return true
  }

  private func getUniqueSourceOfIncomingBeginBorrows() -> Value? {
    var borrowedValue: Value? = nil
    for incomingValue in incomingValues {
      guard let beginBorrow = incomingValue as? BeginBorrowInst,
            // The `begin_borrow`'s only purpose must be to feed the re-borrow.
            beginBorrow.uses.singleUse != nil
      else {
        return nil
      }
      if let borrowedValue {
        if beginBorrow.borrowedValue != borrowedValue {
          return nil
        }
      } else {
        borrowedValue = beginBorrow.borrowedValue
      }
    }
    return borrowedValue
  }

  /// If all incoming values are the same kind of aggregate instruction - `struct` or `tuple` -
  /// which only differ in at most one operand, the aggregate is sunk into the phi's block.
  /// A differing operand is passed as a new phi argument instead.
  ///
  /// ```
  ///   bb1:
  ///     %2 = struct $S (%0, %1)
  ///     br bb3(%2)
  ///   bb2:
  ///     %3 = struct $S (%0, %4)
  ///     br bb3(%3)
  ///   bb3(%5 : @owned $S):
  ///     ... // uses of %5
  /// ```
  /// ->
  /// ```
  ///   bb1:
  ///     br bb3(%1)
  ///   bb2:
  ///     br bb3(%4)
  ///   bb3(%6 : @owned $X):
  ///     %5 = struct $S (%0, %6)
  ///     ... // uses of %5
  /// ```
  /// If all operands are identical, no phi argument is needed anymore.
  /// Nested aggregates are sunk step by step, because the new phi is simplified again.
  private func sinkIncomingAggregates(_ context: SimplifyContext) -> Bool {
    guard value.parentFunction.hasOwnership,
          // A guaranteed phi would need its borrow scopes to be re-created.
          value.ownership == .owned || value.ownership == .none,
          // Dead phis are removed by DCE, including the incoming aggregates. Sinking the aggregates
          // would just leave dead instructions in the phi's block.
          !value.uses.isEmpty,
          let (firstAggregate, differentOperandIndex) = getSinkableIncomingAggregates()
    else {
      return false
    }
    let block = value.parentBlock
    let index = value.index
    var incomingAggregates = Stack<SingleValueInstruction>(context)
    defer { incomingAggregates.deinitialize() }
    incomingAggregates.append(contentsOf: incomingValues.map { $0 as! SingleValueInstruction })

    var operands = Array(firstAggregate.operands.values)
    if let differentOperandIndex {
      // Pass the different operand instead of the aggregate.
      for incomingOp in incomingOperands {
        let aggregate = incomingOp.value as! SingleValueInstruction
        incomingOp.set(to: aggregate.operands[differentOperandIndex].value, context)
      }
      let differentOperand = operands[differentOperandIndex]
      operands[differentOperandIndex] = block.insertPhiArgument(
        atPosition: index + 1, type: differentOperand.type, ownership: differentOperand.ownership, context)
    }

    let builder = Builder(atBeginOf: block, location: firstAggregate.location, context)
    let newAggregate: SingleValueInstruction
    switch firstAggregate {
    case is StructInst:
      newAggregate = builder.createStruct(type: value.type, elements: operands)
    case is TupleInst:
      newAggregate = builder.createTuple(type: value.type, elements: operands)
    default:
      fatalError("unhandled aggregate instruction")
    }
    value.uses.replaceAll(with: newAggregate, context)

    if differentOperandIndex != nil {
      block.eraseArgument(at: index, context)
    } else {
      erasePhiArgument(phi: self, context)
    }
    for aggregate in incomingAggregates {
      context.erase(instruction: aggregate)
    }
    return true
  }

  /// Returns the first incoming aggregate and the index of the operand which is different in the
  /// incoming aggregates - or nil if all operands are identical.
  private func getSinkableIncomingAggregates() -> (SingleValueInstruction, Int?)? {
    var firstAggregate: SingleValueInstruction? = nil
    var differentOperandIndex: Int? = nil
    for incomingValue in incomingValues {
      guard let aggregate = incomingValue as? SingleValueInstruction,
            aggregate is StructInst || aggregate is TupleInst,
            // The aggregate's only purpose must be to feed the phi. Debug uses are salvaged when the
            // aggregate is erased.
            aggregate.uses.ignoreDebugUses.singleUse != nil,
            // If all aggregates have no ownership, the phi has no ownership either (see
            // `canonicalizeOwnershipToNone`). But an aggregate may be owned even if all its
            // operands have no ownership, because its forwarding ownership is not canonicalized yet.
            aggregate.ownership == value.ownership
      else {
        return nil
      }
      guard let first = firstAggregate else {
        firstAggregate = aggregate
        continue
      }
      guard type(of: aggregate) == type(of: first),
            aggregate.operands.count == first.operands.count
      else {
        return nil
      }
      for (index, (op, firstOp)) in zip(aggregate.operands, first.operands).enumerated()
        where op.value != firstOp.value
      {
        if let differentOperandIndex, differentOperandIndex != index {
          return nil
        }
        // The different operands are passed as an owned (or trivial) phi.
        let ownership = op.value.ownership
        if ownership != firstOp.value.ownership || (ownership != .owned && ownership != .none) {
          return nil
        }
        differentOperandIndex = index
      }
    }
    guard let firstAggregate else {
      return nil
    }
    return (firstAggregate, differentOperandIndex)
  }

  /// "Unwraps" a phi argument if it is an aggregate - a `struct`, `tuple` or `enum` - which is
  /// only used to extract a single element in the phi's block. The "unwrap" is hoisted into all
  /// predecessors, so that the element is passed instead of the whole aggregate.
  ///
  /// ```
  ///   bb1:
  ///     %2 = struct $S (%0)          // %0 : $X
  ///     br bb3(%2)
  ///   bb2:
  ///     br bb3(%1)                   // %1 : $S
  ///   bb3(%4 : @owned $S):
  ///     %5 = begin_borrow %4
  ///     %6 = struct_extract %5, #S.x
  ///     ... // uses of %6
  ///     end_borrow %5
  ///     %7 = destructure_struct %4
  ///     ... // uses of %7
  /// ```
  /// ->
  /// ```
  ///   bb1:
  ///     %2 = struct $S (%0)          // becomes dead after folding with the `destructure_struct`
  ///     %8 = destructure_struct %2
  ///     br bb3(%8)
  ///   bb2:
  ///     %9 = destructure_struct %1
  ///     br bb3(%9)
  ///   bb3(%4 : @owned $X):
  ///     %5 = begin_borrow %4
  ///     ... // uses of %6 replaced by %5
  ///     end_borrow %5
  ///     ... // uses of %7 replaced by %4
  /// ```
  /// If an incoming value is a matching aggregate instruction - like `%2` above - the redundant
  /// instruction pair is removed by other simplifications. But this is not a pre-condition:
  /// hoisting the "unwrap" is beneficial on its own, because the phi passes a smaller value.
  ///
  /// As shown in this example, the "unwrap" instructions can also be nested in borrow scopes
  /// of the phi.
  private func unwrapAggregate(_ context: SimplifyContext) -> Bool {
    // The incoming values of a re-borrow phi must be borrow-introducing instructions.
    // A hoisted "unwrap" is a guaranteed forwarding instruction, which is not allowed here.
    if isReborrow {
      return false
    }

    let aggregate: Value = borrowedFrom ?? value
    var uniqueUnwrap: Unwrap? = nil
    guard collectUnwraps(of: aggregate, into: &uniqueUnwrap),
          let uniqueUnwrap
    else {
      return false
    }
    let elementType = uniqueUnwrap.element.type

    // A `destroy_value` of the phi or a `copy_value` (and its `destroy_value`) keeps all elements
    // of the aggregate alive. After unwrapping, only the extracted element is kept alive - the
    // lifetimes of all other elements would be shortened, potentially over deinit barriers.
    // Also, for an owned struct or tuple, the hoisted "unwrap" is a `destructure`, which would leak
    // the other non-trivial elements in the predecessors.
    // Without copies and destroys, an owned phi is consumed by a `destructure` with a single used
    // result. In this case the other elements are trivial anyway.
    if aggregate.isCopiedOrDestroyed,
       !uniqueUnwrap.otherElementsAreTrivial(of: value.type, in: value.parentFunction)
    {
      return false
    }

    // Hoist the "unwrap" into all predecessors: pass the element instead of the aggregate.
    for incomingOp in incomingOperands {
      let element = uniqueUnwrap.createHoistedUnwrap(of: incomingOp.value, resultType: elementType,
                                                     before: incomingOp.instruction, context)
      incomingOp.set(to: element, context)
    }

    // The borrowed-from instruction is re-created by `updateGuaranteedPhis` below.
    if let borrowedFrom {
      borrowedFrom.replace(with: value, context)
    }

    let isTrivialElement = elementType.isTrivial(in: value.parentFunction)
    let newOwnership: Ownership = isTrivialElement ? .none : value.ownership
    let newArgument = value.parentBlock.replacePhiArgumentAndReplaceAllUses(
      at: value.index, type: elementType, ownership: newOwnership, context)

    if isTrivialElement {
      // A trivial value cannot be borrowed, copied or destroyed. Therefore the borrow scopes,
      // copies and destroys of the phi are not needed anymore.
      removeOwnershipInstructions(of: newArgument, context)
    }
    removeUnwraps(of: newArgument, context)

    updateGuaranteedPhis(phis: [Phi(newArgument)!], context)
    return true
  }

  /// "Splits" an owned phi argument which is an aggregate - a `struct` or `tuple` - and which is
  /// only used by a `destructure` in the phi's block. The `destructure` is hoisted into all
  /// predecessors, so that the elements are passed individually instead of the whole aggregate.
  ///
  /// ```
  ///   bb1:
  ///     %2 = tuple (%0, %1)
  ///     br bb3(%2)
  ///   bb2:
  ///     br bb3(%3)                   // %3 : $(X, Y)
  ///   bb3(%4 : @owned $(X, Y)):
  ///     (%5, %6) = destructure_tuple %4
  ///     ... // uses of %5 and %6
  /// ```
  /// ->
  /// ```
  ///   bb1:
  ///     %2 = tuple (%0, %1)          // becomes dead after folding with the `destructure_tuple`
  ///     (%7, %8) = destructure_tuple %2
  ///     br bb3(%7, %8)
  ///   bb2:
  ///     (%9, %10) = destructure_tuple %3
  ///     br bb3(%9, %10)
  ///   bb3(%5 : @owned $X, %6 : @owned $Y):
  ///     ... // uses of %5 and %6
  /// ```
  /// This is the counterpart of `unwrapAggregate` for the case that more than a single element of
  /// the aggregate is used. It exposes the individual elements to other optimizations - most
  /// importantly it allows converting copies of guaranteed values, which feed such a
  /// phi, to borrows.
  private func splitAggregate(_ context: SimplifyContext) -> Bool {
    // Only owned phis: a re-borrow phi cannot be destructured and a trivial aggregate doesn't
    // benefit from splitting.
    guard !isReborrow, borrowedFrom == nil, value.ownership == .owned,
          // The aggregate must not be used for anything else than the `destructure`. Otherwise
          // it would have to be re-formed in the phi's block, which is not a simplification.
          let destructure = value.uses.singleUse?.instruction as? MultipleValueInstruction,
          destructure is DestructureTupleInst || destructure is DestructureStructInst
    else {
      return false
    }

    let block = value.parentBlock
    let index = value.index
    let elementTypes = destructure.results.map { $0.type }

    // Hoist the `destructure` into all predecessors: pass the elements instead of the aggregate.
    // The predecessors are collected up-front because the branches are replaced in the loop.
    var predecessorBlocks = Stack<BasicBlock>(context)
    defer { predecessorBlocks.deinitialize() }
    predecessorBlocks.append(contentsOf: predecessors)

    for predecessor in predecessorBlocks {
      let branch = predecessor.terminator as! BranchInst
      let builder = Builder(before: branch, context)
      let elements = builder.createDestructure(of: branch.operands[index].value,
                                               like: destructure).results
      var branchArguments = Array(branch.operands.values)
      branchArguments.replaceSubrange(index...index, with: elements)
      builder.createBranch(to: block, arguments: branchArguments)
      context.erase(instruction: branch)
    }

    // Replace the single aggregate argument with one argument per element. The new arguments are
    // inserted _after_ the old one, which is erased afterwards, so that they end up at the
    // positions of the newly passed branch operands.
    let newArguments = elementTypes.enumerated().map { (elementIndex, elementType) in
      let ownership: Ownership = elementType.isTrivial(in: value.parentFunction) ? .none : .owned
      return block.insertPhiArgument(atPosition: index + 1 + elementIndex, type: elementType,
                                     ownership: ownership, context)
    }
    for (result, newArgument) in zip(destructure.results, newArguments) {
      result.uses.replaceAll(with: newArgument, context)
    }
    context.erase(instruction: destructure)
    block.eraseArgument(at: index, context)
    return true
  }
}

private extension Builder {
  /// Creates a `destructure_tuple` or `destructure_struct` of `aggregate`, matching `destructure`.
  func createDestructure(of aggregate: Value,
                         like destructure: MultipleValueInstruction) -> MultipleValueInstruction {
    switch destructure {
    case is DestructureTupleInst:
      return createDestructureTuple(tuple: aggregate)
    case is DestructureStructInst:
      return createDestructureStruct(struct: aggregate)
    default:
      fatalError("not a destructure instruction")
    }
  }
}

/// An instruction which extracts a single element from an aggregate value.
private struct Unwrap {
  let instruction: Instruction

  /// The index of the extracted struct field or tuple element. For `enum`s it's the case index.
  let elementIndex: Int

  init?(_ instruction: Instruction) {
    switch instruction {
    case let structExtract as StructExtractInst:
      self.elementIndex = structExtract.fieldIndex
    case let tupleExtract as TupleExtractInst:
      self.elementIndex = tupleExtract.fieldIndex
    case let enumData as UncheckedEnumDataInst:
      self.elementIndex = enumData.caseIndex
    case is DestructureStructInst, is DestructureTupleInst:
      // A `destructure` extracts all elements at once. Therefore it's only an "unwrap" if a
      // single element is actually used.
      var usedElementIndex: Int? = nil
      for (index, result) in instruction.results.enumerated() where !result.uses.isEmpty {
        if usedElementIndex != nil {
          return nil
        }
        usedElementIndex = index
      }
      guard let usedElementIndex else {
        return nil
      }
      self.elementIndex = usedElementIndex
    default:
      return nil
    }
    self.instruction = instruction
  }

  /// The extracted element.
  var element: Value {
    if let singleValueInst = instruction as? SingleValueInstruction {
      return singleValueInst
    }
    return instruction.results[elementIndex]
  }

  /// Returns true if all elements of `aggregateType` - except the extracted one - are trivial.
  func otherElementsAreTrivial(of aggregateType: Type, in function: Function) -> Bool {
    switch instruction {
    case is StructExtractInst, is DestructureStructInst:
      return aggregateType.getNominalFields(in: function)!.enumerated().allSatisfy {
        $0.offset == elementIndex || $0.element.isTrivial(in: function)
      }
    case is TupleExtractInst, is DestructureTupleInst:
      return aggregateType.tupleElements.enumerated().allSatisfy {
        $0.offset == elementIndex || $0.element.isTrivial(in: function)
      }
    default:
      // An enum has only a single payload.
      return true
    }
  }

  /// Creates an instruction which extracts the same element as this unwrap - but from `aggregate` -
  /// and returns the extracted element.
  ///
  /// If `aggregate` is owned it must be consumed by the new instruction, which means that a
  /// `destructure` is needed for structs and tuples. This requires that all the other - not
  /// extracted - elements are trivial (see `otherElementsAreTrivial`).
  func createHoistedUnwrap(of aggregate: Value, resultType: Type,
                           before insertionPoint: Instruction, _ context: SimplifyContext) -> Value {
    let builder = Builder(before: insertionPoint, context)
    let isConsuming = aggregate.ownership == .owned

    switch instruction {
    case is StructExtractInst, is DestructureStructInst:
      if !isConsuming {
        return builder.createStructExtract(struct: aggregate, fieldIndex: elementIndex)
      }
      return builder.createDestructureStruct(struct: aggregate).results[elementIndex]
    case is TupleExtractInst, is DestructureTupleInst:
      if !isConsuming {
        return builder.createTupleExtract(tuple: aggregate, elementIndex: elementIndex)
      }
      return builder.createDestructureTuple(tuple: aggregate).results[elementIndex]
    case is UncheckedEnumDataInst:
      // `unchecked_enum_data` forwards the ownership of the enum and there is only a single
      // payload element. Therefore it works for owned and guaranteed enums.
      return builder.createUncheckedEnumData(enum: aggregate, caseIndex: elementIndex,
                                             resultType: resultType)
    default:
      fatalError("unhandled unwrap instruction")
    }
  }
}

/// Collects all instructions which extract an element from `aggregate`, including instructions
/// which extract from a borrow scope of `aggregate`.
/// Returns false if `aggregate` has any other uses.
private func collectUnwraps(of aggregate: Value, into uniqueUnwrap: inout Unwrap?) -> Bool {
  for use in aggregate.uses {
    switch use.instruction {
    case let beginBorrow as BeginBorrowInst:
      if !collectUnwraps(of: beginBorrow, into: &uniqueUnwrap) {
        return false
      }
    case let copy as CopyValueInst:
      if !collectUnwraps(of: copy, into: &uniqueUnwrap) {
        return false
      }
    case is EndBorrowInst, is DestroyValueInst:
      break
    default:
      guard use.index == 0, let unwrap = Unwrap(use.instruction) else {
        return false
      }
      if let uniqueUnwrap {
        if unwrap.elementIndex != uniqueUnwrap.elementIndex {
          return false
        }
      } else {
        uniqueUnwrap = unwrap
      }
    }
  }
  return true
}

private extension Value {
  /// True if this value or any of its (nested) borrow scopes is copied or destroyed.
  var isCopiedOrDestroyed: Bool {
    return uses.contains {
      switch $0.instruction {
      case is CopyValueInst, is DestroyValueInst:
        return true
      case let beginBorrow as BeginBorrowInst:
        return beginBorrow.isCopiedOrDestroyed
      default:
        return false
      }
    }
  }
}

/// Removes all borrow scopes, copies and destroys of `value`, which cannot be borrowed, copied or
/// destroyed anymore because it became trivial.
private func removeOwnershipInstructions(of value: Value, _ context: SimplifyContext) {
  for use in value.uses {
    switch use.instruction {
    case let beginBorrow as BeginBorrowInst:
      // Remove nested instructions first, so that all their uses end up at `beginBorrow`.
      removeOwnershipInstructions(of: beginBorrow, context)
      context.erase(instructions: beginBorrow.uses.users(ofType: EndBorrowInst.self))
      beginBorrow.replace(with: value, context)
    case let copy as CopyValueInst:
      // This also removes the destroys of `copy`.
      removeOwnershipInstructions(of: copy, context)
      copy.replace(with: value, context)
    case let destroy as DestroyValueInst:
      context.erase(instruction: destroy)
    default:
      break
    }
  }
}

/// Removes all unwrap instructions of `value`, which is not an aggregate anymore, but the
/// unwrapped element itself. Therefore all uses of an unwrap can be replaced by its operand.
///
/// Borrow scopes of `value` need to be re-created, because the result type of an existing
/// `begin_borrow` still refers to the original aggregate type.
private func removeUnwraps(of value: Value, _ context: SimplifyContext) {
  for use in value.uses {
    switch use.instruction {
    case let beginBorrow as BeginBorrowInst:
      let newBorrow = Builder(before: beginBorrow, context).createBeginBorrow(
        of: value,
        isLexical: beginBorrow.isLexical,
        hasPointerEscape: beginBorrow.hasPointerEscape,
        isFromVarDecl: beginBorrow.isFromVarDecl)
      beginBorrow.replace(with: newBorrow, context)
      removeUnwraps(of: newBorrow, context)
    case let copy as CopyValueInst:
      let newCopy = Builder(before: copy, context).createCopyValue(operand: copy.fromValue)
      copy.replace(with: newCopy, context)
      removeUnwraps(of: newCopy, context)
    case is EndBorrowInst, is DestroyValueInst:
      break
    default:
      let unwrap = Unwrap(use.instruction)!
      unwrap.element.uses.replaceAll(with: value, context)
      context.erase(instruction: unwrap.instruction)
    }
  }
}
