//===--- SimplifyBeginBorrow.swift ----------------------------------------===//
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

import SIL

extension BeginBorrowInst : OnoneSimplifiable, SILCombineSimplifiable {
  func simplify(_ context: SimplifyContext) {
    if isLexical && context.preserveDebugInfo {
      // We must not remove `begin_borrow [lexical] because this is important for diagnostic passes.
      return
    }

    switch borrowedValue.ownership {
    case .owned:
      if tryReplaceBorrowWithOwnedOperand(beginBorrow: self, context) {
        return
      }
      if tryRemoveBorrowedForwardingCast(beginBorrow: self, context) {
        return
      }
    case .guaranteed:
      if tryReplaceInnerBorrowScope(beginBorrow: self, context) {
        return
      }
    default:
      // Note that the operand of `begin_borrow` can have "none" ownership, e.g. in case of
      // ```
      //   %1 = enum $NonTrivialEnum, #NonTrivialEnum.trivialCase!enumelt        // ownership = none
      //   %2 = begin_borrow %1
      // ```
      // Such borrow scopes are removed by `removeBorrowOfNoneValue`.
      break
    }
    removeBorrowOfNoneValue(beginBorrow: self, context)
  }
}

/// Remove a borrow used by a single chain of function conversions ending in
/// `convert_escape_to_noescape` with a pointer-escaping operand. This exposes
/// the closure definition to closure specialization, which can look through
/// conversions but cannot look through `begin_borrow`.
///
/// ```
///   %borrow = begin_borrow %owner
///   %converted = convert_function %borrow ...
///   %noescape = convert_escape_to_noescape %converted ...
///   // ... uses and cleanup of %noescape ...
///   end_borrow %borrow
///   destroy_value %owner
/// ```
/// -->
/// ```
///   %converted = convert_function %owner ...
///   %noescape = convert_escape_to_noescape %converted ...
///   // ... unchanged uses and cleanup of %noescape ...
///   destroy_value %converted
/// ```
private func tryReplaceBorrowOfNoEscapeConversion(beginBorrow: BeginBorrowInst, _ context: SimplifyContext) -> Bool {
  let owner = beginBorrow.borrowedValue

  // If owner has other uses, these might become outside of lifetime after transformation.
  let ownerHasOnlyBeginBorrowUse =
    (owner.uses.ignoreDebugUses.singleUser(notOfType: DestroyValueInst.self) == beginBorrow)
  // If owner does not have destroys, the `convert_function` would be leaked after transformation.
  let ownerHasDestroys = !owner.uses.filter(usersOfType: DestroyValueInst.self).isEmpty

  var value: SingleValueInstruction = beginBorrow
  while let use = value.uses.ignoreDebugUses.ignore(usersOfType: EndBorrowInst.self).singleUse {
    switch use.instruction {
    case let convertFunction as ConvertFunctionInst:
      guard ownerHasOnlyBeginBorrowUse,
            ownerHasDestroys,
            // Note: current implementation is not a true dominance analysis, and it also rejects
            // repeated consumes. We rely on this behavior - see `keep_withConvert_repeatedConsume`
            // test case in test/SILOptimizer/simplify_begin_borrow_convert_escape_to_noescape.sil
            convertFunction.dominates(destroysOf: owner) else {
        return false
      }
      value = convertFunction

    case is ConvertEscapeToNoEscapeInst:
      // Conversion to at-most-once function type has `.forwardingConsume` operand ownership.
      guard use.ownership == .pointerEscape else {
        return false
      }
      convertAllUsesToOwned(of: beginBorrow, context)
      return true

    default:
      return false
    }
  }
  return false
}

// See comments of `tryReplaceCopy` and `convertAllUsesToOwned`
private func tryReplaceBorrowWithOwnedOperand(beginBorrow: BeginBorrowInst, _ context: SimplifyContext) -> Bool {
  // Run this before check against `findPointerEscapingUse` since
  // `convert_escape_to_noescape` might be a pointer-escaping use.
  if tryReplaceBorrowOfNoEscapeConversion(beginBorrow: beginBorrow, context) {
    return true
  }

  if findPointerEscapingUse(of: beginBorrow.borrowedValue) {
    return false
  }

  // The last value of a (potentially empty) forwarding chain, beginning at the `begin_borrow`.
  let forwardedValue = beginBorrow.lookThroughOwnedConvertibaleForwardingChain()
  guard forwardedValue.allUsesCanBeConvertedToOwned else {
    return false
  }

  if forwardedValue == beginBorrow {
    convertAllUsesToOwned(of: beginBorrow, context)
    return true
  }

  if tryReplaceCopy(of: forwardedValue, withCopiedOperandOf: beginBorrow, context) {
    return true
  }
  if beginBorrow.borrowedValue.isDestroyed(after: beginBorrow) {
    convertAllUsesToOwned(of: beginBorrow, context)
    return true
  }
  return false
}

/// Removes an owned `convert_function` which is only borrowed, if all uses of the borrow scope are
/// `convert_function`s. This enables combining the `convert_function`s.
/// The type of the borrow changes, therefore all its uses must be `convert_function`s, which can
/// absorb the type difference.
/// ```
///   %1 = convert_function %0 to $T1
///   %2 = begin_borrow %1
///   %3 = convert_function %2 to $T2
///   // ... uses of %3
///   end_borrow %2
///   destroy_value %1
/// ```
/// ->
/// ```
///   %2 = begin_borrow %0
///   %3 = convert_function %2 to $T2
///   // ... uses of %3
///   end_borrow %2
///   destroy_value %0
/// ```
///
/// The same is done for an owned `unchecked_ref_cast` or `upcast` if all uses of the borrow scope are
/// `unchecked_ref_cast`s:
/// ```
///   %1 = unchecked_ref_cast %0 : $C to $Builtin.BridgeObject
///   %2 = begin_borrow %1
///   %3 = unchecked_ref_cast %2 to $D
///   // ... uses of %3
///   end_borrow %2
///   destroy_value %1
/// ```
/// ->
/// ```
///   %2 = begin_borrow %0
///   %3 = unchecked_ref_cast %2 to $D
///   // ... uses of %3
///   end_borrow %2
///   destroy_value %0
/// ```
/// Besides enabling combining the casts, this lets IRGen emit a native release of the original
/// reference instead of e.g. a `swift_bridgeObjectRelease`.
private func tryRemoveBorrowedForwardingCast(beginBorrow: BeginBorrowInst, _ context: SimplifyContext) -> Bool {
  guard let cast = beginBorrow.borrowedValue as? SingleValueInstruction & UnaryInstruction,
        cast.operand.value.ownership == .owned
  else {
    return false
  }
  switch cast {
  case let cfi as ConvertFunctionInst where !cfi.withoutActuallyEscaping:
    break
  case is UncheckedRefCastInst, is UpcastInst:
    break
  default:
    return false
  }

  for use in cast.uses {
    switch use.instruction {
    case beginBorrow:
      for borrowUse in beginBorrow.uses {
        switch borrowUse.instruction {
        case is EndBorrowInst:
          break
        case is DebugValueInst where !context.preserveDebugInfo:
          break
        case let secondCfi as ConvertFunctionInst where !secondCfi.withoutActuallyEscaping:
          guard cast is ConvertFunctionInst else {
            return false
          }
        case is UncheckedRefCastInst:
          // An `unchecked_ref_cast` can cast from any reference type. Therefore it's fine to replace
          // its operand with the original operand of `cast`.
          guard cast is UncheckedRefCastInst || cast is UpcastInst else {
            return false
          }
        default:
          return false
        }
      }
    case is DestroyValueInst:
      break
    case is DebugValueInst where !context.preserveDebugInfo:
      break
    default:
      return false
    }
  }

  let fromValue = cast.operand.value

  // The type of the new borrow is different from the type of the original borrow. Therefore debug uses
  // of the original borrow must be salvaged, i.e. moved to `cast`, before replacing it.
  context.salvageDebugInfo(of: beginBorrow)
  let builder = Builder(before: beginBorrow, context)
  let newBorrow = builder.createBeginBorrow(of: fromValue,
                                            isLexical: beginBorrow.isLexical,
                                            hasPointerEscape: beginBorrow.hasPointerEscape,
                                            isFromVarDecl: beginBorrow.isFromVarDecl)
  beginBorrow.replace(with: newBorrow, context)

  // The remaining non-debug uses are all `destroy_value`s.
  cast.uses.ignoreDebugUses.replaceAll(with: fromValue, context)
  context.erase(instruction: cast)
  return true
}

/// Removes a borrow scope if the borrowed operand is already a guaranteed value.
/// ```
///   bb0(%0 : @guaranteed $T):
///     %1 = begin_borrow %0
///     // ... uses of %1
///     end_borrow %1
/// ```
/// ->
/// ```
///   bb0(%0 : @guaranteed $T):
///     // ... uses of %0
/// ```
private func tryReplaceInnerBorrowScope(beginBorrow: BeginBorrowInst, _ context: SimplifyContext) -> Bool {
  guard beginBorrow.scopeEndingOperands.allSatisfy({ $0.instruction is EndBorrowInst }) else {
    return false
  }
  beginBorrow.uses.ignore(usersOfType: EndBorrowInst.self).replaceAll(with: beginBorrow.borrowedValue, context)
  context.erase(instructionIncludingAllUsers: beginBorrow)
  return true
}

/// Removes the borrow scope of a value which has "none" ownership, e.g. a `thin_to_thick_function`
/// (or a `convert_function` of it) or an aggregate of such values:
/// ```
///   %1 = thin_to_thick_function %0
///   %2 = convert_function %1         // ownership: none
///   %3 = struct $S (%2)              // ownership: none
///   %4 = begin_borrow [lexical] %3
///   // ... uses of %4
///   end_borrow %4
/// ```
/// ->
/// ```
///   %1 = thin_to_thick_function %0
///   %2 = convert_function %1
///   %3 = struct $S (%2)
///   // ... uses of %3
/// ```
/// Such values don't need a lifetime and are compatible with guaranteed values. Therefore the
/// `begin_borrow` is not needed. This enables e.g. folding a `struct_extract` of the `struct`.
private func removeBorrowOfNoneValue(beginBorrow: BeginBorrowInst, _ context: SimplifyContext) {
  let borrowedValue = beginBorrow.borrowedValue
  guard borrowedValue.ownership == .none,
        // For simplicity don't go into the trouble of removing reborrow phi arguments.
        beginBorrow.uses.filter(usersOfType: BranchInst.self).isEmpty,
        // An instruction which produces a guaranteed value regardless of its operand ownership, e.g.
        // `implicitactor_to_opaqueisolation_cast`, needs a borrow scope for its result.
        !beginBorrow.uses.contains(where: { $0.instruction.hasGuaranteedResultOwnership }),
        // Don't remove the borrow if the "none" ownership is faked by an `unchecked_ownership`.
        // Checked last, because it's the most expensive check.
        borrowedValue.hasGenuineNoneOwnership(context)
  else {
    return
  }
  beginBorrow.uses.ignore(usersOfType: EndBorrowInst.self).replaceAll(with: borrowedValue, context)
  context.erase(instructionIncludingAllUsers: beginBorrow)
}

private extension Instruction {
  /// True if this is not a borrow introducer, but its result has "guaranteed" ownership even if
  /// the operand has "none" ownership.
  var hasGuaranteedResultOwnership: Bool {
    switch self {
    case is BorrowedFromInst, is FunctionExtractIsolationInst, is ImplicitActorToOpaqueIsolationCastInst:
      return true
    default:
      return false
    }
  }
}

/// Replace
/// ```
///   %1 = begin_borrow %0
///   %2 = struct_extract %1     // a chain of forwarding instructions
///   %3 = copy_value %1
///   // ... uses of %3
///   end_borrow %1
/// ```
/// with
/// ```
///   %1 = copy_value %0
///   %3 = destructure_struct %0 // owned version of the forwarding instructions
///   // ... uses of %3
/// ```
private func tryReplaceCopy(
  of forwardedValue: Value,
  withCopiedOperandOf beginBorrow: BeginBorrowInst,
  _ context: SimplifyContext
) -> Bool {
  guard let singleUser = forwardedValue.uses.ignore(usersOfType: EndBorrowInst.self).singleUse?.instruction,
        let copy = singleUser as? CopyValueInst,
        copy.parentBlock == beginBorrow.parentBlock else {
    return false
  }
  let builder = Builder(before: beginBorrow, context)
  let copiedOperand = builder.createCopyValue(operand: beginBorrow.borrowedValue)
  let forwardedOwnedValue = replaceGuaranteed(value: beginBorrow, withOwnedValue: copiedOperand, context)
  copy.replace(with: forwardedOwnedValue, context)
  context.erase(instructionIncludingAllUsers: beginBorrow)
  return true
}

/// Replace
/// ```
///   %1 = begin_borrow %0
///   %2 = struct_extract %1     // a chain of forwarding instructions
///   // ... uses of %2
///   end_borrow %1
///   destroy_value %1           // the only other use of %0 beside begin_borrow
/// ```
/// with
/// ```
///   %2 = destructure_struct %0 // owned version of the forwarding instructions
///   // ... uses of %2
///   destroy_value %2
/// ```
private func convertAllUsesToOwned(of beginBorrow: BeginBorrowInst, _ context: SimplifyContext) {
  let forwardedOwnedValue = replaceGuaranteed(value: beginBorrow, withOwnedValue: beginBorrow.borrowedValue, context)
  beginBorrow.borrowedValue.replaceAllDestroys(with: forwardedOwnedValue, context)
  context.erase(instructionIncludingAllUsers: beginBorrow)
}

extension Value {
  /// Returns the last value of a (potentially empty) forwarding chain where all operands can be
  /// converted to "owned" ownership.
  /// For example, returns %3 for the following def-use chain:
  /// ```
  ///   %1 = struct_extract %self, #someField
  ///   %2 = tuple_extract %1, 0
  ///   %3 = struct $S(%2)   // %3 has no forwarding users
  /// ```
  /// Returns self if this value has no uses which are ForwardingInstructions.
  func lookThroughOwnedConvertibaleForwardingChain() -> Value {
    if let singleUse = uses.ignore(usersOfType: EndBorrowInst.self).ignoreDebugUses.ignoreTypeDependence.singleUse,
       let fwdInst = singleUse.instruction as? (SingleValueInstruction & ForwardingInstruction),
       fwdInst.ownership != .none,
       fwdInst.canConvertToOwned,
       fwdInst.isSingleForwardedOperand(singleUse),
       fwdInst.parentBlock == parentBlock
    {
      return fwdInst.lookThroughOwnedConvertibaleForwardingChain()
    }
    return self
  }
}

private extension Value {
  var allUsesCanBeConvertedToOwned: Bool {
    let relevantUses = uses.ignore(usersOfType: EndBorrowInst.self)
    return relevantUses.allSatisfy { $0.canAccept(ownership: .owned) }
  }

  func isDestroyed(after nonDestroyUser: Instruction) -> Bool {
    return uses.singleUser(notOfType: DestroyValueInst.self) == nonDestroyUser &&
           nonDestroyUser.dominates(destroysOf: self)
  }

  func replaceAllDestroys(with replacement: Value, _ context: SimplifyContext) {
    uses.filter(usersOfType: DestroyValueInst.self).replaceAll(with: replacement, context)
  }
}

private extension Instruction {
  func dominates(destroysOf value: Value) -> Bool {
    // In instruction simplification we don't have a domtree. Therefore do a simple dominance
    // check based on same-block relations.
    if parentBlock == value.parentBlock {
      // The value and instruction are in the same block. All uses are dominated by both.
      return true
    }
    let destroys = value.uses.filter(usersOfType: DestroyValueInst.self)
    return destroys.allSatisfy({ $0.instruction.parentBlock == parentBlock})
  }
}

private extension ForwardingInstruction {
  func isSingleForwardedOperand(_ operand: Operand) -> Bool {
    switch self {
    case is StructInst, is TupleInst:
      // TODO: we could move that logic to StructInst/TupleInst.singleForwardedOperand.
      return operands.lazy.map({ $0.value.type }).hasSingleNonTrivialElement(at: operand.index, in: parentFunction)
    default:
      if let sfo = singleForwardedOperand {
        return sfo == operand
      }
      return false
    }
  }
}

/// Replaces a guaranteed value with an owned value.
///
/// If the `value`'s use is a ForwardingInstruction (or forwarding instruction chain),
/// it is converted to an owned version of the forwarding instruction (or instruction chain).
///
/// Returns the last owned value in a forwarding-chain or `ownedValue` if `value` has
/// no forwarding uses.
func replaceGuaranteed(value: SingleValueInstruction, withOwnedValue ownedValue: Value, _ context: SimplifyContext) -> Value {
  var result = ownedValue
  var numForwardingUses = 0
  for use in value.uses {

    switch use.instruction {
    case let tei as TupleExtractInst:
      numForwardingUses += 1
      let dti = Builder(before: tei, context).createDestructureTuple(tuple: ownedValue)
      result = replaceGuaranteed(value: tei, withOwnedValue: dti.results[tei.fieldIndex], context)
      context.erase(instruction: tei)
    case let sei as StructExtractInst:
      numForwardingUses += 1
      let dsi = Builder(before: sei, context).createDestructureStruct(struct: ownedValue)
      result = replaceGuaranteed(value: sei, withOwnedValue: dsi.results[sei.fieldIndex], context)
      context.erase(instruction: sei)
    case let fwdInst as (SingleValueInstruction & ForwardingInstruction) where
         fwdInst.isSingleForwardedOperand(use) && fwdInst.ownership != .none:
      // Other forwarding instructions beside tuple_extract and struct_extract.
      // Note that a forwarding instruction with a "none" result, e.g. a value hint
      // `unchecked_ownership %x, forwarding: @none`, is not part of the forwarding chain. It's
      // handled like any other (instantaneous) use.
      numForwardingUses += 1
      use.set(to: ownedValue, context)
      fwdInst.setForwardingOwnership(to: .owned, context)
      result = replaceGuaranteed(value: fwdInst, withOwnedValue: fwdInst, context)
    case is EndBorrowInst:
      break
    default:
      precondition(use.canAccept(ownership: .owned))
      use.set(to: ownedValue, context)
    }
  }
  precondition(numForwardingUses <= 1, "guaranteed value must not have multiple forwarding uses")
  return result
}

private extension ForwardingInstruction {
  var canConvertToOwned: Bool {
    switch self {
    case let si as StructExtractInst:
      if si.struct.type.isMoveOnly {
        // We cannot easily convert a struct_extract to a destructure_struct of a move-only type, because
        // the deinit would get lost.
        return false
      }
      let structFields = si.struct.type.getNominalFields(in: parentFunction)
      return structFields?.hasSingleNonTrivialElement(at: si.fieldIndex, in: parentFunction) ?? false
    case let ti as TupleExtractInst:
      return ti.tuple.type.tupleElements.hasSingleNonTrivialElement(at: ti.fieldIndex, in: parentFunction)
    default:
      return canForwardOwnedValues
    }
  }
}

private extension Collection where Element == Type {
  func hasSingleNonTrivialElement(at nonTrivialElementIndex: Int, in function: Function) -> Bool {
    for (elementIdx, elementTy) in self.enumerated() {
      if elementTy.isTrivial(in: function) != (elementIdx != nonTrivialElementIndex) {
        return false
      }
    }
    return true
  }
}
