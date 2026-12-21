//===--- UnownedCopyElimination.swift -------------------------------------===//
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

/// Removes `copy_value`s of unowned values which are not needed to keep the referenced object alive.
///
/// An unowned value cannot be used directly in OSSA - it must be copied first. The most important
/// source of such copies is the self argument of an `@objc` thunk, which the ObjC calling convention
/// passes as unowned:
/// ```
///   sil @thunk : $@convention(objc_method) (C) -> () {
///   bb0(%0 : @unowned $C):
///     %1 = copy_value %0
///     %2 = apply %f(%1) : $@convention(method) (@guaranteed C) -> ()
///     destroy_value %1
/// ```
/// ->
/// ```
///   sil @thunk : $@convention(objc_method) (C) -> () {
///   bb0(%0 : @unowned $C):
///     %1 = unchecked_ownership_conversion %0, @unowned to @guaranteed
///     %2 = apply %f(%1) : $@convention(method) (@guaranteed C) -> ()
///     end_borrow %1
/// ```
///
/// The copy is only needed if the object can be released within the lifetime of the copy. At the
/// `copy_value` the object must be alive, which means that _something else_ is holding a reference to
/// it. If nothing in the liverange can drop a reference, that other reference is still holding the
/// object at the end of the liverange and the copy - and with it a retain/release pair - is redundant.
///
/// The optimization can be done if:
/// * All (forward-extended) uses of the copy support guaranteed ownership.
/// * The (forward-extended) lifetime of the copy ends with `destroy_value`(s).
/// * No instruction within that lifetime can release the referenced object.
///
/// The same applies to a `load [copy]`: at the load the memory location holds a reference to the
/// object. If nothing in the liverange can drop a reference, the object is kept alive - even if the
/// memory location is modified, e.g. by moving its value to somewhere else:
/// ```
///   %1 = load [copy] %0
///   %2 = apply %f(%1) : $@convention(method) (@guaranteed C) -> ()
///   destroy_value %1
/// ```
/// ->
/// ```
///   %1 = load_borrow %0
///   %2 = unchecked_ownership_conversion %1, @guaranteed to @unowned
///   end_borrow %1
///   %3 = unchecked_ownership_conversion %2, @unowned to @guaranteed
///   %4 = apply %f(%3) : $@convention(method) (@guaranteed C) -> ()
///   end_borrow %3
/// ```
/// Note that the `load_borrow` cannot extend over the whole liverange because the memory location
/// may be modified within the liverange.
///
/// Also, a copy of a guaranteed or unowned value is not needed if it is only passed to unowned uses,
/// e.g. the self argument of an ObjC method call:
/// ```
///   %2 = load_borrow %0
///   %3 = copy_value %2
///   end_borrow %2
///   %4 = objc_method %3, #C.foo!foreign
///   %5 = apply %4(%3) : $@convention(objc_method) (C) -> ()
///   destroy_value %3
/// ```
/// ->
/// ```
///   %2 = load_borrow %0
///   %3 = unchecked_ownership_conversion %2, @guaranteed to @unowned
///   end_borrow %2
///   %4 = objc_method %3, #C.foo!foreign
///   %5 = apply %4(%3) : $@convention(objc_method) (C) -> ()
/// ```
/// An unowned use only requires that the object is alive at the use. If the callee (potentially)
/// releases the object, it must retain the unowned argument first. Therefore it's sufficient that
/// nothing _before_ an unowned use can release the object.
///
/// This pass runs immediately before the `OwnershipModelEliminator`, which is the point where the
/// implicit retain of an unowned value would become explicit.
///
let unownedCopyElimination = FunctionPass(name: "unowned-copy-elimination") {
  (function: Function, context: FunctionPassContext) in

  if !function.hasOwnership {
    return
  }

  var changed = false

  // Visit copies in reverse order, because copy lifetimes are typically nested, e.g. the argument
  // copies in an `@objc` thunk:
  // ```
  //   %2 = copy_value %0
  //   %3 = copy_value %1
  //   apply %f(%2, %3)
  //   destroy_value %3    // blocks the optimization of `%2`, unless `%3` is optimized first
  //   destroy_value %2
  // ```
  for inst in function.reversedInstructions {
    switch inst {
    case let copy as CopyValueInst:
      switch copy.fromValue.ownership {
      case .guaranteed, .unowned:
        if !context.continueWithNextSubpassRun(for: copy) {
          return
        }
        if removeCopyWithOnlyUnownedUses(copy: copy, context) {
          changed = true
        } else if copy.fromValue.ownership == .unowned && optimize(copy: copy, context) {
          changed = true
        }
      case .owned, .none:
        break
      }
    case let load as LoadInst where load.loadOwnership == .copy:
      if !context.continueWithNextSubpassRun(for: load) {
        return
      }
      if optimize(load: load, context) {
        changed = true
      }
    default:
      break
    }
  }

  if changed {
    updateBorrowedFrom(in: function, context)
  }
}

private func optimize(copy: CopyValueInst, _ context: FunctionPassContext) -> Bool {
  return replaceWithGuaranteedValue(copy, context) { _ in copy.fromValue }
}

private func optimize(load: LoadInst, _ context: FunctionPassContext) -> Bool {
  return replaceWithGuaranteedValue(load, context) { builder in
    let loadBorrow = builder.createLoadBorrow(fromAddress: load.address)
    let unownedValue = builder.createUncheckedOwnershipConversion(operand: loadBorrow, resultOwnership: .unowned)
    builder.createEndBorrow(of: loadBorrow)
    return unownedValue
  }
}

/// Replaces the owned `value` - a `copy_value` or `load [copy]` - with a guaranteed value which is
/// converted from the unowned value created by `createUnownedValue`.
private func replaceWithGuaranteedValue(_ value: SingleValueInstruction,
                                        _ context: FunctionPassContext,
                                        createUnownedValue: (Builder) -> Value) -> Bool
{
  var conversion = OwnedToGuaranteedConversion(context)
  defer { conversion.deinitialize() }
  if !conversion.collectUses(of: value) {
    return false
  }

  assert(!conversion.ends.isEmpty, "OSSA lifetime must be complete")

  if mayReleaseReferencedObject(of: value, endingAt: conversion.ends, context) {
    // If the value - and all its forwarded values - are only used by unowned uses, it's sufficient
    // that nothing _before_ those uses can release the object (see `removeCopyWithOnlyUnownedUses`).
    var unownedUses = Stack<Instruction>(context)
    defer { unownedUses.deinitialize() }
    if !collectOnlyUnownedUses(of: value, forwardedVia: conversion, to: &unownedUses) ||
       mayReleaseReferencedObject(of: value, before: unownedUses, context)
    {
      return false
    }
  }

  let builder = Builder(before: value, context)
  let borrow = builder.createUncheckedOwnershipConversion(operand: createUnownedValue(builder),
                                                          resultOwnership: .guaranteed)
  value.replace(with: borrow, context)

  var liverange = InstructionRange(begin: borrow, ends: conversion.ends, context)
  defer { liverange.deinitialize() }

  conversion.createEndBorrows(for: borrow, atEndOf: liverange)
  conversion.changeOwnedToGuaranteed(outerScopes: [.uncheckOwnershipConversion(borrow)], within: liverange)
  return true
}

/// Removes a copy of a guaranteed or unowned value which is only used by unowned uses (besides its
/// destroys and debug uses).
private func removeCopyWithOnlyUnownedUses(copy: CopyValueInst, _ context: FunctionPassContext) -> Bool {
  var unownedUses = Stack<Instruction>(context)
  defer { unownedUses.deinitialize() }

  for use in copy.uses {
    switch use.ownership {
    case .unownedInstantaneousUse:
      unownedUses.push(use.instruction)
    case .debugUse:
      break
    case .destroyingConsume where use.instruction is DestroyValueInst:
      break
    default:
      return false
    }
  }
  // A copy which is only destroyed is handled by other optimizations.
  if unownedUses.isEmpty {
    return false
  }

  if mayReleaseReferencedObject(of: copy, before: unownedUses, context) {
    return false
  }

  let unownedValue: Value
  if copy.fromValue.ownership == .unowned {
    unownedValue = copy.fromValue
  } else {
    let builder = Builder(before: copy, context)
    unownedValue = builder.createUncheckedOwnershipConversion(operand: copy.fromValue, resultOwnership: .unowned)
  }
  for use in copy.uses {
    if let destroy = use.instruction as? DestroyValueInst {
      context.erase(instruction: destroy)
    }
  }
  copy.replace(with: unownedValue, context)
  return true
}

/// Collects the non-lifetime-ending uses of the owned `value` and of its forwarded owned values.
/// Returns false if any of those uses is not an unowned (or debug) use, e.g. a guaranteed argument
/// of an apply, or if there are no unowned uses at all.
/// For example, a `load [copy]` of an Optional which is unwrapped and then used as the self
/// argument of an ObjC method call:
/// ```
///   %1 = load [copy] %0
///   switch_enum %1, case #Optional.some: bb1, case #Optional.none: bb2
/// bb1(%3 : @owned $C):
///   %4 = objc_method %3, #C.foo!foreign      // unowned use
///   %5 = apply %4(%3)                        // unowned use
///   destroy_value %3
/// ```
private func collectOnlyUnownedUses(of value: SingleValueInstruction,
                                    forwardedVia conversion: OwnedToGuaranteedConversion,
                                    to unownedUses: inout Stack<Instruction>) -> Bool
{
  func collect(usesOf v: Value, _ unownedUses: inout Stack<Instruction>) -> Bool {
    for use in v.uses where !use.endsLifetime {
      switch use.ownership {
      case .unownedInstantaneousUse:
        unownedUses.push(use.instruction)
      case .debugUse:
        break
      default:
        return false
      }
    }
    return true
  }

  if !collect(usesOf: value, &unownedUses) {
    return false
  }
  for forwardingUse in conversion.forwardingUses {
    switch forwardingUse.instruction {
    case is DestroyValueInst:
      break
    case let forwardingInst as ForwardingInstruction:
      for result in forwardingInst.forwardedResults where result.ownership == .owned {
        if !collect(usesOf: result, &unownedUses) {
          return false
        }
      }
    default:
      // E.g. a store which is converted to a `store_borrow`. The stored value is used via the
      // stack location.
      return false
    }
  }
  return !unownedUses.isEmpty
}

/// Returns true if any instruction between the `copy` and `uses` - excluding the `uses`
/// themselves - can drop a reference to the object which `copy` refers to.
private func mayReleaseReferencedObject(of copy: SingleValueInstruction,
                                        before uses: Stack<Instruction>,
                                        _ context: FunctionPassContext) -> Bool
{
  var worklist = InstructionWorklist(context)
  defer { worklist.deinitialize() }

  for use in uses {
    worklist.pushPredecessors(of: use, ignoring: copy)
  }

  let calleeAnalysis = context.calleeAnalysis

  while let inst = worklist.pop() {
    // Note that a use which is followed by another use is checked when it's reached from the later use.
    if inst.mayReleaseAnyObject(calleeAnalysis), !inst.isBalancedDestroy(of: copy) {
      return true
    }
    worklist.pushPredecessors(of: inst, ignoring: copy)
  }
  return false
}

/// Returns true if any instruction between `value` and `ends` can drop a reference to the
/// object which `value` refers to.
private func mayReleaseReferencedObject(of value: SingleValueInstruction,
                                        endingAt ends: IterableInstructionSet,
                                        _ context: FunctionPassContext) -> Bool
{
  var worklist = InstructionWorklist(context)
  defer { worklist.deinitialize() }

  for endInst in ends {
    worklist.pushPredecessors(of: endInst, ignoring: value)
  }

  let calleeAnalysis = context.calleeAnalysis

  while let inst = worklist.pop() {
    if inst.mayReleaseAnyObject(calleeAnalysis),
       // Destroys of the value's own (forward-extended) lifetime are replaced by `end_borrow`s -
       // or erased - by this optimization. This includes interior destroys, e.g. of a decomposed
       // aggregate where only the last field's destroy ends the liverange, and `destroy_addr`s of
       // a stack location to which the value is stored (the `store` becomes a `store_borrow`).
       !ends.contains(inst),
       !inst.isBalancedDestroy(of: value)
    {
      return true
    }
    worklist.pushPredecessors(of: inst, ignoring: value)
  }
  return false
}

private extension Instruction {
  /// Conservatively, whether this instruction can drop a reference to any object.
  ///
  /// This is like `mayRelease`, except that an `apply` is only releasing if the computed side effects
  /// of its callees say so. `mayRelease` is true for _all_ applies, which would be far too
  /// conservative here: a call which takes the copied value as a guaranteed argument is by far the
  /// most common thing to find in such a liverange.
  func mayReleaseAnyObject(_ calleeAnalysis: CalleeAnalysis) -> Bool {
    if let apply = self as? FullApplySite {
      return calleeAnalysis.getSideEffects(ofApply: apply).ownership.destroy
    }
    if let ownershipConversion = self as? UncheckedOwnershipConversionInst,
       ownershipConversion.ownership == .guaranteed
    {
      // Converting to guaranteed just re-interprets the ownership of the operand. Unlike a
      // conversion to owned or unowned it cannot release anything.
      return false
    }
    if let destroy = self as? DestroyValueInst, destroy.isDeadEnd {
      // A dead-end destroy is a no-op which only marks the end of a lifetime in a dead-end block.
      return false
    }
    return mayRelease
  }

  /// True if this is a `destroy_value` of a value which is copied - directly or indirectly - from
  /// `copy` (a `copy_value` or `load [copy]`).
  ///
  /// Such a destroy is balanced by its own `copy_value`, so it cannot drop the reference which
  /// `copy` is about to give up. For example:
  /// ```
  ///   %1 = copy_value %0        // the copy to remove
  ///   %2 = copy_value %1
  ///   destroy_value %2          // balanced by `%2 = copy_value %1`
  ///   ...
  ///   destroy_value %1
  /// ```
  func isBalancedDestroy(of copy: SingleValueInstruction) -> Bool {
    guard let destroy = self as? DestroyValueInst else {
      return false
    }
    var value = destroy.destroyedValue
    while let intermediateCopy = value as? CopyValueInst {
      if intermediateCopy == copy {
        return true
      }
      value = intermediateCopy.fromValue
    }
    return false
  }
}
