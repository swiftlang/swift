//===--- CopyToBorrowOptimization.swift ------------------------------------==//
//
// This source file is part of the Swift.org open source project
//
// Copyright (c) 2014 - 2024 Apple Inc. and the Swift project authors
// Licensed under Apache License v2.0 with Runtime Library Exception
//
// See https://swift.org/LICENSE.txt for license information
// See https://swift.org/CONTRIBUTORS.txt for the list of Swift project authors
//
//===----------------------------------------------------------------------===//

import AST
import SIL

/// 1. replaces a `load [copy]` with a `load_borrow` if possible:
///
/// ```
///   %1 = load [copy] %0
///   // no writes to %0
///   destroy_value %1
/// ```
/// ->
/// ```
///   %1 = load_borrow %0
///   // no writes to %0
///   end_borrow %1
/// ```
///
/// 2. removes a `copy_value` where the source is a guaranteed value, if possible:
///
/// ```
///   %1 = copy_value %0   // %0 = a guaranteed value
///   // uses of %1
///   destroy_value %1     // borrow scope of %0 is still valid here
/// ```
/// ->
/// ```
///   // uses of %0
/// ```
///
///    If the source is an owned value, the `copy_value` is replaced by a `begin_borrow` of the source:
///
/// ```
///   %1 = copy_value %0   // %0 = an owned value
///   // uses of %1
///   destroy_value %1     // %0 is still alive here
/// ```
/// ->
/// ```
///   %1 = begin_borrow %0
///   // uses of %1
///   end_borrow %1
/// ```
///    If %0 is destroyed within the liverange of %1 in a dead-end block, the `destroy_value` of %0 is
///    sunk to the end of the liverange of %1 in that block (see `trySinkDestroys`).

/// The optimization can be done if:
/// * In case of a `load`: during the (forward-extended) lifetime of the loaded value the
///                       memory location is not changed.
/// * In case of a `copy_value`: the lifetime of the source operand extends - or can be extended to -
///                       the lifetime of the copied value.
/// * All (forward-extended) uses of the load or copy support guaranteed ownership. This includes stores
///     to stack locations which can be converted to `store_borrow`.
/// * The (forward-extended) lifetime of the load or copy ends with `destroy_value`(s).
///
/// For a `copy_value` of a guaranteed value, the (forward-extended) copy may also have consuming uses
/// which don't support guaranteed ownership. Then a new copy is inserted at each such use. This avoids
/// the copy on paths where it is only destroyed:
/// ```
///   %1 = copy_value %0   // %0 = a guaranteed value
///   cond_br %c, bb1, bb2
///   bb1:
///     destroy_value %1
///   bb2:
///     apply %consume(%1)
/// ```
/// ->
/// ```
///   cond_br %c, bb1, bb2
///   bb1:
///   bb2:
///     %2 = copy_value %0
///     apply %consume(%2)
/// ```
///
/// As an additional related optimization, "dead" `copy_value` instructions are removed:
/// ```
///   %2 = copy_value %1
///   ...                // no deinit barriers here
///   destroy_value %2   // the only use of %2
/// ```
///
/// 3. removes the store of the non-trivial field of a `store [assign]` if this field is stored back
///    unchanged from a `load [copy]` of the same memory location, e.g. when updating trivial fields of
///    a struct:
///
/// ```
///   %1 = load [copy] %0
///   (%2, %3) = destructure_struct %1    // %2 is non-trivial, %3 is trivial
///   // no writes to %0
///   %4 = struct $S (%2, %newTrivialField)
///   store %4 to [assign] %0
/// ```
/// ->
/// ```
///   %1 = struct_element_addr %0, #S.nonTrivialField
///   %2 = load_borrow %1
///   end_borrow %2
///   %3 = struct_element_addr %0, #S.trivialField
///   store %newTrivialField to [trivial] %3
/// ```
/// This doesn't shorten the lifetime of any object, because all references of the loaded value are
/// still in the memory location. Therefore, unlike destroy hoisting, it doesn't need to respect
/// deinit barriers.
/// Splitting the load and store doesn't work for enums where projecting the payload address is
/// destructive. Such cases are handled by `lateCopyToBorrowOptimization`.
///
/// 4. replaces a `store [init]` of an owned value to a stack location, which is only read and
///    finally destroyed, with a `store_borrow`:
///
/// ```
///   store %0 to [init] %1             // %1 = alloc_stack
///   apply %f(%1)                      // @in_guaranteed
///   destroy_addr %1
/// ```
/// ->
/// ```
///   %2 = store_borrow %0 to %1
///   apply %f(%2)
///   end_borrow %2
///   destroy_value %0
/// ```
/// This avoids re-loading the value from memory for destroying it.
/// The optimization is not done if the stack location is read by a `load` (also through projections).
/// dead-object-elimination and redundant-load-elimination can completely remove such an `alloc_stack`,
/// which is better than converting the `store` to a `store_borrow`.
/// This optimization is also not done in raw SIL, because it would prevent LifetimeResolution from
/// turning copies out of the stack location into takes.
///
let copyToBorrowOptimization = FunctionPass(name: "copy-to-borrow-optimization") {
  (function: Function, context: FunctionPassContext) in

  guard function.hasOwnership else {
    return
  }

  var changed = false

  // Replacing a `load [copy]` with a `load_borrow` turns its `destroy_value`s into `end_borrow`s,
  // which - unlike a `destroy_value` - don't block the replacement of another `load [copy]` from
  // the same memory region (see `EndBorrowInst.mayInvalidate`). Therefore iterate until there is
  // nothing left to do.
  var changedInIteration: Bool
  repeat {
    changedInIteration = false

    for inst in function.instructions {
      switch inst {
      case let load as LoadInst where load.loadOwnership == .copy:
        if !context.continueWithNextSubpassRun(for: load) {
          return
        }
        if optimize(load: load, context) {
          changedInIteration = true
        } else if optimizeLoadStorePair(load: load, context) {
          changedInIteration = true
        }
      case let copy as CopyValueInst:
        if !context.continueWithNextSubpassRun(for: copy) {
          return
        }
        if optimize(copy: copy, context) {
          changedInIteration = true
          break
        }
        if removeDead(copy: copy, context) {
          changedInIteration = true
        }
      case let store as StoreInst:
        if !context.continueWithNextSubpassRun(for: store) {
          return
        }
        if optimize(store: store, context) {
          changedInIteration = true
        }
      default:
        break
      }
    }
    changed = changed || changedInIteration
  } while changedInIteration

  if changed {
    updateBorrowedFrom(in: function, context)
  }
}

/// Like the load-store pair optimization (3.) in `copyToBorrowOptimization`, but also handles enums
/// where projecting the payload address is destructive:
///
/// ```
///   %1 = load [copy] %0
///   %2 = unchecked_enum_data %1, #E.a
///   (%3, %4) = destructure_struct %2    // %3 is non-trivial, %4 is trivial
///   // no writes to %0
///   %5 = struct $S (%3, %newTrivialField)
///   %6 = enum $E, #E.a, %5
///   store %6 to [assign] %0
/// ```
/// ->
/// ```
///   %1 = load_borrow %0
///   %2 = unchecked_enum_data %1, #E.a
///   (%3, %4) = destructure_struct %2
///   %5 = struct $S (%3, %newTrivialField)
///   %6 = enum $E, #E.a, %5
///   %7 = unchecked_ownership %6, forwarding: @none
///   end_borrow %1
///   store %7 to [trivial] %0
/// ```
/// The `store [trivial]` of a non-trivial value is not checked by the ownership verifier. This is
/// correct because the stored value contains the same (single) reference as the old value in memory.
/// The pass must run right before the `OwnershipModelEliminator` so that other OSSA passes are not
/// confused by the unsafe ownership instructions.
///
let lateCopyToBorrowOptimization = FunctionPass(name: "late-copy-to-borrow-optimization") {
  (function: Function, context: FunctionPassContext) in

  guard function.hasOwnership else {
    return
  }

  var changed = false
  for inst in function.instructions {
    switch inst {
    case let load as LoadInst where load.loadOwnership == .copy:
      if !context.continueWithNextSubpassRun(for: load) {
        return
      }
      if unsafeOptimizeLoadStorePair(load: load, context) {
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

private typealias LoadConsumers = Stack<(Instruction, constructionPath: SmallProjectionPath)>

private func optimizeLoadStorePair(load: LoadInst, _ context: FunctionPassContext) -> Bool {
  var consumers = LoadConsumers(context)
  defer { consumers.deinitialize() }

  guard let destructionPath = analyzeLoadStorePair(load: load, consumers: &consumers,
                                                   splitLoad: true, context)
  else {
    return false
  }

  let elementLoad = load.split(alongPath: destructionPath, context)

  let loadBorrow = Builder(before: elementLoad, context).createLoadBorrow(fromAddress: elementLoad.address)

  for (endInst, constructionPath) in consumers {
    switch endInst {
    case let store as StoreInst:
      assert(store.storeOwnership == .assign, "only store [assign] is accepted in walkDownConstruction")
      let elementStore = store.split(alongPath: constructionPath, context)
      assert(elementLoad.type == elementStore.source.type, "something went wrong with projections")
      Builder(before: elementStore, context).createEndBorrow(of: loadBorrow)
      context.erase(instruction: elementStore)
    case let destroy as DestroyValueInst:
      Builder(before: destroy, context).createEndBorrow(of: loadBorrow)
      context.erase(instruction: destroy)
    default:
      fatalError("unexpected end instruction")
    }
  }

  convertToGuaranteedForwardingChain(value: elementLoad, loadBorrow: loadBorrow, context)

  elementLoad.replace(with: loadBorrow, context)
  return true
}

private func unsafeOptimizeLoadStorePair(load: LoadInst, _ context: FunctionPassContext) -> Bool {
  var consumers = LoadConsumers(context)
  defer { consumers.deinitialize() }

  guard analyzeLoadStorePair(load: load, consumers: &consumers, splitLoad: false, context) != nil else {
    return false
  }

  let loadBorrow = Builder(before: load, context).createLoadBorrow(fromAddress: load.address)

  for (endInst, _) in consumers {
    switch endInst {
    case let store as StoreInst:
      assert(store.storeOwnership == .assign, "only store [assign] is accepted in walkDownConstruction")
      let builder = Builder(before: store, context)
      let uncheckedSource = builder.createUncheckedOwnership(operand: store.source, forwardingOwnership: .none)
      builder.createEndBorrow(of: loadBorrow)
      store.sourceOperand.set(to: uncheckedSource, context)
      store.set(ownership: .trivial, context)
    case let destroy as DestroyValueInst:
      Builder(before: destroy, context).createEndBorrow(of: loadBorrow)
      context.erase(instruction: destroy)
    default:
      fatalError("unexpected end instruction")
    }
  }

  convertToGuaranteedForwardingChain(value: load, loadBorrow: loadBorrow, context)

  load.replace(with: loadBorrow, context)
  return true
}

/// Checks if the non-trivial part of the loaded value is only stored back unchanged to the same memory
/// location (or destroyed) and that the memory is not written in between.
/// Returns the projection path of the non-trivial part in the loaded value and collects the `store`s
/// and `destroy_value`s in `consumers`.
/// If the loaded address is a projection of a borrowed reference, the borrow scope is extended to
/// enclose the load-store pair.
/// If `splitLoad` is true, the load and the stores will be split along the projection path. This
/// requires that projecting enum payload addresses is not destructive and that the loaded enum is
/// known to be of the projected case on all paths.
private func analyzeLoadStorePair(load: LoadInst,
                                  consumers: inout LoadConsumers,
                                  splitLoad: Bool,
                                  _ context: FunctionPassContext) -> SmallProjectionPath?
{
  // The "destruction path" is the projection path of the non-trivial part in the loaded value. The
  // "construction path" (one per store) is the projection path of the non-trivial part in the stored
  // value. The load and the store must access the same memory location, i.e. the loaded address plus
  // the destruction path must be equal to the store's address plus the construction path:
  // ```
  //   // struct Outer { var first: Int; var second: Inner }
  //   // struct Inner { var c: C; var i: Int }
  //   %1 = load [copy] %0 : $*Outer
  //   (%2, %3) = destructure_struct %1             // ----> destruction path:  s1
  //   (%4, %5) = destructure_struct %3             //    -> destruction path:  s1.s0
  //   %6 = struct $Inner (%4, %newI)               // ----> construction path: s0
  //   %7 = struct_element_addr %0, #Outer.second
  //   store %6 to [assign] %7                      // %0 + s1.s0 == %7 + s0
  // ```
  guard let destructionPath = walkDownDestruction(of: load, consumers: &consumers,
                                                  splitLoad: splitLoad)
  else {
    return nil
  }

  for (endInst, constructionPath) in consumers {
    if let store = endInst as? StoreInst {
      guard store.writesToAddress(of: load, destructionPath: destructionPath, constructionPath: constructionPath) else {
        return nil
      }
    }
  }

  if isMemoryWritten(between: load, and: consumers.lazy.map{ $0.0 }, context) {
    return nil
  }

  if let baseBorrow = load.address.beginBorrowOfAddress {
    var liverange = InstructionRange(begin: load, ends: consumers.lazy.map(\.0), context)
    defer { liverange.deinitialize() }
    guard extendBorrowScope(of: baseBorrow.value, toOverlap: liverange, context) else {
      return nil
    }
  }
  return destructionPath
}

private func walkDownDestruction(of value: Value,
                                 consumers: inout LoadConsumers,
                                 splitLoad: Bool
                                 ) -> SmallProjectionPath?
{
  if let singleDestructure = value.users.lazy.compactMap({ $0 as? DestructureOperation }).singleElement {
    guard let projection = singleDestructure.singleOwnedProjection,
          !splitLoad || !singleDestructure.isDestructive,
          let destructionPath = walkDownDestruction(of: projection.result, consumers: &consumers,
                                                    splitLoad: splitLoad)
    else {
      return nil
    }
    let newDestructurePath = destructionPath.push(projection.fieldKind, index: projection.index)

    // Besides the destructure, only guaranteed (non-consuming) uses and destroys are allowed.
    for use in value.uses.ignore(user: singleDestructure) {
      if use.endsLifetime {
        guard let destroy = use.instruction as? DestroyValueInst,
              // If the load is split, the enum payload projection is moved up to the load. This is only valid
              // if the loaded enum is known to be of that case. This is not the case if the value is destroyed
              // on another (non-dead-end) path, where it may have a different case.
              !splitLoad || destroy.isDeadEnd || !newDestructurePath.containsEnumCase
        else {
          return nil
        }
        consumers.append((destroy, constructionPath: SmallProjectionPath()))
      } else {
        guard use.canAccept(ownership: .guaranteed) else {
          return nil
        }
      }
    }
    return newDestructurePath
  } else {
    guard walkDownConstruction(of: value, path: SmallProjectionPath(), consumers: &consumers,
                               splitLoad: splitLoad)
    else {
      return nil
    }
    return SmallProjectionPath()
  }
}

private func walkDownConstruction(of value: Value,
                                  path: SmallProjectionPath,
                                  consumers: inout LoadConsumers,
                                  splitLoad: Bool
                                  ) -> Bool
{
  return value.uses.allSatisfy {
    walkDownConstruction(ofOperand: $0, path: path, consumers: &consumers,
                         splitLoad: splitLoad)
  }
}

private func walkDownConstruction(ofOperand use: Operand,
                                  path: SmallProjectionPath,
                                  consumers: inout LoadConsumers,
                                  splitLoad: Bool
                                  ) -> Bool
{
  guard use.endsLifetime else {
    return use.canAccept(ownership: .guaranteed)
  }
  guard use.instruction.operands.allSatisfy({ $0 == use || $0.value.ownership == .none }) else {
    return false
  }
  switch use.instruction {
  case let si as StructInst:
    return walkDownConstruction(of: si, path: path.push(.structField, index: use.index), consumers: &consumers,
                                splitLoad: splitLoad)
  case let ti as TupleInst:
    return walkDownConstruction(of: ti, path: path.push(.tupleField, index: use.index), consumers: &consumers,
                                splitLoad: splitLoad)
  case let ei as EnumInst:
    // The enum payload can be projected from the loaded address and not from the loaded value.
    // Therefore it's not sufficient to check for destructive enums only in `walkDownDestruction`.
    guard !splitLoad || !ei.type.isEnumWithDestructivePayloadProjection(in: ei.parentFunction) else {
      return false
    }
    return walkDownConstruction(of: ei, path: path.push(.enumCase, index: ei.caseIndex), consumers: &consumers,
                                splitLoad: splitLoad)
  case let store as StoreInst:
    // A `store [init]` to the loaded memory location is not a no-op, because it doesn't destroy the
    // old value. It adds a reference to the memory, e.g. in `p.initialize(to: p.pointee)` which
    // retains an unretained reference (the memory is reached via an unsafe pointer).
    guard store.storeOwnership == .assign else {
      return false
    }
    consumers.append((store, constructionPath: path))
    return true
  case is DestroyValueInst:
    consumers.append((use.instruction, constructionPath: path))
    return true
  default:
    return false
  }
}

/// Returns true if the memory location of `load` may be written or its access scope may end on any path
/// from the `load` to the `ends`.
private func isMemoryWritten(between load: LoadInst,
                             and ends: some Sequence<Instruction>,
                             _ context: FunctionPassContext) -> Bool
{
  let aliasAnalysis = context.aliasAnalysis
  var worklist = InstructionWorklist(context)
  defer { worklist.deinitialize() }

  for endInst in ends {
    worklist.pushPredecessors(of: endInst, ignoring: load)
  }

  while let inst = worklist.pop() {
    if inst.endsAccessScope(of: load) {
      // Ending the access scope is like a memory write: the `load_borrow` cannot outlive its access scope.
      return true
    }
    switch inst {
    case is FixLifetimeInst:
      break
    default:
      if inst.mayWrite(toAddress: load.address, aliasAnalysis) {
        return true
      }
    }
    worklist.pushPredecessors(of: inst, ignoring: load)
  }
  return false
}

private func convertToGuaranteedForwardingChain(value: Value, loadBorrow: LoadBorrowInst, _ context: FunctionPassContext) {
  for user in value.uses.endingLifetime.users {
    switch user {
    case let fwd as ForwardingInstruction & MultipleValueInstruction:
      convertToGuaranteedForwardingChain(value: fwd.singleOwnedResult!, loadBorrow: loadBorrow, context)
      fwd.setForwardingOwnership(to: .guaranteed, context)
    case let fwd as ForwardingInstruction & SingleValueInstruction:
      convertToGuaranteedForwardingChain(value: fwd, loadBorrow: loadBorrow, context)
      fwd.setForwardingOwnership(to: .guaranteed, context)
    default:
      fatalError("unsupported instruction")
    }
  }
}

private extension StoreInst {
  func writesToAddress(of load: LoadInst,
                       destructionPath: SmallProjectionPath,
                       constructionPath: SmallProjectionPath) -> Bool
  {
    let loadAccess = load.address.getAccessPath(fromInitialPath: destructionPath)
    let storeAccess = self.destination.getAccessPath(fromInitialPath: constructionPath)
    return loadAccess.isEqual(to: storeAccess)
  }
}

private extension Type {
  func isEnumWithDestructivePayloadProjection(in function: Function) -> Bool {
    (nominal as! EnumDecl).gettingPayloadAddressIsDestructive(in: function)
  }
}

private extension SmallProjectionPath {
  var containsEnumCase: Bool {
    let (kind, _, subPath) = pop()
    switch kind {
    case .root:      return false
    case .enumCase:  return true
    default:         return subPath.containsEnumCase
    }
  }
}

private extension MultipleValueInstruction {
  var singleOwnedResult: MultipleValueInstructionResult? {
    results.lazy.filter{ $0.ownership == .owned }.singleElement as? MultipleValueInstructionResult
  }
}

/// An instruction which projects (a part of) its owned operand.
private protocol DestructureOperation: Instruction {
  /// The single owned (= non-trivial) result together with its projection path component.
  /// Nil if there is no or more than one owned result.
  var singleOwnedProjection: (result: Value, fieldKind: SmallProjectionPath.FieldKind, index: Int)? { get }

  /// True if projecting the corresponding address is destructive.
  var isDestructive: Bool { get }
}

extension DestructureStructInst : DestructureOperation {
  var singleOwnedProjection: (result: Value, fieldKind: SmallProjectionPath.FieldKind, index: Int)? {
    singleOwnedResult.map { ($0, .structField, $0.index) }
  }
  var isDestructive: Bool { false }
}

extension DestructureTupleInst : DestructureOperation {
  var singleOwnedProjection: (result: Value, fieldKind: SmallProjectionPath.FieldKind, index: Int)? {
    singleOwnedResult.map { ($0, .tupleField, $0.index) }
  }
  var isDestructive: Bool { false }
}

extension UncheckedEnumDataInst : DestructureOperation {
  var singleOwnedProjection: (result: Value, fieldKind: SmallProjectionPath.FieldKind, index: Int)? {
    (self, .enumCase, caseIndex)
  }
  var isDestructive: Bool { self.enum.type.isEnumWithDestructivePayloadProjection(in: parentFunction) }
}

private func optimize(load: LoadInst, _ context: FunctionPassContext) -> Bool {
  var collectedUses = Uses(context)
  defer { collectedUses.deinitialize() }
  if !collectedUses.collectUses(of: load) {
    return false
  }

  // If the loaded address is a projection of a borrowed reference, the borrow scope of that reference
  // must enclose the whole lifetime of the new `load_borrow`.
  let baseBorrow = load.address.beginBorrowOfAddress

  // The liverange of the loaded value, including the liveranges of all forwarded values.
  //
  //   %1 = load [copy] %addr      -+ liverangeOfLoadedValue  -+ loadBorrowLiverange
  //   cond_br %c, bb2, bb3         |                          | (= sub-range of liverangeOfLoadedValue)
  // bb2:                           |                          |
  //   use(%1)                      |                          |
  //   destroy_value %1             |                         -+
  //   br bb4                       |
  // bb3: // = exit block           |                         -+ memoryOverwrittenBlocks
  //   store %x to %addr            |                          |
  //   destroy_value %1            -+                          |
  //   br bb4                                                 -+
  //
  var liverangeOfLoadedValue = InstructionRange(begin: load, ends: collectedUses.ends, context)
  defer { liverangeOfLoadedValue.deinitialize() }

  // All blocks within `liverangeOfLoadedValue` where the loaded memory may have been overwritten
  // (or its access scope has ended). Those are blocks which contain such a write and all blocks which
  // are reachable from them (within `liverangeOfLoadedValue`).
  // The `load_borrow`'s liverange (`loadBorrowLiverange`) ends before entering `memoryOverwrittenBlocks`.
  // At those exit blocks the original liverange is continued with a `copy_value` of the `load_borrow`.
  //
  var memoryOverwrittenBlocks = BasicBlockWorklist(context)
  defer { memoryOverwrittenBlocks.deinitialize() }

  collectInitialMemoryWriteBlocks(of: load,
                                  within: liverangeOfLoadedValue,
                                  into: &memoryOverwrittenBlocks,
                                  ignoreEndBorrowsOf: baseBorrow,
                                  ignoreDestroysOf: collectedUses.ends,
                                  context)

  memoryOverwrittenBlocks.propagateDown(toEndOf: liverangeOfLoadedValue)

  // The ends of the `load_borrow`'s liverange: the ends of `liverangeOfLoadedValue` which are not in
  // `memoryOverwrittenBlocks`.
  // It's not sufficient that an end is outside of `memoryOverwrittenBlocks`: it also has to be an end of
  // `liverangeOfLoadedValue`. For example, the `destroy_value` of a decomposed aggregate field is not an
  // end of the liverange if the other fields are destroyed later.
  let loadBorrowEnds = collectedUses.ends.atEndOf(liverangeOfLoadedValue).outsideOf(memoryOverwrittenBlocks)

  // If there are no such ends - e.g. if the memory is overwritten in the load's own block - there is
  // nothing left for a `load_borrow`. Note that this check must use exactly the same filters as
  // `loadBorrowLiverange`. Otherwise we could end up with a liverange without any ends, which would create
  // a `load_borrow` without `end_borrow`s and `undef` operands in `splitLiverange`.
  if loadBorrowEnds.isEmpty {
    return false
  }

  var loadBorrowLiverange = InstructionRange(begin: load, ends: loadBorrowEnds, context)
  defer { loadBorrowLiverange.deinitialize() }

  guard canSplitLiverange(of: load, collectedUses: collectedUses, atExitsOf: loadBorrowLiverange, context) else {
    return false
  }

  if let baseBorrow {
    guard extendBorrowScope(of: baseBorrow.value, toOverlap: loadBorrowLiverange, context) else {
      return false
    }
  }

  load.replaceWithLoadBorrow(within: loadBorrowLiverange, collectedUses: collectedUses,
                             enclosingBorrow: baseBorrow)
  return true
}

private func optimize(copy: CopyValueInst, _ context: FunctionPassContext) -> Bool {
  var collectedUses = Uses(context)
  defer { collectedUses.deinitialize() }
  if !collectedUses.collectUses(of: copy, allowConsumingUses: copy.fromValue.ownership == .guaranteed) {
    return false
  }
  if !collectedUses.consumingUses.isEmpty && !collectedUses.isBeneficialToCopyAtConsumingUses {
    return false
  }

  // The lifetime of the copy can also end without a `destroy_value`, e.g. in a `destructure_struct` with only
  // trivial results. Such forwarding instructions become uses of the source value, so the source's lifetime
  // or borrow scope must cover them, too. Those are included in `ends`.
  var liverange = InstructionRange(begin: copy, ends: collectedUses.ends, context)
  defer { liverange.deinitialize() }
  liverange.insert(contentsOf: collectedUses.consumingUses.lazy.map { $0.instruction })

  switch copy.fromValue.ownership {
  case .owned:
    if !liverange.isFullyContainedIn(scopeOf: copy.fromValue, context) {
      // Note that this modifies the IR if it succeeds.
      if !trySinkDestroys(of: copy.fromValue, toEndOf: liverange, context) {
        return false
      }
    }
  case .guaranteed:
    guard extendBorrowScope(of: copy.fromValue, toOverlap: liverange, context) else {
      return false
    }
  case .none, .unowned:
    // A `copy_value` of a trivial value is a no-op which is removed by SimplifyCopyValue, and an
    // unowned value cannot be borrowed. `remove(copy:)` below handles neither.
    // Note that `extendBorrowScope` returns true for a trivial value, so this must be checked here.
    return false
  }

  remove(copy: copy, collectedUses: collectedUses, liverange: liverange)
  collectedUses.insertCopiesAtConsumingUses()
  return true
}

private func optimize(store: StoreInst, _ context: FunctionPassContext) -> Bool {
  guard store.source.ownership == .owned,
        // In raw SIL, LifetimeResolution can turn copies out of the stack location into takes.
        // This doesn't work anymore if the stack location is initialized by a `store_borrow`.
        context.stageFloor != .raw
  else {
    return false
  }
  var ends = IterableInstructionSet(context)
  defer { ends.deinitialize() }
  // Don't interfere with dead-object-elimination and redundant-load-elimination, which can completely
  // remove an `alloc_stack` which is accessed by loads.
  guard canConvertToStoreBorrow(store: store, allowLoads: false, ends: &ends, context) else {
    return false
  }
  let storeBorrow = changeStoreToStoreBorrow(store: store, outerScopes: [], context)

  // The stored value is not consumed by the `store_borrow`. Destroy it after the borrow scope, i.e.
  // at the places of the original `destroy_addr`s.
  for endBorrow in storeBorrow.endBorrows {
    Builder(after: endBorrow, context).createDestroyValue(operand: storeBorrow.source)
  }
  return true
}

/// Moves `destroy_value`s of the owned `value` which are inside the `liverange` of its copy to the
/// end of the `liverange`, if the `liverange` also ends in their (dead-end) blocks:
/// ```
///   %1 = copy_value %0
///   ...
///   destroy_value %0             // inside the liverange of %1
///   apply %noreturn()
///   destroy_value [dead_end] %1
///   unreachable
/// ```
/// ->
/// ```
///   %1 = copy_value %0
///   ...
///   apply %noreturn()
///   destroy_value [dead_end] %1
///   destroy_value %0
///   unreachable
/// ```
/// The object stays alive until the end of the copy's liverange anyway. So extending the lifetime
/// of `value` to this point doesn't change semantics.
///
/// This is only done in dead-end blocks. Otherwise, if `value` is destroyed within the copy's liverange,
/// the copy is rather a "move", which is better handled by CopyPropagation. Turning it into a borrow
/// would require a copy for forwarded values which escape, e.g. are stored to memory.
///
/// Returns false - without modifying anything - if not all lifetime-ending uses of `value` inside
/// the `liverange` can be sunk.
/// Note that it returns true if there are no lifetime-ending uses of `value` inside the `liverange` at all.
private func trySinkDestroys(of value: Value, toEndOf liverange: InstructionRange,
                          _ context: FunctionPassContext) -> Bool
{
  let deadEndBlocks = context.deadEndBlocks
  for use in value.uses.endingLifetime where liverange.contains(use.instruction) {
    guard let destroy = use.instruction as? DestroyValueInst,
          deadEndBlocks.isDeadEnd(destroy.parentBlock),
          !liverange.inclusiveRangeContains(destroy.parentBlock.terminator)
    else {
      return false
    }
  }
  for use in value.uses.endingLifetime where liverange.contains(use.instruction) {
    let destroy = use.instruction
    let terminator = destroy.parentBlock.terminator
    // Move the destroy right after the end of the liverange in this block. Don't move it further
    // to not extend the lifetime of the object, e.g. over a deinit barrier.
    let reverseInsts = ReverseInstructionList(first: terminator.previous)
    let lastInRange = reverseInsts.first(where: { liverange.inclusiveRangeContains($0) })!
    destroy.move(before: lastInRange.next!, context)
  }
  return true
}

/// Removes a `copy_value` if the result is only destroyed and there are not deinit-barriers
/// between the copy and the `destroy_value`s.
private func removeDead(copy: CopyValueInst, _ context: FunctionPassContext) -> Bool {
  guard copy.uses.ignoreDebugUses.users.allSatisfy({ $0 is DestroyValueInst }) else {
    return false
  }
  var worklist = InstructionWorklist(context)
  defer { worklist.deinitialize() }

  for user in copy.users {
    worklist.pushPredecessors(of: user)
  }
  let calleeAnalysis = context.calleeAnalysis
  while let inst = worklist.pop() {
    if inst.isDeinitBarrier(calleeAnalysis) {
      return false
    }
    worklist.pushPredecessors(of: inst, ignoring: copy)
  }
  context.erase(instructionIncludingAllUsers: copy)
  return true
}

private struct Uses {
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

  /// Returns true if owned values which are forwarded from the load/copy_value inside `liverange` are not
  /// used beyond the exits of `liverange`.
  /// This covers the part of the forward-extended lifetime which is _not_ visited by
  /// `interiorUsesDontOverlapExits`: the lifetimes after consuming forwarding instructions.
  ///
  /// All forwarding instructions inside the liverange are converted to guaranteed ownership, i.e. their
  /// results are only valid within the liverange. Only the load/copy_value itself is re-created at the
  /// liverange exits (by `splitLiverange`), but not the values forwarded from it:
  /// ```
  ///   %1 = load [copy] %addr
  ///   %2 = unchecked_ref_cast %1 to $Derived   // becomes guaranteed
  ///   cond_br %c, bb1, bb2
  /// bb1: // exit block
  ///   store %x to [assign] %addr
  ///   use(%2)                                  // -> overlaps the exit
  ///   destroy_value %2
  /// ```
  /// The same applies to a `store` to a stack location, which is converted to a `store_borrow`:
  /// the stack location must not be used beyond the liverange.
  func forwardedValuesDontOverlapExits(of liverange: InstructionRange) -> Bool {
    for forwardingUse in forwardingUses where liverange.contains(forwardingUse.instruction) {
      switch forwardingUse.instruction {
      case let forwardingInst as ForwardingInstruction:
        for result in forwardingInst.forwardedResults where result.ownership == .owned {
          guard result.users.allSatisfy({liverange.inclusiveRangeContains($0)}) else {
            return false
          }
        }
      case let store as StoreInst:
        // The stack location must not be used beyond the liverange, because the `store` is converted
        // to a `store_borrow` whose scope ends at the liverange's ends.
        let allocStack = store.destination as! AllocStackInst
        var walker = StackUsesWithinLiverangeWalker(liverange: liverange)
        if walker.walkDownUses(ofAddress: allocStack, path: UnusedWalkingPath()) == .abortWalk {
          return false
        }
      case is DestroyValueInst:
        break
      default:
        fatalError("unknown forwarding instruction")
      }
    }
    return true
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
private func changeStoreToStoreBorrow(store: StoreInst, outerScopes: [BeginBorrowValue],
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
private func canConvertToStoreBorrow(store: StoreInst,
                                     allowLoads: Bool,
                                     ends: inout IterableInstructionSet,
                                     _ context: FunctionPassContext) -> Bool
{
  guard store.storeOwnership == .initialize,
        let allocStack = store.destination as? AllocStackInst
  else {
    return false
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

/// Aborts if any use of the stack location is outside the (inclusive) `liverange`.
/// The `dealloc_stack` is ignored, because it comes after the final `destroy_addr`, which is an end of
/// the liverange.
///
/// This walker doesn't need to distinguish between the various kinds of address uses: it only sees uses
/// which were already accepted by the `AllocStackUsesWalker` in `canConvertToStoreBorrow`.
///
/// Note that the lifetime of an on-stack `partial_apply` which captures the stack location doesn't need
/// to be checked. Only calls of the closure access the captured memory and those must be before the
/// `destroy_addr`s anyway. Because the `destroy_addr`s are required to be ends of the liverange, such calls
/// are inside the liverange, too - regardless of whether the closure is copied or moved.
/// Copies, moves and destroys of the closure don't access the captured memory.
private struct StackUsesWithinLiverangeWalker : AddressDefUseWalker {
  let liverange: InstructionRange

  mutating func leafUse(address: Operand, path: UnusedWalkingPath) -> WalkResult {
    let inst = address.instruction
    if inst is DeallocStackInst || liverange.inclusiveRangeContains(inst) {
      return .continueWalk
    }
    return .abortWalk
  }
}

private func collectInitialMemoryWriteBlocks(of load: LoadInst,
                                             within liverange: InstructionRange,
                                             into memoryOverwrittenBlocks: inout BasicBlockWorklist,
                                             ignoreEndBorrowsOf baseBorrow: BeginBorrowValue?,
                                             ignoreDestroysOf ownEnds: IterableInstructionSet,
                                             _ context: FunctionPassContext
) {
  var worklist = InstructionWorklist(context)
  defer { worklist.deinitialize() }

  worklist.pushIfNotVisited(load.next!)

  let aliasAnalysis = context.aliasAnalysis
  let address = AddressWithAccessPath(load.address)

  /// Returns true if `inst` may overwrite the loaded memory or otherwise ends the region in which a
  /// `load_borrow` of it would be valid.
  func mayInvalidateLoadedMemory(_ inst: Instruction) -> Bool {
    if inst.endsAccessScope(of: load) {
      // Ending the access scope is like a memory write: the `load_borrow` cannot outlive its access scope.
      return true
    }
    switch inst {
    case let endBorrow as EndBorrowInst:
      return endBorrow.mayInvalidate(loadedAddress: address, loadedValueLiverange: liverange,
                                     baseBorrow: baseBorrow, aliasAnalysis)
    case let destroy as DestroyValueInst where ownEnds.contains(destroy):
      // A `destroy_value` which ends the lifetime of the loaded value itself is replaced by an
      // `end_borrow` (or erased) by this optimization. Therefore it cannot write to the memory.
      // This happens when an aggregate is decomposed, e.g.
      //   %1 = load [copy] %0
      //   (%2, %3) = destructure_struct %1
      //   destroy_value %2   // not the final end of the liverange - but still not a write
      //   destroy_value %3
      return false
    case is FixLifetimeInst:
      // A `fix_lifetime` doesn't write to memory (alias analysis is conservative for it).
      return false
    default:
      return inst.mayWrite(toAddress: address, aliasAnalysis)
    }
  }

  while let inst = worklist.pop() {
    guard liverange.contains(inst) else {
      continue
    }
    if mayInvalidateLoadedMemory(inst) {
      memoryOverwrittenBlocks.pushIfNotVisited(inst.parentBlock)
    } else {
      worklist.pushSuccessors(of: inst)
    }
  }
}

/// Returns true if the liverange of the `load` can be split at the exits of `liverange`
/// (= the liverange of the new `load_borrow`).
///
/// At each exit block `splitLiverange` re-creates the loaded value with a `copy_value` of the
/// `load_borrow`, and borrow scopes of the loaded value with a `begin_borrow` of that copy:
/// ```
///   %1 = load [copy] %addr                   %1 = load_borrow %addr
///   %2 = begin_borrow %1                     %2 = begin_borrow %1
///   cond_br %c, bb1, bb2                     cond_br %c, bb1, bb2
/// bb1: // exit block                ->     bb1:
///                                            end_borrow %2
///                                            %3 = copy_value %1
///                                            %4 = begin_borrow %3
///                                            end_borrow %1
///   store %x to [assign] %addr               store %x to [assign] %addr
///   use(%2)                                  use(%4)
/// ```
/// But no other values which are derived from the loaded value inside the liverange can be re-created
/// at the exits. Therefore they must not be used beyond the liverange. This is checked separately for
/// the two parts of the load's forward-extended lifetime:
/// * `interiorUsesDontOverlapExits`: the load's own lifetime, including inner borrow scopes, guaranteed
///   forwarded values and address uses.
/// * `forwardedValuesDontOverlapExits`: owned values which are forwarded by consuming instructions, and
///   stack locations which the loaded value is stored to.
private func canSplitLiverange(of load: LoadInst,
                               collectedUses: Uses,
                               atExitsOf liverange: InstructionRange,
                               _ context: FunctionPassContext
) -> Bool {
  return interiorUsesDontOverlapExits(of: load, liverange: liverange, context) &&
         collectedUses.forwardedValuesDontOverlapExits(of: liverange)
}

/// Returns true if no values which are derived from the `load` inside `liverange` - other than the load
/// itself and its direct borrow scopes - are used beyond the exits of `liverange`.
///
/// The `InteriorUseWalker` visits the load's own lifetime, i.e. inner borrow scopes, guaranteed
/// forwarded values and address uses. It stops at consuming uses of the load, like an owned forwarding
/// instruction. Those are checked by `forwardedValuesDontOverlapExits`.
///
/// Example which cannot be split:
/// ```
///   %1 = load [copy] %addr
///   %2 = begin_borrow %1
///   %3 = struct_extract %2, #S.k     // derived from %2 inside the liverange
///   cond_br %c, bb1, bb2
/// bb1: // exit block
///   store %x to [assign] %addr
///   use(%3)                          // -> cannot split
/// ```
private func interiorUsesDontOverlapExits(of load: LoadInst,
                                          liverange: InstructionRange,
                                          _ context: FunctionPassContext
) -> Bool {
  var walker = InteriorUseWalker(definingValue: load, ignoreEscape: true, visitInnerUses: true, context) {
      (operand: Operand) -> WalkResult in
    if operand.value == load {
      // We can always split the top-level "owned" liverange by inserting `copy_value`s at exit blocks.
      return .continueWalk
    } else if let beginBorrow = operand.value as? BeginBorrowInst, beginBorrow.borrowedValue == load {
      // We can split borrow scopes by inserting `begin_borrow`s (of the split "owned" liverange) at exit blocks.
      return .continueWalk
    } else {
      // Any other value which is derived from the load - e.g. a guaranteed value which is forwarded from
      // an inner borrow scope - cannot be re-created at the liverange exits. Therefore it must not be
      // used beyond the liverange.
      // Values which are _defined_ outside the liverange are fine: they are derived from operands which
      // are re-written to the new `copy_value` in the exit block.
      if !liverange.inclusiveRangeContains(operand.instruction),
         operand.value.isDefined(within: liverange)
      {
        return .abortWalk
      }
      return .continueWalk
    }
  }
  defer { walker.deinitialize() }

  guard walker.visitUses() == .continueWalk else {
    return false
  }
  switch walker.pointerStatus {
  case .nonescaping:
    return true
  case .escaping(let operands):
    return operands.allSatisfy { isNonEscapingClosureConversion($0, within: liverange, context) }
  case .unknown:
    return false
  }
}

/// Returns true if `operand` is the operand of a `convert_escape_to_noescape` and the resulting
/// non-escaping closure - including all values which are derived from it - is only used within `liverange`.
///
/// `convert_escape_to_noescape` has "pointer escape" operand ownership. But the non-escaping closure can
/// only be used as long as the original closure is alive, e.g.
/// ```
///   %1 = load [copy] %addr                // -> load_borrow
///   %2 = convert_escape_to_noescape %1
///   apply %2()
///   destroy_value %2
///   destroy_value %1                      // -> end_borrow
/// ```
/// Only known uses are accepted. Any other use - e.g. a `store` of the closure to memory, like it's done
/// when bridging the closure to an Objective-C block - is treated as an escape.
private func isNonEscapingClosureConversion(_ operand: Operand,
                                            within liverange: InstructionRange,
                                            _ context: FunctionPassContext
) -> Bool {
  guard let conversion = operand.instruction as? ConvertEscapeToNoEscapeInst else {
    return false
  }
  var worklist = ValueWorklist(context)
  defer { worklist.deinitialize() }
  worklist.pushIfNotVisited(conversion)

  while let value = worklist.pop() {
    for use in value.uses.ignoreDebugUses {
      let user = use.instruction
      guard liverange.inclusiveRangeContains(user) else {
        return false
      }
      switch user {
      case is DestroyValueInst, is EndBorrowInst, is FixLifetimeInst:
        break
      case is ApplyInst, is TryApplyInst:
        // A non-escaping closure cannot escape through a call - neither as callee nor as argument.
        // Therefore the results of the call are not derived from the closure.
        break
      case let beginApply as BeginApplyInst:
        // The closure may be used until the end of the coroutine.
        guard beginApply.endInstructions.allSatisfy({ liverange.inclusiveRangeContains($0) }) else {
          return false
        }
      case is CopyValueInst, is BeginBorrowInst, is MoveValueInst:
        worklist.pushIfNotVisited(contentsOf: user.results)
      case let partialApply as PartialApplyInst where partialApply.isOnStack:
        worklist.pushIfNotVisited(partialApply)
      case let forwardingInst as ForwardingInstruction where !(forwardingInst is TermInst):
        // E.g. `convert_function`, `mark_dependence` or `enum`.
        worklist.pushIfNotVisited(contentsOf: forwardingInst.results)
      default:
        return false
      }
    }
  }
  return true
}

private func splitLiverange(of load: LoadInst,
                            replacedWith loadBorrow: LoadBorrowInst,
                            atExitsOf liverange: InstructionRange,
                            _ context: FunctionPassContext
) {
  var ssaUpdater = SSAUpdater(type: loadBorrow.type, ownership: .owned, context)
  defer { ssaUpdater.deinitialize() }
  for exitBlock in liverange.blockRange.exits {
    let builder = Builder(atBeginOf: exitBlock, context)
    let newCopy = builder.createCopyValue(operand: loadBorrow)
    ssaUpdater.addAvailableValue(newCopy, in: exitBlock)
    builder.createEndBorrow(of: loadBorrow)
  }
  for use in load.uses {
    if liverange.inclusiveRangeContains(use.instruction) {
      if let beginBorrow = use.instruction as? BeginBorrowInst {
        splitBorrowScope(of: beginBorrow, atExitsOf: liverange, ownedSsaUpdater: &ssaUpdater, context)
      }
    } else {
      use.set(to: ssaUpdater.getValue(atEndOf: use.instruction.parentBlock), context)
    }
  }
}

private func splitBorrowScope(of beginBorrow: BeginBorrowInst,
                              atExitsOf liverange: InstructionRange,
                              ownedSsaUpdater: inout SSAUpdater<FunctionPassContext>,
                              _ context: FunctionPassContext
) {
  var borrowScope = BasicBlockRange(begin: beginBorrow.parentBlock, context)
  defer { borrowScope.deinitialize() }
  borrowScope.insert(contentsOf: beginBorrow.uses.endingLifetime.map { $0.instruction.parentBlock })

  var ssaUpdater = SSAUpdater(type: beginBorrow.type, ownership: .guaranteed, context)
  defer { ssaUpdater.deinitialize() }

  for exitBlock in liverange.blockRange.exits where borrowScope.inclusiveRangeContains(exitBlock) {
    let previouslyInsertedNewCopy = ownedSsaUpdater.getValue(atEndOf: exitBlock) as! CopyValueInst
    let builder = Builder(after: previouslyInsertedNewCopy, context)
    let newBeginBorrow = builder.createBeginBorrow(of: previouslyInsertedNewCopy)
    ssaUpdater.addAvailableValue(newBeginBorrow, in: exitBlock)
  }
  for borrowUse in beginBorrow.uses {
    if !liverange.inclusiveRangeContains(borrowUse.instruction) {
      borrowUse.set(to: ssaUpdater.getValue(atEndOf: borrowUse.instruction.parentBlock), context)
    }
  }
  for exitBlock in liverange.blockRange.exits where borrowScope.inclusiveRangeContains(exitBlock) {
    Builder(atBeginOf: exitBlock, context).createEndBorrow(of: beginBorrow)
  }
  updateBorrowedFrom(for: ssaUpdater.insertedPhis, context)
}

private extension LoadInst {
  func replaceWithLoadBorrow(within liverange: InstructionRange,
                             collectedUses: Uses,
                             enclosingBorrow: BeginBorrowValue? = nil
  ) {
    let context = collectedUses.context
    let builder = Builder(before: self, context)
    let loadBorrow = builder.createLoadBorrow(fromAddress: address)

    createEndBorrows(for: loadBorrow, atEndOf: liverange, collectedUses: collectedUses,
                     enclosingBorrow: enclosingBorrow)

    splitLiverange(of: self, replacedWith: loadBorrow, atExitsOf: liverange, context)

    uses.replaceAll(with: loadBorrow, context)
    context.erase(instruction: self)

    collectedUses.changeOwnedToGuaranteed(outerScopes: [.loadBorrow(loadBorrow)], within: liverange)
  }
}

private func remove(copy: CopyValueInst, collectedUses: Uses, liverange: InstructionRange) {
  let context = collectedUses.context
  let fromValue = copy.fromValue

  switch fromValue.ownership {
  case .owned:
    let builder = Builder(before: copy, context)
    let beginBorrow = builder.createBeginBorrow(of: fromValue)
    copy.replace(with: beginBorrow, context)
    createEndBorrows(for: beginBorrow, atEndOf: liverange, collectedUses: collectedUses)
    collectedUses.changeOwnedToGuaranteed(outerScopes: [.beginBorrow(beginBorrow)], within: liverange)
  case .guaranteed:
    // Note that `lookThroughForwardingInstructions` is not sufficient to find the outer scopes, because
    // `fromValue` can be forwarded by an instruction with multiple operands, e.g. a `struct`.
    let outerScopes = Array(fromValue.getBorrowIntroducers(context))
    copy.replace(with: fromValue, context)
    collectedUses.changeOwnedToGuaranteed(outerScopes: outerScopes, within: liverange)
  case .none, .unowned:
    fatalError("unexpected ownership of copy source")
  }
}

private func createEndBorrows(for beginBorrow: Value,
                              atEndOf liverange: InstructionRange,
                              collectedUses: Uses,
                              enclosingBorrow: BeginBorrowValue? = nil
) {
  let context = collectedUses.context

  // There can be multiple destroys in a row in case of decomposing an aggregate, e.g.
  //   %1 = load [copy] %0
  //     ...
  //   (%2, %3) = destructure_struct %1
  //   destroy_value %2
  //   destroy_value %3  // The final destroy. Here we need to create the `end_borrow`(s)
  //
  for endInst in collectedUses.ends.atEndOf(liverange) {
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

private extension EndBorrowInst {
  /// Returns true if this `end_borrow` may invalidate the loaded address.
  ///
  /// Alias analysis conservatively reports a "write" for an `end_borrow` to prevent other optimizations
  /// from moving stores into the borrow scope. But the `end_borrow` itself neither accesses memory nor
  /// releases anything. So we can ignore it when looking for memory writes - as long as it cannot end the
  /// borrow scope of the reference which "holds" the loaded address. Otherwise the new `load_borrow` scope
  /// would extend beyond that borrow scope:
  /// ```
  ///   %1 = load_borrow %0                  // or begin_borrow
  ///   %2 = apply %getFieldAddress(%1)      // returns an interior pointer of %1
  ///   %3 = pointer_to_address %2
  ///   %4 = load [copy] %3                  // cannot become a load_borrow which outlives `end_borrow %1`
  ///   end_borrow %1
  /// ```
  /// (If `beginBorrowOfAddress` can see the dependency, `baseBorrow` handles it instead, and
  /// `extendBorrowScope` widens the scope.)
  ///
  /// The `end_borrow` cannot invalidate the address if
  /// * it ends the borrow scope of `baseBorrow`. This scope is extended to cover the new `load_borrow`.
  /// * the borrow scope begins _after_ the load, i.e. inside `loadedValueLiverange`. The address is an
  ///   operand of the load, so it is defined before the load and therefore cannot be derived from such a
  ///   borrowed value. This doesn't depend on alias analysis and therefore also works for unidentified
  ///   addresses, e.g. if the memory is accessed via an unsafe pointer.
  /// * it ends a `load_borrow` and alias analysis can prove that the `end_borrow` doesn't invalidate the
  ///   address - apart from the conservative effect on the memory location from where the value was loaded.
  ///
  /// This is important to let this optimization cascade: after one `load [copy]` is replaced by a
  /// `load_borrow`, its `destroy_value`s become `end_borrow`s, which must not block replacing another
  /// `load [copy]` from the same memory region. The same applies to `begin_borrow`s of the loaded values:
  /// ```
  ///   %1 = load [copy] %addr1              // %addr1 and %addr2 are derived from an unsafe pointer
  ///   %2 = load [copy] %addr2
  ///   %3 = begin_borrow %1
  ///   %4 = begin_borrow %2
  ///   apply %f(%3, %4)
  ///   end_borrow %4                        // must not block the first load
  ///   end_borrow %3                        // must not block the second load
  ///   destroy_value %2
  ///   destroy_value %1
  /// ```
  ///
  /// For all other `end_borrow`s we rely on alias analysis. For example, an `end_borrow` of a
  /// `store_borrow` really invalidates the address: it ends the initialization of the destination address.
  /// Ignoring it lets the new `load_borrow` escape the `store_borrow` scope and creates ill formed SIL
  /// (see `store_borrow_aliased` in copy-to-borrow-optimization.sil).
  func mayInvalidate(loadedAddress: AddressWithAccessPath,
                     loadedValueLiverange: InstructionRange,
                     baseBorrow: BeginBorrowValue?,
                     _ aliasAnalysis: AliasAnalysis) -> Bool
  {
    if let baseBorrow, borrow == baseBorrow.value {
      return false
    }
    switch borrow {
    case let beginBorrow as BeginBorrowInst where loadedValueLiverange.contains(beginBorrow):
      return false
    case let loadBorrow as LoadBorrowInst where loadedValueLiverange.contains(loadBorrow):
      return false
    case is LoadBorrowInst:
      return aliasAnalysis.getMemoryEffectIgnoringLoadedLocation(ofEndBorrow: self, on: loadedAddress).write
    default:
      return mayWrite(toAddress: loadedAddress, aliasAnalysis)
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

private extension BasicBlockWorklist {
  mutating func propagateDown(toEndOf liverange: InstructionRange) {
    while let block = pop() {
      pushIfNotVisited(contentsOf: block.successors.lazy.filter { succ in
        liverange.inclusiveRangeContains(succ.instructions.first!)
      })
    }
  }
}

private extension Value {
  /// True if this value is defined inside `range`. Note that for a terminator result - e.g. a `switch_enum`
  /// payload argument - the defining instruction is the terminator in the predecessor block.
  func isDefined(within range: InstructionRange) -> Bool {
    guard let def = definingInstructionOrTerminator else {
      // A phi argument: be conservative.
      return true
    }
    return range.inclusiveRangeContains(def)
  }
}

private extension Sequence where Element == Instruction {
  func outsideOf(_ blocks: BasicBlockWorklist) -> LazyFilterSequence<Self> {
    self.lazy.filter { !blocks.hasBeenPushed($0.parentBlock) }
  }

  func atEndOf(_ liverange: InstructionRange) -> LazyFilterSequence<Self> {
    self.lazy.filter { liverange.isEnd($0) }
  }
}
