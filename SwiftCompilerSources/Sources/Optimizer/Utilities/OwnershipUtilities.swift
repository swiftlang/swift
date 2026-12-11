//===--- OwnershipUtilities.swift -----------------------------------------===//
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

extension InstructionRange {
  /// Returns true if this instruction range is fully contained in the liverange of `value`, i.e. if
  /// `value` is alive at all instructions of the range.
  ///
  /// For an owned value this is the case if its lifetime doesn't end within the range. For a guaranteed
  /// value - including forwarded guaranteed values - none of the borrow scopes of its borrow introducers
  /// must end within the range.
  ///
  /// The begin of the range must be located within the liverange of `value`, e.g. it's an instruction
  /// which uses `value`.
  /// The end instructions are not part of the range: the lifetime of `value` may end at an end
  /// instruction. To check if `value` is still alive _behind_ an instruction, the range must end at the
  /// instruction which follows it.
  public func isFullyContainedIn(scopeOf value: Value, _ context: some Context) -> Bool {
    switch value.ownership {
    case .owned:
      return !value.uses.endingLifetime.contains { self.contains($0.instruction) }
    case .guaranteed:
      // Introducers without a local scope, e.g. guaranteed function arguments, are alive in the whole
      // function.
      for introducer in value.getBorrowIntroducers(context) where introducer.hasLocalScope {
        if introducer.scopeEndingOperands.contains(where: { self.contains($0.instruction) }) {
          return false
        }
      }
      return true
    case .none, .unowned:
      return false
    }
  }
}

extension Instruction {
  /// Returns true if this is an `end_access` of the innermost access scope that `load` reads from, which is found
  /// through any `mark_dependence` of the access.
  func endsAccessScope(of load: LoadInst) -> Bool {
    guard let endAccess = self as? EndAccessInst else {
      return false
    }
    return endAccess.beginAccess == load.address.accessBaseWithScopes.innermostAccess
  }
}

/// Extends the borrow scope of a guaranteed `value` to ensure it overlaps with a given instruction range.
///
/// This function attempts to move `end_borrow` instructions that fall within the specified range
/// to positions after the range ends, effectively extending the lifetime of the borrowed value
/// to cover the entire range. This is useful for optimizations where a borrowed value needs
/// to remain live throughout a specific code region.
///
/// If `value` has multiple borrow introducers, e.g. a guaranteed phi, the scopes of all introducers are
/// extended. Either all scopes are extended or none of them is modified.
///
/// Returns true if the borrow scope was successfully extended or already overlaps the range,
/// returns false if the extension is not possible due to conflicting lifetime constraints.
/// For a trivial value (ownership `none`) returns true, because it has no borrow scope.
/// For an owned or unowned value returns false.
///
func extendBorrowScope(of value: Value,
                       toOverlap range: InstructionRange,
                       _ context: FunctionPassContext) -> Bool
{
  switch value.ownership {
  case .owned, .unowned:
    return false
  case .none:
    return true
  case .guaranteed:
    var scopeExtension = BorrowScopeExtension(toOverlap: range, context)
    defer { scopeExtension.deinitialize() }

    // First collect all changes for all introducers without modifying anything. This ensures that the
    // analysis of one scope is not influenced by the changes made for another scope (e.g. a new
    // `end_borrow` which may write to the address of a `load_borrow`), and that nothing is changed
    // if one of the scopes cannot be extended.
    for beginBorrow in value.getBorrowIntroducers(context) {
      guard scopeExtension.collect(extending: beginBorrow, context) else {
        return false
      }
    }
    scopeExtension.apply(context)
    return true
  }
}

/// The changes which are needed to extend one or more borrow scopes: the `end_borrow`s which are
/// moved out of a range.
private struct BorrowScopeExtension {
  private let range: InstructionRange

  // The ends and exits of `range`. Computed once, because `collect` recurses for enclosing scopes
  // and the number of simultaneously allocated `InstructionSet`s is limited.
  private var rangeEndInstructions: InstructionSet

  private var endBorrowsToErase: Stack<Instruction>
  private var newEndBorrows: Stack<(insertionPoint: Instruction,
                                    beginBorrow: Value,
                                    enclosingBorrow: BeginBorrowValue?)>

  // The scopes which are already handled, e.g. because a scope is both, a borrow introducer and
  // the enclosing scope of another introducer.
  private var handledScopes: ValueSet

  init(toOverlap range: InstructionRange, _ context: FunctionPassContext) {
    self.range = range
    rangeEndInstructions = InstructionSet(context)
    rangeEndInstructions.insert(contentsOf: range.ends)
    rangeEndInstructions.insert(contentsOf: range.exits)
    endBorrowsToErase = Stack(context)
    newEndBorrows = Stack(context)
    handledScopes = ValueSet(context)
  }

  mutating func deinitialize() {
    rangeEndInstructions.deinitialize()
    endBorrowsToErase.deinitialize()
    newEndBorrows.deinitialize()
    handledScopes.deinitialize()
  }

  /// Collects the changes which are needed to extend the scope of `beginBorrow` - and of all scopes
  /// which must enclose it - so that it overlaps `range`. Doesn't modify anything.
  /// Returns false if the scope cannot be extended.
  mutating func collect(extending beginBorrow: BeginBorrowValue, _ context: FunctionPassContext) -> Bool
  {
    if case .functionArgument = beginBorrow {
      // The lifetime of a guaranteed function argument spans over the whole function.
      return true
    }
    if !handledScopes.insert(beginBorrow.value) {
      return true
    }

    guard var endBorrowsToMove = getEndBorrows(of: beginBorrow, inRange: range, context) else {
      return false
    }
    defer { endBorrowsToMove.deinitialize() }

    if endBorrowsToMove.isEmpty {
      // The borrow scope already completely overlaps the range. Nothing to do.
      return true
    }

    var insertionPoints: Stack<Instruction>

    // If the borrowed address is a projection of another borrowed reference, that borrow scope must
    // enclose this borrow scope. Therefore it needs to be extended as well:
    // ```
    //   %1 = begin_borrow %0
    //   %2 = ref_element_addr %1, #field
    //   %3 = load_borrow %2
    //   end_borrow %1
    //   end_borrow %3              // ill formed: use of the address after `end_borrow %1`
    // ```
    var enclosingBorrow: BeginBorrowValue? = nil

    switch beginBorrow {
    case .beginBorrow(let bbi):
      guard let ips = getInsertionPoints(for: bbi, endBorrowsToMove, rangeEndInstructions, context) else {
        return false
      }
      insertionPoints = ips

    case .loadBorrow(let loadBorrow):
      enclosingBorrow = loadBorrow.address.beginBorrowOfAddress
      guard let ips = getInsertionPoints(for: loadBorrow, endBorrowsToMove, rangeEndInstructions,
                                         ignoreEndBorrowsOf: enclosingBorrow, context) else {
        return false
      }
      insertionPoints = ips

    default:
      return false
    }
    defer { insertionPoints.deinitialize() }

    if let enclosingBorrow,
       !collect(extending: enclosingBorrow, context) {
      return false
    }

    endBorrowsToErase.append(contentsOf: endBorrowsToMove)
    newEndBorrows.append(contentsOf: insertionPoints.map { ($0, beginBorrow.value, enclosingBorrow) })
    return true
  }

  /// Moves the `end_borrow`s out of the range(s).
  func apply(_ context: FunctionPassContext) {
    // Note that an insertion point is never an erased `end_borrow`: insertion points are range ends or
    // exits, whereas the erased `end_borrow`s are inside the range.
    context.erase(instructions: endBorrowsToErase)
    for (insertionPoint, beginBorrow, enclosingBorrow) in newEndBorrows {
      // The `end_borrow`s of the enclosing scopes may already have been moved to this insertion point.
      // This scope is nested inside them, so its `end_borrow` must come first.
      var insertBefore = insertionPoint
      while let prev = insertBefore.previous, prev.isEndBorrow(ofScope: enclosingBorrow) {
        insertBefore = prev
      }
      Builder(before: insertBefore, context).createEndBorrow(of: beginBorrow)
    }
  }
}

private func getEndBorrows(of beginBorrow: BeginBorrowValue,
                           inRange range: InstructionRange,
                           _ context: FunctionPassContext) -> Stack<Instruction>?
{
  var endBorrowsToMove = Stack<Instruction>(context)

  for scopeEndingOp in beginBorrow.scopeEndingOperands {
    if range.contains(scopeEndingOp.instruction) {
      guard let endBorrow = scopeEndingOp.instruction as? EndBorrowInst else {
        endBorrowsToMove.deinitialize()
        return nil
      }
      endBorrowsToMove.append(endBorrow)
    }
  }
  return endBorrowsToMove
}

private func getInsertionPoints(for beginBorrow: BeginBorrowInst,
                                _ endBorrowsToMove: Stack<Instruction>,
                                _ rangeEndInstructions: InstructionSet,
                                _ context: FunctionPassContext) -> Stack<Instruction>?
{
  var worklist = InstructionWorklist(context)
  defer { worklist.deinitialize() }
  worklist.pushIfNotVisited(contentsOf: endBorrowsToMove.map { $0.next! })

  let enclosingValue = beginBorrow.borrowedValue
  guard enclosingValue.ownership == .owned else {
    return nil
  }
  var enclosingScopeEnds = InstructionSet(context)
  defer { enclosingScopeEnds.deinitialize() }
  enclosingScopeEnds.insert(contentsOf: enclosingValue.uses.endingLifetime.users)

  var insertionPoints = Stack<Instruction>(context)

  while let inst = worklist.pop() {
    if rangeEndInstructions.contains(inst) {
      insertionPoints.append(inst)
    } else {
      if enclosingScopeEnds.contains(inst) {
        insertionPoints.deinitialize()
        return nil
      }
      worklist.pushSuccessors(of: inst)
    }
  }
  return insertionPoints
}

private func getInsertionPoints(for loadBorrow: LoadBorrowInst,
                                _ endBorrowsToMove: Stack<Instruction>,
                                _ rangeEndInstructions: InstructionSet,
                                ignoreEndBorrowsOf enclosingBorrow: BeginBorrowValue?,
                                _ context: FunctionPassContext) -> Stack<Instruction>?
{
  var worklist = InstructionWorklist(context)
  defer { worklist.deinitialize() }
  worklist.pushIfNotVisited(contentsOf: endBorrowsToMove.map { $0.next! })

  let aliasAnalysis = context.aliasAnalysis
  var insertionPoints = Stack<Instruction>(context)

  while let inst = worklist.pop() {
    if rangeEndInstructions.contains(inst) {
      insertionPoints.append(inst)
    } else {
      // Alias analysis conservatively reports a "write" for the `end_borrow` of the reference which
      // holds the loaded address. That's exactly the borrow scope which is extended along with this
      // one, so it does not limit this borrow scope either.
      if inst.mayWrite(toAddress: loadBorrow.address, aliasAnalysis),
         !inst.isEndBorrow(ofScope: enclosingBorrow)
      {
        insertionPoints.deinitialize()
        return nil
      }
      worklist.pushSuccessors(of: inst)
    }
  }
  return insertionPoints
}

extension Instruction {
  /// True if this is an `end_borrow` which ends the borrow scope of `beginBorrow` - or the scope of a
  /// borrow which (transitively) holds the address that `beginBorrow` loads from.
  ///
  /// Such enclosing scopes must contain `beginBorrow`'s scope, therefore `extendBorrowScope` extends
  /// them together with it. That's why callers which extend `beginBorrow`'s scope can treat all of
  /// those `end_borrow`s alike: they neither limit the new scope nor may they precede its end.
  func isEndBorrow(ofScope beginBorrow: BeginBorrowValue?) -> Bool {
    guard let endBorrow = self as? EndBorrowInst else {
      return false
    }
    var scope = beginBorrow
    while let currentScope = scope {
      if endBorrow.borrow == currentScope.value {
        return true
      }
      // Only a `load_borrow`'s scope is enclosed by the borrow scope of the address' base reference.
      guard case .loadBorrow(let loadBorrow) = currentScope else {
        return false
      }
      scope = loadBorrow.address.beginBorrowOfAddress
    }
    return false
  }
}

extension Value {
  /// True if the value has "none" ownership and does not derive it from an `unchecked_ownership`,
  /// which only fakes "none" ownership for a value which actually needs a lifetime.
  func hasGenuineNoneOwnership(_ context: some Context) -> Bool {
    var worklist = ValueWorklist(context)
    defer { worklist.deinitialize() }

    worklist.pushIfNotVisited(self)
    while let value = worklist.pop() {

      if let loadBorrow = value as? LoadBorrowInst, let valueHint = loadBorrow.valueHint {
        // The `load_borrow` loads the same value as its value hint. This lets us follow value
        // hint chains created by RLE in loops, where the hint of a `load_borrow` is a phi which
        // gets an `unchecked_ownership` of the `load_borrow` (or of another `load_borrow` with
        // the same hint) as incoming value.
        worklist.pushIfNotVisited(valueHint)
        continue
      }
      if value.ownership != .none {
        // This also covers an `unchecked_ownership` of a value which still needs a lifetime,
        // because such an operand has ownership.
        return false
      }
      if let forwarding = value as? ForwardingInstruction {
        worklist.pushIfNotVisited(contentsOf: forwarding.forwardedOperands.values)
      } else if let phi = Phi(value) {
        worklist.pushIfNotVisited(contentsOf: phi.incomingValues)
      } else if let termResult = TerminatorResult(value) {
        // A terminator, e.g. a `switch_enum`, forwards its ownership to the block arguments of its
        // successors. Therefore the argument's "none" ownership can be faked by the terminator's
        // operand.
        guard let forwarding = termResult.terminator as? ForwardingInstruction else {
          return false
        }
        worklist.pushIfNotVisited(contentsOf: forwarding.forwardedOperands.values)
      }
    }
    return true
  }

  /// If this address is a projection of a borrowed reference, the `begin_borrow`/`load_borrow` which
  /// introduces that reference's borrow scope. That scope must enclose the lifetime of anything
  /// loaded from this address.
  var beginBorrowOfAddress: BeginBorrowValue? {
    if let baseReference = accessBase.reference {
      return BeginBorrowValue(baseReference.lookThroughForwardingInstructions)
    }
    return nil
  }

  /// Looks through forwarding instructions in the use-def chain and returns the original forwarded value.
  /// It looks through phi-arguments, terminator instructions and all kind of forwarding instructions
  /// which forward exactly one (non-trivial) operand.
  public var lookThroughForwardingInstructions: Value {
    if let bfi = definingInstruction as? BorrowedFromInst,
       !bfi.borrowedPhi.isReborrow,
       bfi.enclosingValues.count == 1
    {
      // Return the single forwarded enclosingValue
      return bfi.enclosingValues[0]
    }
    if let fi = definingInstruction as? ForwardingInstruction,
       let forwardedOp = fi.singleForwardedOperand
    {
       return forwardedOp.value.lookThroughForwardingInstructions
    } else if let termResult = TerminatorResult(self),
              let fi = termResult.terminator as? ForwardingInstruction,
              let forwardedOp = fi.singleForwardedOperand
    {
      return forwardedOp.value.lookThroughForwardingInstructions
    }
    return self
  }
}

//===----------------------------------------------------------------------===//
//                               Unit Tests
//===----------------------------------------------------------------------===//

let extendBorrowScopeTest = FunctionTest("extend_borrow_scope") {
    function, arguments, context in

  let borrowValue = arguments.takeValue()
  let rangeBegin = arguments.takeValue() as! SingleValueInstruction
  let expectedResult = arguments.takeBool()

  var range = InstructionRange(begin: rangeBegin, ends: rangeBegin.users, context)
  defer { range.deinitialize() }

  let result = extendBorrowScope(of: borrowValue, toOverlap: range, context)
  precondition(result == expectedResult)
}

extension ForwardingInstruction {
  /// Returns false if changing this instruction to forward guaranteed values would forward an address-only value
  /// without preserving its representation, which is not allowed before address lowering.
  /// See "Forwarding Address-Only Values" in Ownership.md.
  var canForwardGuaranteedAddressOnlyValues: Bool {
    let function = parentFunction
    if function.hasLoweredAddresses || preservesRepresentation {
      return true
    }
    return forwardedOperands.allSatisfy { $0.value.type.isLoadable(in: function) } &&
           forwardedResults.allSatisfy { $0.type.isLoadable(in: function) }
  }
}
