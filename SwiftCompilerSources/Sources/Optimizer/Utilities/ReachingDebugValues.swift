//===--- ReachingDebugValues.swift - Debug values describing variables ----===//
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

import AST
import SIL

/// A set of variables, indexed in the order of insertion.
struct TrackedVariables {
  /// The complete info of each variable, as described by its first inserted debug value.
  private(set) var debugVariables = [DebugVariableInstruction.DebugVariable]()

  /// Maps each variable to its index in the array.
  private var indices = [DebugVariableInstruction.DebugVariable: Int]()

  /// The declarations of the variables. This avoids hashing the whole variable for each lookup, which is expensive.
  private var varDecls = Set<VarDecl?>()

  var count: Int { debugVariables.count }

  /// Inserts the variable which `debugValue` describes, if it is not contained yet.
  mutating func insert(variableOf debugValue: DebugValueInst) {
    guard let variable = debugValue.debugVariable, indices[variable] == nil else {
      return
    }
    indices[variable] = debugVariables.count
    debugVariables.append(variable)
    varDecls.insert(debugValue.varDecl)
  }

  /// The index of the variable which `debugValue` describes, or nil if it is untracked.
  func index(ofVariableOf debugValue: DebugValueInst) -> Int? {
    guard varDecls.contains(debugValue.varDecl) else {
      return nil
    }
    return debugValue.debugVariable.flatMap { indices[$0] }
  }
}

/// What describes a tracked variable at a point of the function.
///
/// For example, the state of "x" propagates like this:
/// ```
/// bb0:                                 // starts with     .undescribed
///   debug_value %0, var, name "x"      // updated to      .debugValue(debug_value %0)
///   cond_br %c, bb1, bb2
/// bb1:                                 // inherits(bb0)   .debugValue(debug_value %0)
///   debug_value %1, var, name "x"      // updated to      .debugValue(debug_value %1)
///   br bb3
/// bb2:                                 // inherits(bb0)   .debugValue(debug_value %0)
///   br bb3
/// bb3:                                 // merges(bb1,bb2) .join(bb3, [debug_value %1, debug_value %0])
///   br bb4
/// bb4:                                 // inherits(bb3)   .join(bb3, [debug_value %1, debug_value %0])
/// ```
///
/// Undescribed always wins, so with no initial `debug_value`:
/// ```
/// bb0:                                 // starts with     .undescribed
///   cond_br %c, bb1, bb2
/// bb1:                                 // inherits(bb0)   .undescribed
///   debug_value %1, var, name "x"      // updated to      .debugValue(debug_value %1)
///   br bb3
/// bb2:                                 // inherits(bb0)   .undescribed
///   br bb3
/// bb3:                                 // merges(bb1,bb2) .undescribed
///   br bb4
/// bb4:                                 // inherits(bb3)   .undescribed
/// ```
/// Here, "x" is only available in bb1, and considered optimized out in the other blocks.
/// `.undescribed` is not a kill: if constant folding later replaces `cond_br %c, bb1, bb2` with
/// `br bb1`, `debug_value %1` describes "x" in bb3 and bb4 again.
enum ReachingDebugValue {
  /// A single debug value describes the variable.
  case debugValue(DebugValueInst)

  /// The value of the variable is unknown. The value may be defined on a path, and killed or never
  /// described on another path: the value cannot be salvaged with the given information.
  case undescribed

  /// Different debug values reach the point on different paths, which join at the beginning of
  /// the block. The value of the variable is known to be one of the incoming debug values,
  /// but it cannot be speculated which one.
  ///
  /// The incoming debug values are kept, rather than collapsed into a single "divergent" marker,
  /// because clients need to know which memory the possible values depend on. For example,
  /// DeadObjectElimination only kills the variable at a store if one of these debug values reads
  /// the stored memory; a bare marker would force it to kill at every store. Some clients may
  /// also try to keep the common fields of differing structs.
  case join(BasicBlock, debugValues: [DebugValueInst])
}

/// Customizes `ReachingDebugValues`.
protocol ReachingDebugValuesClient {
  /// True if `transfer` may change a state after `instruction`. `transfer` is only called for
  /// these instructions.
  func isTransferPoint(_ instruction: Instruction) -> Bool

  /// Updates `states`, the list of variable states, with the side effects of a non-debug instruction.
  ///
  /// This models the debug values which would be inserted after `instruction`. For example,
  /// DeadObjectElimination kills "x" at a store to memory which one of the joined debug values reads:
  /// ```
  /// bb1:
  ///   debug_value %m, var, name "x", expr op_deref
  ///   br bb3
  /// bb2:
  ///   debug_value %0, var, name "x"
  ///   br bb3
  /// bb3:                               // merges(bb1,bb2) .join(bb3, [debug_value %m, debug_value %0])
  ///   store %1 to [trivial] %m         // updated to      .undescribed
  /// ```
  ///
  /// The analysis is a forward dataflow, so `transfer` must be monotonic: it may only move a state
  /// from a debug value to a join, or to `.undescribed`, never back.
  func transfer(after instruction: Instruction, states: inout [ReachingDebugValue])
}

/// Computes, for each point of a region of a function, what describes each tracked variable at the
/// point.
///
/// A debug value describes its variable until the next debug value of the variable. Optimizations
/// use this to describe variables at new points:
/// * Optimizations which replace memory by SSA values, like DeadObjectElimination, insert a clone of
///   the reaching debug value after each store.
/// * Optimizations which merge control flow paths, like SimplifyCFG, join the debug values of the
///   paths.
/// * The propagation of debug values into async funclets clones the reaching debug values after
///   each suspension point.
///
/// The region starts at `begin`, whose block dominates the other blocks of the region. The variables
/// are undescribed at `begin`, and along the edges which enter the region elsewhere.
///
/// This is a forward data-flow analysis: the state of each variable at the beginning of a block is
/// the merge of the states at the end of its predecessors, and `solve` iterates until a fixed point.
///
/// Complexity: the blocks are visited in reverse post-order, and a block is walked again only if
/// the state at its beginning changed, which only a loop back edge can cause. A block is
/// therefore typically walked once, or twice in a loop.
struct ReachingDebugValues<Client: ReachingDebugValuesClient> {
  /// The list of tracked variables.
  /// The analysis ignores any variable not part of this list.
  let variables: TrackedVariables

  /// The client may customize part of this analysis, for example, to model a side effect
  /// of an instruction.
  private let client: Client

  /// The instruction at which the analysis starts.
  private let begin: Instruction

  /// The blocks of the region, in reverse post-order.
  private let blocks: [BasicBlock]

  /// The index of each block in `blocks`. The states of a block are at the same index.
  private var positions = [BasicBlock: Int]()

  /// A map of the information for each `debug_value` instruction: its variable index in `TrackedVariables`,
  /// and its identifier, which allows grouping identical instructions.
  private var debugValueInfo = [DebugValueInst: (variableIndex: Int, id: DebugValueID)]()

  /// For each block, the list of instructions which update or may update a tracked variable.
  private var updatePoints = [[UpdatePoint]]()

  /// For each block, the list of states for each variable at the beginning of this block.
  /// The array is first indexed by the block index in `blocks`, then by the variable index in `variables`.
  /// Nil if the block is not visited yet.
  private var entryStates: [[ReachingDebugValue]?]

  /// For each block, the list of states for each variable at the end of this block.
  private var exitStates: [[ReachingDebugValue]?]

  private let undescribedState: [ReachingDebugValue]

  /// `region` must contain the block of `begin`.
  init(of variables: TrackedVariables, in region: BasicBlockSet, startingAt begin: Instruction,
       client: Client, _ context: some Context) {
    self.init(of: variables, blocks: reversePostOrder(of: region, from: begin.parentBlock, context),
              startingAt: begin, client: client)
  }

  /// The region is the whole function, starting at its first instruction.
  init(of variables: TrackedVariables, in function: Function, client: Client, _ context: some Context) {
    self.init(of: variables, blocks: function.postOrderBlocks(context).reversed(),
              startingAt: function.entryBlock.instructions.first!, client: client)
  }

  /// `blocks` are the blocks of the region in reverse post-order, starting with the block of `begin`.
  private init(of variables: TrackedVariables, blocks: [BasicBlock], startingAt begin: Instruction,
               client: Client) {
    self.variables = variables
    self.client = client
    self.begin = begin
    self.blocks = blocks
    self.entryStates = Array(repeating: nil, count: blocks.count)
    self.exitStates = Array(repeating: nil, count: blocks.count)
    self.undescribedState = Array(repeating: .undescribed, count: variables.count)
    for (position, block) in blocks.enumerated() {
      positions[block] = position
    }
    collectUpdatePoints()
    solve()
  }

  /// What describes each variable at the beginning of `block`, or at `begin` if it is in `block`.
  /// Nil if `block` is not in the region, or is unreachable.
  func reachingDebugValues(atBeginOf block: BasicBlock) -> [ReachingDebugValue]? {
    guard let blockIndex = positions[block] else {
      return nil
    }
    return entryStates[blockIndex]
  }

  /// What describes variable `index` at the end of each predecessor of `block` which is not
  /// unreachable.
  func incoming(ofVariable index: Int,
                atBeginOf block: BasicBlock) -> [(predecessor: BasicBlock, reaching: ReachingDebugValue)] {
    // `compactMap` will only skip over unreachable predecessors.
    block.predecessors.compactMap { pred in exitState(of: pred).map { (predecessor: pred, reaching: $0[index]) } }
  }

  /// Calls `body` with each transfer point of the client in the region, and what describes each
  /// variable before the instruction.
  ///
  /// `body` must not change the blocks of the region.
  func forEachTransferPoint(body: (Instruction, [ReachingDebugValue]) -> ()) {
    for position in blocks.indices {
      if let entryState = entryStates[position] {
        _ = walk(updatePoints[position], from: entryState, body: body)
      }
    }
  }

  /// Computes `debugValueInfo` and `updatePoints` for `blocks`.
  private mutating func collectUpdatePoints() {
    var assignedIDMap = [DebugValueIDKey: DebugValueID]()
    var numIDs = 0
    func newID() -> DebugValueID {
      defer { numIDs += 1 }
      return DebugValueID(value: numIDs)
    }

    for block in blocks {
      var blockUpdatePoints = [UpdatePoint]()
      for inst in instructions(of: block) {
        guard let debugValue = inst as? DebugValueInst else {
          if client.isTransferPoint(inst) {
            blockUpdatePoints.append(.transferPoint(inst))
          }
          continue
        }
        // Skip over untracked variables.
        guard let variableIndex = variables.index(ofVariableOf: debugValue) else {
          continue
        }
        let id: DebugValueID
        if debugValue.debugReconstructionBlock == nil && debugValue.operands.count == 1 {
          // Debug values with no reconstruction block are considered identical if they have the same
          // variable and operand.
          let key = DebugValueIDKey(variableIndex: variableIndex, operand: debugValue.operands[0].value.hashable)
          if let existingID = assignedIDMap[key] {
            id = existingID
          } else {
            id = newID()
            assignedIDMap[key] = id
          }
        } else {
          id = newID()
        }
        debugValueInfo[debugValue] = (variableIndex, id)
        blockUpdatePoints.append(.debugValue(debugValue, variableIndex: variableIndex))
      }
      updatePoints.append(blockUpdatePoints)
    }
  }

  /// Computes `entryStates` and `exitStates` of `blocks`.
  private mutating func solve() {
    // Visits the blocks in reverse post-order, and a block again when the exit state of a
    // predecessor changed. `needsUpdate[position]` is set for each successor when a predecessor is visited.
    // A change along a back edge needs another sweep.
    var needsUpdate = [Bool](repeating: true, count: blocks.count)
    var needsAnotherSweep = true
    while needsAnotherSweep {
      needsAnotherSweep = false
      for position in blocks.indices where needsUpdate[position] {
        needsUpdate[position] = false
        guard let entryState = mergedEntryState(blockPosition: position) else {
          // `blocks` is in reverse post-order: apart from `begin`'s block, each block has a predecessor which
          // was visited earlier in this sweep, or which is outside the region.
          fatalError("basic block must have a visited predecessor")
        }
        // If the entry state hasn't changed, skip the walk, as it would produce the same result.
        if let previousEntryState = entryStates[position], areStatesIdentical(entryState, previousEntryState) {
          continue
        }
        entryStates[position] = entryState
        let exitState = walk(updatePoints[position], from: entryState) { _, _ in }
        if let previousExitState = exitStates[position], areStatesIdentical(exitState, previousExitState) {
          continue
        }
        exitStates[position] = exitState
        for successor in blocks[position].successors {
          if let successorPosition = positions[successor] {
            needsUpdate[successorPosition] = true
            // A back edge: the successor was already visited in this sweep.
            needsAnotherSweep = needsAnotherSweep || successorPosition <= position
          }
        }
      }
    }
  }

  /// The state at the end of `block`. Undescribed if `block` is outside of the region, nil if it is
  /// not visited yet.
  private func exitState(of block: BasicBlock) -> [ReachingDebugValue]? {
    guard let position = positions[block] else {
      return undescribedState
    }
    return exitStates[position]
  }

  /// Merges the exit states of the visited predecessors of the block at `position` in `blocks` with its
  /// previously computed entry state. Returns nil if no predecessor has been visited yet.
  private func mergedEntryState(blockPosition position: Int) -> [ReachingDebugValue]? {
    let block = blocks[position]
    if block == begin.parentBlock {
      return undescribedState
    }
    let predecessorStates = block.predecessors.compactMap { exitState(of: $0) }
    if predecessorStates.isEmpty {
      return nil
    }
    let previous = entryStates[position]
    // With one visited predecessor and no previous state, the entry state is just the predecessor's exit state.
    if previous == nil && predecessorStates.count == 1 {
      return predecessorStates[0]
    }
    return (0..<variables.count).map { index in
      merge(incoming: predecessorStates.lazy.map { $0[index] }, at: block, previous: previous?[index])
    }
  }

  /// Merges the states for one variable fragment. `incoming` contains the state of the variable for each predecessor,
  /// and `previous` contains the previously computed state, if it has been computed.
  private func merge(incoming: some Collection<ReachingDebugValue>, at block: BasicBlock,
                     previous: ReachingDebugValue?) -> ReachingDebugValue {
    // A previously undescribed variable cannot become described.
    if case .undescribed? = previous {
      return .undescribed
    }
    // A variable undescribed on any path is undescribed.
    if incoming.contains(where: { areStatesEquivalent($0, .undescribed) }) {
      return .undescribed
    }
    // Collects each incoming debug_value, deduplicating identical ones.
    func collectDebugValues() -> [DebugValueInst] {
      var debugValues = [DebugValueInst]()
      var collectedIDs = Set<DebugValueID>()
      for value in incoming {
        for debugValue in value.debugValues where collectedIDs.insert(id(of: debugValue)).inserted {
          debugValues.append(debugValue)
        }
      }
      return debugValues
    }
    // A join at this block stays a join, so that the dataflow terminates.
    if case .join(block, _)? = previous {
      return .join(block, debugValues: collectDebugValues())
    }
    let first = incoming.first!
    // If the incoming states differ, there is a join at this block.
    if !incoming.allSatisfy({ areStatesEquivalent($0, first) }) {
      return .join(block, debugValues: collectDebugValues())
    }
    // `areStatesEquivalent` allows debugValues in a join to differ, unite them.
    if case .join(let joinBlock, _) = first {
      return .join(joinBlock, debugValues: collectDebugValues())
    }
    return first
  }

  /// Applies the `updatePoints` of a block to its entry state, and returns the state at its end. Calls
  /// `body` for each transfer point, with the state before it.
  private func walk(_ updatePoints: [UpdatePoint], from entryState: [ReachingDebugValue],
                    body: (Instruction, [ReachingDebugValue]) -> ()) -> [ReachingDebugValue] {
    var state = entryState
    for updatePoint in updatePoints {
      switch updatePoint {
      case .debugValue(let debugValue, let variableIndex):
        state[variableIndex] = .debugValue(debugValue)
      case .transferPoint(let inst):
        body(inst, state)
        client.transfer(after: inst, states: &state)
      }
    }
    return state
  }

  /// The instructions of `block` in the region. Instructions before `begin` are not included.
  private func instructions(of block: BasicBlock) -> InstructionList {
    InstructionList(first: block == begin.parentBlock ? begin : block.instructions.first)
  }

  private func id(of debugValue: DebugValueInst) -> DebugValueID {
    debugValueInfo[debugValue]!.id
  }

  /// True if both describe the variable the same way: joins at the same block are equivalent, even
  /// if they have collected different debug values so far.
  private func areStatesEquivalent(_ lhs: ReachingDebugValue, _ rhs: ReachingDebugValue) -> Bool {
    switch (lhs, rhs) {
    case (.debugValue(let lhsDebugValue), .debugValue(let rhsDebugValue)):
      return id(of: lhsDebugValue) == id(of: rhsDebugValue)
    case (.undescribed, .undescribed):
      return true
    case (.join(let lhsBlock, _), .join(let rhsBlock, _)):
      return lhsBlock == rhsBlock
    default:
      return false
    }
  }

  /// True if both are equivalent and, for joins, have the same debug values.
  private func areStatesIdentical(_ lhs: ReachingDebugValue, _ rhs: ReachingDebugValue) -> Bool {
    guard areStatesEquivalent(lhs, rhs) else {
      return false
    }
    guard case .join(_, let lhsDebugValues) = lhs, case .join(_, let rhsDebugValues) = rhs else {
      return true
    }
    return lhsDebugValues.count == rhsDebugValues.count &&
           Set(lhsDebugValues.map { id(of: $0) }) == Set(rhsDebugValues.map { id(of: $0) })
  }

  private func areStatesIdentical(_ lhs: [ReachingDebugValue], _ rhs: [ReachingDebugValue]) -> Bool {
    zip(lhs, rhs).allSatisfy { areStatesIdentical($0, $1) }
  }
}

/// The blocks of `region` reachable from `entry` within the region, in reverse post-order.
private func reversePostOrder(of region: BasicBlockSet, from entry: BasicBlock,
                              _ context: some Context) -> [BasicBlock] {
  // This copies PostOrderBlockIterator in PostOrderBlocks.swift, with an added filter to only
  // include blocks in the region, starting at `entry` rather than the function's entry block.
  var visited = BasicBlockSet(context)
  defer { visited.deinitialize() }
  var postOrder = [BasicBlock]()
  // The current path of the depth-first walk, with the index of the next successor to visit.
  var path = Stack<(block: BasicBlock, nextSuccessor: Int)>(context)
  defer { path.deinitialize() }
  visited.insert(entry)
  path.push((entry, 0))
  while let top = path.pop() {
    let successors = top.block.successors
    if top.nextSuccessor >= successors.count {
      postOrder.append(top.block)
      continue
    }
    path.push((top.block, top.nextSuccessor + 1))
    let successor = successors[top.nextSuccessor]
    if region.contains(successor) && visited.insert(successor) {
      path.push((successor, 0))
    }
  }
  postOrder.reverse()
  return postOrder
}

/// An instruction which may change the state of a tracked variable.
private enum UpdatePoint {
  /// A debug value of a tracked variable.
  case debugValue(DebugValueInst, variableIndex: Int)

  /// A transfer point of the client.
  case transferPoint(Instruction)
}

/// An identifier for a `debug_value` instruction. Identical debug values have the same identifier.
///
/// For example, "x" is not a join in bb3:
/// ```
/// bb1:
///   debug_value %0, var, name "x"      // updated to      .debugValue(debug_value %0)
///   br bb3
/// bb2:
///   debug_value %0, var, name "x"      // updated to      .debugValue(debug_value %0)
///   br bb3
/// bb3:                                 // merges(bb1,bb2) .debugValue(debug_value %0)
/// ```
private struct DebugValueID: Hashable {
  let value: Int
}

/// The key which gives identical debug values without a reconstruction block the same `DebugValueID`.
private struct DebugValueIDKey: Hashable {
  let variableIndex: Int
  let operand: HashableValue
}

private extension ReachingDebugValue {
  var debugValues: [DebugValueInst] {
    switch self {
    case .debugValue(let debugValue):
      return [debugValue]
    case .undescribed:
      return []
    case .join(_, let debugValues):
      return debugValues
    }
  }
}
