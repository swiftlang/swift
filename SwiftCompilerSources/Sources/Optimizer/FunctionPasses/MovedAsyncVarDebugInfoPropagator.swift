//===--- MovedAsyncVarDebugInfoPropagator.swift ---------------------------===//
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

/// Propagates the debug values of moved variables after the points where LLVM's CoroSplitter
/// will split a function into several coroutine funclets.
///
/// Rather than teaching LLVM how Swift needs its debug info to be emitted, the debug values which
/// describe a variable at a funclet edge are cloned right after the edge, so that after splitting,
/// the debug info is in the appropriate place. If different debug values reach the edge on
/// different paths, the variable is described as optimized out instead.
///
/// ```
///   debug_value [moveable_value_debuginfo] %0, let, name "x"
///   (%1, %2) = begin_apply %f()
///   debug_value [moveable_value_debuginfo] %0, let, name "x"    // <- inserted
/// ```
///
/// Variables which are described by `alloc_stack` and `alloc_box` instructions are first transferred to
/// a `debug_value`, as the analysis only handles `debug_value`s.
///
/// This pass uses ReachingDebugValues to find the correct debug value to clone at each point. If two predecessors
/// disagree on the value to use, a killed debug value is inserted.
let movedAsyncVarDebugInfoPropagator = FunctionPass(name: "sil-moved-async-var-dbginfo-propagator") {
  (function: Function, context: FunctionPassContext) in

  // Functions with no async funclet are skipped.
  guard function.instructions.contains(where: { isAsyncFuncletEdge($0) }) else {
    return
  }

  // Track all variables marked with [moveable_value_debuginfo]. If they are in an allocation,
  // move them into a debug_value instruction, as ReachingDebugValues only supports debug_value.
  var variables = TrackedVariables()
  for instruction in function.instructions {
    switch instruction {
    case let debugValue as DebugValueInst:
      if debugValue.usesMoveableValueDebugInfo {
        variables.insert(variableOf: debugValue)
      }
    case let allocStack as AllocStackInst where allocStack.usesMoveableValueDebugInfo:
      if let variable = allocStack.debugVariable {
        variables.insert(variableOf: transferVariable(variable, of: allocStack, context))
        allocStack.invalidateVarInfo(context)
      }
    case let allocBox as AllocBoxInst where allocBox.usesMoveableValueDebugInfo:
      if let variable = allocBox.debugVariable {
        variables.insert(variableOf: transferVariable(variable, of: allocBox, context))
        allocBox.invalidateVarInfo(context)
      }
    default:
      break
    }
  }
  guard variables.count > 0 else {
    return
  }

  let reaching = ReachingDebugValues(of: variables, in: function, client: FuncletEdges(), context)

  // Insert debug_values at each "transfer point", defined to be async funclet edges.
  reaching.forEachTransferPoint { edge, states in
    for (index, state) in states.enumerated() {
      let variable = variables.debugVariables[index]
      if let terminator = edge as? TermInst {
        // The funclet begins in each successor of a `yield`.
        for successor in terminator.successors {
          insertDebugValue(describing: variable, as: state, before: successor.instructions.first!, context)
        }
      } else {
        insertDebugValue(describing: variable, as: state, before: edge.next!, context)
      }
    }
  }
}

/// Define transfer points as being async funclet edges. They do not change the states of variables.
private struct FuncletEdges: ReachingDebugValuesClient {
  func isTransferPoint(_ instruction: Instruction) -> Bool {
    isAsyncFuncletEdge(instruction)
  }

  func transfer(after instruction: Instruction, states: inout [ReachingDebugValue]) {}
}

/// Inserts a debug value before `insertionPoint` which describes `variable` as `state` says: a clone
/// of the single debug value which reaches the point, killed otherwise.
private func insertDebugValue(describing variable: DebugVariableInstruction.DebugVariable,
                              as state: ReachingDebugValue,
                              before insertionPoint: Instruction,
                              _ context: FunctionPassContext) {
  switch state {
  case .debugValue(let source):
    // The cloned instruction has the location and scope of the insertion point, which represents the update point.
    var cloner = Cloner(cloneBefore: insertionPoint, context)
    defer { cloner.deinitialize() }
    // The clone uses the operands as they are.
    var mappedOperands = Set<HashableValue>()
    for operand in source.operands where !(operand.value is Undef) {
      if mappedOperands.insert(operand.value.hashable).inserted {
        cloner.recordFoldedValue(operand.value, mappedTo: operand.value)
      }
    }
    _ = cloner.clone(instruction: source)
  case .join, .undescribed:
    Builder(before: insertionPoint, context)
      .createKilledDebugValue(debugVariable: variable)
      .setUsesMoveableValueDebugInfo(context)
  }
}

/// Creates a `debug_value` after an `alloc_stack [moveable_value_debuginfo]` or
/// `alloc_box [moveable_value_debuginfo]`  with the same variable.
/// The allocation's variable must be invalidated after this.
private func transferVariable(_ variable: DebugVariableInstruction.DebugVariable,
                              of allocation: SingleValueInstruction,
                              _ context: FunctionPassContext) -> DebugValueInst {
  let debugValue = Builder(after: allocation, context).createDebugValue(value: allocation, debugVariable: variable)
  debugValue.setUsesMoveableValueDebugInfo(context)
  return debugValue
}

/// True if a new coroutine funclet begins immediately after this instruction.
///
/// Note that `instruction` can be a terminator in case of a `yield`.
private func isAsyncFuncletEdge(_ instruction: Instruction) -> Bool {
  switch instruction {
  case is BeginApplyInst, is TryBeginApplyInst, is EndApplyInst, is AbortApplyInst, is HopToExecutorInst, is YieldInst:
    return true
  case isFullApplySite:
    return (instruction as! FullApplySite).isAsync
  default:
    return false
  }
}
