//===- PackTypeElimination.swift - Eliminate packs in function arguments -===//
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

/// Eliminate pack element archetype (@pack_element) types.
///
/// If the type that a @pack_element type maps to can be statically determined,
/// cloning its corresponding open_pack_element instruction will register a
/// mapping from the @pack_element type to the concrete type. By recursively
/// cloning all type-dependent users of the open_pack_element, we eliminate the
/// @pack_element type. This enables generic specialization of code that uses
/// pack types.
///
/// There are two ways to determine the corresponding concrete type for a
/// @pack_element type:
/// - If every element of the pack is the same type, it will be that.
/// - If the index operand of open_pack_element is a scalar_pack_index, it will
///   be the type at the index indicated by the scalar_pack_index.
///
/// To enable the second option in as many cases as possible, we rewrite any
/// dynamic_pack_index and pack_pack_index instructions that we can to an
/// equivalent scalar_pack_index. We must rewrite open_pack_element and the
/// dynamic pack indexing instructions in the same pass to prevent verifier
/// errors. For instance, pack_element_get cannot use a scalar_pack_index to get
/// a pack element with a @pack_element type:
///
/// ```
///   %idx = scalar_pack_index 0 of $Pack{Int, Int, Int}
///   %ope = open_pack_element %idx of <each T> at <Pack{Int, Int, Int}>, shape $each T, id 1
///   // verifier error: scalar pack index must match exactly
///   %ptr = pack_element_get %idx of %0 : $*Pack{Int, Int, Int} as $*@pack_element(1) each T
/// ```
///
/// ```
///   %14 = alloc_pack $Pack{Double, String}
///   %15 = integer_literal $Builtin.Word, 0
///   %17 = dynamic_pack_index %15 of $Pack{Double, String}
///   %18 = open_pack_element %17 of <each Value> at <Pack{Double, String}>, shape $each U, id 6
///   %20 = unchecked_addr_cast %9 to $*@pack_element(6) each U
///   %21 = alloc_stack $@pack_element(6) each U
///   pack_element_set %21 : $*@pack_element(6) each U into %17 of %14
///   copy_addr %20 to [init] %21
///   %22 = function_ref @generic_op : $@convention(thin) <T> (@in_guaranteed T) -> ()
///   %23 = apply %22<@pack_element(6) each U>(%21) : $@convention(thin) <T> (@in_guaranteed T) -> ()
///   destroy_addr %21
///   dealloc_stack %21
///   dealloc_pack %14
/// ```
/// ->
/// ```
///   %14 = alloc_pack $Pack{Double, String}
///   %17 = scalar_pack_index 0 of $Pack{Double, String}
///   %20 = unchecked_addr_cast %9 to $*Double
///   %21 = alloc_stack $Double
///   copy_addr %20 to [init] %21
///   pack_element_set %21 : $*Double into %17 of %14
///   %22 = function_ref @generic_op : $@convention(thin) <T> (@in_guaranteed T) -> ()
///   %23 = apply %22<Double>(%21) : $@convention(thin) <T> (@in_guaranteed T) -> ()
///   destroy_addr %21
///   dealloc_stack %21
///   dealloc_pack %14
/// ```
let packTypeElimination = FunctionPass(name: "pack-type-elimination") {
  (function: Function, context: FunctionPassContext) in

  // tryEliminateOpenedPackElementTypes doesn't handle unreachable blocks. OSSA
  // forbids them, but lowered SIL may still contain them.
  if !function.hasOwnership {
    _ = context.removeDeadBlocks(in: function)
  }
  _ = tryEliminateOpenedPackElementTypes(in: function, context)
}

/// If an equivalent structural pack index can be determined for the provided
/// dynamic pack indexing instruction, replace it with an equivalent
/// scalar_pack_index. Returns true if the instruction was replaced.
private func tryRewriteToScalar(
  dynamicPackIndex inst: AnyPackIndexInst, in function: Function, _ context: FunctionPassContext
) -> Bool {
  guard let index = inst.structuralIndex
  else {
    return false
  }

  let builder = Builder(before: inst, context)
  let scalarPackIndex = builder.createScalarPackIndex(
    componentIndex: index, indexedPackType: inst.indexedPackType)
  inst.replace(with: scalarPackIndex, context)
  return true
}

/// Local archetype environments that have been remapped by the cloner. Their
/// users must be cloned to map uses of the original environment to a concrete
/// type or the new environment.
private struct RemappedEnvironments {
  private var environments = [GenericEnvironment]()
  private var instructions: SpecificInstructionSetWithCount<OpenPackElementInst>

  init(_ context: some Context) {
    self.instructions = SpecificInstructionSetWithCount<OpenPackElementInst>(context)
  }

  mutating func deinitialize() {
    self.instructions.deinitialize()
  }

  mutating func add(env: GenericEnvironment, inst: OpenPackElementInst) {
    environments.append(env)
    instructions.insert(inst)
  }

  func mustClone(_ inst: Instruction) -> Bool {
    if environments.isEmpty && instructions.isEmpty {
      return false
    }

    // Instructions that use a mapped local archetype or open_pack_element must
    // be cloned to eliminate the archetype.
    let hasElementArchetype = { (value: Value) in
      let canType = value.type.canonicalType
      return canType.hasLocalArchetype
        && environments.contains(where: { canType.hasLocalArchetype(from: $0) })
    }

    if !environments.isEmpty
      && (inst.definedOperands.values.contains(where: hasElementArchetype)
        || inst.results.contains(where: hasElementArchetype))
    {
      return true
    }

    if !instructions.isEmpty {
      for case let value as OpenPackElementInst in inst.typeDependentOperands.values {
        if instructions.contains(value) {
          return true
        }
      }
    }

    return false
  }
}

/// Returns true if the function was changed.
///
/// This function only visits reachable blocks, missing potential uses of local
/// archetypes in unreachable blocks. OSSA forbids unreachable blocks; callers
/// must remove them from non-OSSA functions.
func tryEliminateOpenedPackElementTypes(
  in function: Function, _ context: FunctionPassContext
) -> Bool {

  // Bail out to avoid expensive, destructive computations if there are no
  // open_pack_element instructions.
  if !function.instructions.contains(where: { $0 is OpenPackElementInst }) {
    return false
  }

  var changed = false
  // Substituting a concrete pack element for an element archetype can produce
  // an opaque result type, e.g. an associated type whose witness is `some P`.
  // The function's lowered types already look through opaque result types in
  // its type expansion context, so the cloned instructions must as well.
  var cloner = Cloner(in: function, substOpaqueArchetypes: true, context)
  defer { cloner.deinitialize() }

  var remappedEnvironments = RemappedEnvironments(context)
  defer { remappedEnvironments.deinitialize() }

  // open_pack_element instructions whose archetypes have been mapped to
  // concrete types, so they can be erased at the end of the function.
  var mappedOpenInsts = [OpenPackElementInst]()

  // We need a valid dominator tree, even if the current pass (notably
  // MandatoryPerformanceOptimizations) has changed the control flow.
  context.updateAnalysis()

  func process(_ block: BasicBlock) {
    // Apply substitutions to block arguments, skipping the entry block, whose
    // arguments cannot use local archetypes.
    if block != function.entryBlock {
      // Block arguments are not cloned. Instead, substitute the eliminated element
      // archetypes in their types, e.g. in the payload argument of a switch_enum.
      for (index, arg) in block.arguments.enumerated() {
        if arg.type.hasLocalArchetype {
          let newType = cloner.getOpType(arg.type)
          if newType != arg.type {
            _ = block.replacePhiArgumentAndReplaceAllUses(
              at: index, type: newType, ownership: arg.ownership, decl: arg.decl, context)
            changed = true
          }
        }
      }
    }

    for origInst in block.instructions {
      var inst = origInst

      if remappedEnvironments.mustClone(inst) {
        cloner.setInsertionPoint(before: origInst)

        let clone = cloner.clone(instruction: origInst)
        inst = clone
        changed = true

        // Cloning an open_pack_element opens a new environment. The users of
        // the original environment must be cloned as well to be remapped to it.
        if let opei = origInst as? OpenPackElementInst {
          let clone = clone as! OpenPackElementInst
          remappedEnvironments.add(env: opei.openedGenericEnvironment, inst: clone)

          // We may be able to eliminate the cloned open_pack_element's
          // archetype as well, since we have eliminated an archetype it uses.
          if let map = clone.elementArchetypeSubstitutionMap {
            // Register a mapping from the original instruction's generic
            // environment, since that's what later instructions still use.
            cloner.registerConcreteLocalArchetypeMapping(
              from: opei.openedGenericEnvironment, to: map)
            mappedOpenInsts.append(clone)
          }

          opei.replace(with: clone, context)

          // We have already added clone to mappedOpenInsts. Skip the rest of
          // the loop to avoid adding it again, since that would cause it to be
          // erased twice.
          continue
        }

        for (origResult, newResult) in zip(origInst.results, clone.results) {
          origResult.uses.replaceAll(with: newResult, context)
        }
        context.erase(instruction: origInst)
      }

      // Collect open_pack_element instructions whose element archetypes can be
      // eliminated, and register the SubstitutionMaps that will eliminate them with
      // the cloner.
      //
      // Rewrite dynamic_pack_index and pack_pack_index to scalar_pack_index when
      // possible to allow us to eliminate open_pack_element in more cases.
      switch inst {
      case let opei as OpenPackElementInst:
        if let map = opei.elementArchetypeSubstitutionMap {
          cloner.registerConcreteLocalArchetypeMapping(from: opei.openedGenericEnvironment, to: map)
          remappedEnvironments.add(env: opei.openedGenericEnvironment, inst: opei)
          mappedOpenInsts.append(opei)
        }
        break
      case let dpi as DynamicPackIndexInst:
        changed = tryRewriteToScalar(dynamicPackIndex: dpi, in: function, context) || changed
        break
      case let ppi as PackPackIndexInst:
        changed = tryRewriteToScalar(dynamicPackIndex: ppi, in: function, context) || changed
        break
      case let dvi as DebugValueInst:
        // Eliminate any pack type uses in the debug reconstruction block as well.
        if let reconstructionBlock = dvi.debugReconstructionBlock {
          process(reconstructionBlock)
        }
      default:
        break
      }
    }
  }

  // Traverse blocks in dominance order, so instructions that use a local
  // archetype are processed after the open_pack_element that introduced it.
  let blocks = context.dominatorTree.getDominanceOrder(startingAt: function.entryBlock)
  for block in blocks {
    process(block)
  }

  // All uses of the mapped open_pack_element instructions have been eliminated.
  // We can now erase them.
  changed = changed || !mappedOpenInsts.isEmpty
  for opei in mappedOpenInsts {
    context.erase(instruction: opei)
  }

  return changed
}
