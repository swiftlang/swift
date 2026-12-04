//===--- AllocBoxToStack.swift --------------------------------------------===//
//
// This source file is part of the Swift.org open source project
//
// Copyright (c) 2014 - 2025 Apple Inc. and the Swift project authors
// Licensed under Apache License v2.0 with Runtime Library Exception
//
// See https://swift.org/LICENSE.txt for license information
// See https://swift.org/CONTRIBUTORS.txt for the list of Swift project authors
//
//===----------------------------------------------------------------------===//

import SIL

/// Replaces `alloc_box` with `alloc_stack` if the box is not escaping.
///
/// ```
///   %1 = alloc_box  ${ var T }
///   %2 = project_box %1, 0
///   ...
///   store %3 to %2              // uses of the box field
///   ...
///   destroy_value %1            // end of lifetime of the box
/// ```
/// ->
/// ```
///   %2 = alloc_stack $T
///   ...
///   store %3 to %2              // uses of the stack location
///   ...
///   destroy_addr %2             // end of lifetime
///   dealloc_stack %2
/// ```
///
/// This transformation also works inter-procedurally. If the box is passed to a callee,
/// the callee is specialized: instead of the box argument the stack address is passed
/// as `@inout_aliasable` parameter:
///
/// ```
///   sil @closure : $(@guaranteed var { T }) -> () {
///   bb0(%0 : @guaranteed ${ var T }):
///     %1 = project_box %0
///     %2 = load %1
///     ...
/// ```
/// ->
/// ```
///   sil @specialized_closure : $(@inout_aliasable T) -> () {
///   bb0(%0 : $*T):
///     %2 = load %0
///     ...
/// ```
///
let allocBoxToStack = FunctionPass(name: "allocbox-to-stack") {
  (function: Function, context: FunctionPassContext) in

  guard function.hasOwnership else {
    return
  }

  _ = tryConvertBoxesToStack(in: function, isMandatory: false, context)
}

/// The "mandatory" version of the pass, which runs in the mandatory pipeline.
/// In contrast to the regular version, it is a module pass because it deletes the originals
/// of specialized closures, so that successive diagnostic passes don't report errors for
/// the unspecialized closures.
///
let mandatoryAllocBoxToStack = ModulePass(name: "mandatory-allocbox-to-stack") {
  (moduleContext: ModulePassContext) in

  var worklist = FunctionWorklist()
  worklist.pushIfNotVisited(contentsOf: moduleContext.functions)

  var originalsOfSpecializedFunctions = FunctionWorklist()

  while let function = worklist.pop() {
    moduleContext.transform(function: function) { context in
      let specFns = tryConvertBoxesToStack(in: function, isMandatory: true, context)
      worklist.pushIfNotVisited(contentsOf: specFns.specializedFunctions)
      originalsOfSpecializedFunctions.pushIfNotVisited(contentsOf: specFns.originalFunctions)
    }
  }

  /// This is needed because box-promotion is mandatory for non-copyable types. Without removing the
  /// original, un-specialized versions of closures we risk getting false errors in diagnostic passes.
  /// At -Onone, closures and local functions are kept for the debugger. Erase them anyway, so that
  /// diagnostics don't differ between -Onone and -O.
  eraseIfDead(functions: originalsOfSpecializedFunctions.functions, moduleContext,
              ignoringDebuggerPreservation: true)
}

/// Converts all non-escaping `alloc_box` to `alloc_stack` and specializes called functions if a
/// box is passed to a function.
/// Returns the list of original functions for which a specialization has been created.
private func tryConvertBoxesToStack(in function: Function, isMandatory: Bool,
                                    _ context: FunctionPassContext
) -> FunctionSpecializations {
  var promotableBoxes = Array<(AllocBoxInst, Flags)>()
  var functionsToSpecialize = FunctionSpecializations(isMandatory: isMandatory)

  findPromotableBoxes(in: function, isMandatory: isMandatory, context, &promotableBoxes, &functionsToSpecialize)

  functionsToSpecialize.createSpecializedFunctions(context)

  // First, create all alloc_stacks (and insert destroy_addr/dealloc_stack)
  // before rewriting any uses. This is important because rewriteUses may
  // specialize apply sites, changing their argument conventions from @owned
  // to @inout_aliasable. If we interleave createAllocStack and rewriteUses,
  // processing the first box rewrites the apply for ALL boxes, so
  // getFinalDestroys for subsequent boxes won't find the apply as a final
  // destroy, and their dealloc_stacks will be missing.
  var stacks = Array<Value>()
  for (box, flags) in promotableBoxes {
    stacks.append(createAllocStack(for: box, flags: flags, context))
  }
  for ((box, _), stack) in zip(promotableBoxes, stacks) {
    functionsToSpecialize.rewriteUses(of: box, with: stack, context)
    context.erase(instruction: box)

    hoistMarkUnresolvedInsts(stackAddress: stack, checkKind: .consumableAndAssignable, context)
  }
  if !promotableBoxes.isEmpty {
    context.fixStackNesting(in: function)
  }

  return functionsToSpecialize
}

private func findPromotableBoxes(in function: Function, isMandatory: Bool, _ context: FunctionPassContext,
                                 _ promotableBoxes: inout Array<(AllocBoxInst, Flags)>,
                                 _ functionsToSpecialize: inout FunctionSpecializations
) {
  // The mandatory pass makes the accesses of a promoted box static, and DiagnoseStaticExclusivity
  // checks them after promotion. Only promote a box if that is equivalent to dynamic enforcement.
  let accessSummary = isMandatory ? BoxAccessSummary(context) : nil
  for inst in function.instructions {
    if let allocBox = inst as? AllocBoxInst {
      if let (promotableArgs, flags) = canPromote(allocBox: allocBox, accessSummary) {
        promotableBoxes.append((allocBox, flags))
        functionsToSpecialize.add(promotableArguments: promotableArgs)
      }
    }
  }
}

/// Promotion is mandatory for noncopyable variables, because the move-only checker runs after
/// MandatoryAllocBoxToStack and requires it.
///
/// FIXME: DiagnoseStaticExclusivity may now reject a conflict on a noncopyable variable that only
/// happens on some paths (test/SILOptimizer/exclusivity_static_diagnostics_noncopyable_box.swift).
/// Running the new move checker before MandatoryAllocBoxToStack would remove this exception.
private func isNoncopyable(_ allocBox: AllocBoxInst) -> Bool {
  allocBox.type.getBoxFields(in: allocBox.parentFunction)[0].isMoveOnly
}

private typealias Flags = (isLexical: Bool, isFromVarDecl: Bool)

private func canPromote(allocBox: AllocBoxInst, _ accessSummary: BoxAccessSummary?
) -> (promotableArguments: [FunctionArgument], flags: Flags)? {
  // For simplicity we only support boxes with a single field. This is okay because SILGen only generates
  // such kind of boxes.
  guard allocBox.type.getBoxFields(in: allocBox.parentFunction).count == 1 else {
    return nil
  }

  var argumentsToPromote = Array<FunctionArgument>()
  var flags = (isLexical: false, isFromVarDecl: false)

  // Contains all visited box _and_ closure values (`partial_apply`) of the current function and
  // all callees, which need to be specialized.
  var worklist = CrossFunctionValueWorklist()
  worklist.pushIfNotVisited(allocBox)

  while let value = worklist.pop() {
    for use in value.uses {
      // Note: all instructions which are handled here must also be handled in `FunctionSpecializations.rewriteUses`!
      switch use.instruction {
      case is ProjectBoxInst, is DestroyValueInst,
           is EndBorrowInst, is DebugValueInst, is DeallocStackInst, is IgnoredUseInst:
        break
      case let deallocBox as DeallocBoxInst where deallocBox.parentFunction == allocBox.parentFunction:
        break
      case let beginBorrow as BeginBorrowInst:
        flags.isLexical = flags.isLexical || beginBorrow.isLexical
        flags.isFromVarDecl = flags.isFromVarDecl || beginBorrow.isFromVarDecl
        fallthrough
      case is MarkUninitializedInst, is CopyValueInst, is MoveValueInst:
        worklist.pushIfNotVisited(use.instruction as! SingleValueInstruction)
      case let markDep as MarkDependenceInstruction
             where accessSummary == nil && markDep.isNonEscaping && value.type.isBox && use == markDep.baseOperand:
        // A non-escaping dependence on the box doesn't let it escape. This happens when a
        // non-escapable value borrows a noncopyable local variable, e.g. `let s = array.span`.
        // Only do this after diagnostics: the mandatory pass keeps the box so that the move-only
        // checker can diagnose consuming the variable while it is borrowed.
        break
      case let apply as ApplySite:
        if apply.isCallee(operand: use) {
          // Calling the closure does not escape the closure value.
          break
        }
        guard let callee = apply.getSpecializableCallee() else {
          return nil
        }
        let calleeArg = apply.calleeArgument(of: use, in: callee)!
        // Continue checking the box (or closure) value in the callee.
        worklist.pushIfNotVisited(calleeArg)

        if value.type.isBox {
          // We need to specialize this function by replacing the box argument with an address.
          argumentsToPromote.append(calleeArg)
        }
        if let partialApply = apply as? PartialApplyInst {
          // We need to check if the captured argument is escaping via the partial_apply.
          worklist.pushIfNotVisited(partialApply)
        }
      default:
        return nil
      }
    }
  }
  // In the mandatory pass, only promote a box if static checking of its accesses is equivalent to
  // dynamic enforcement. If no function argument is promoted, the box's accesses are the same as before.
  if !argumentsToPromote.isEmpty, !isNoncopyable(allocBox), let accessSummary {
    if !accessSummary.isStaticallyCheckable(allocBox) {
      return nil
    }
  }
  return (argumentsToPromote, flags)
}

/// Utility for specializing functions by promoting box arguments to `@inout_aliasable` address arguments.
private struct FunctionSpecializations {

  // All box arguments (in all functions) which are promoted from box to address.
  private var promotableArguments = CrossFunctionValueWorklist()
  private var originals = FunctionWorklist()
  private var originalToSpecialized = Dictionary<Function, Function>()
  private let isMandatory: Bool

  init(isMandatory: Bool) { self.isMandatory = isMandatory }

  var originalFunctions: [Function] { originals.functions }
  var specializedFunctions: [Function] { originals.functions.lazy.map { originalToSpecialized[$0]! } }

  mutating func add(promotableArguments: [FunctionArgument]) {
    for arg in promotableArguments {
      self.promotableArguments.pushIfNotVisited(arg)
      self.originals.pushIfNotVisited(arg.parentFunction)
    }
  }

  mutating func createSpecializedFunctions(_ context: FunctionPassContext) {
    // It's important to first create _all_ declarations before creating the function bodies, because
    // a function body may reference another specialized declaration - in any order.
    for f in originals.functions {
      originalToSpecialized[f] = createSpecializedDeclaration(for: f, context)
    }
    for f in originals.functions {
      createSpecializedBody(for: f, context)
    }
  }

  /// Rewrites all uses of `box` with the `stack` address where `box` is either an `alloc_box` in
  /// the original function or a promoted box argument in a specialized function.
  func rewriteUses(of box: Value, with stack: Value, _ context: FunctionPassContext) {
    while let use = box.uses.first {
      let user = use.instruction
      switch user {
      case is DestroyValueInst, is EndBorrowInst, is DeallocBoxInst, is IgnoredUseInst:
        context.erase(instruction: user)
      case let projectBox as ProjectBoxInst:
        assert(projectBox.fieldIndex == 0, "only single-field boxes are handled")
        if isMandatory {
          // Once we have promoted the box to stack, access violations can be detected statically by the
          // DiagnoseStaticExclusivity pass (which runs after MandatoryAllocBoxToStack).
          // Therefore we can convert dynamic accesses to static accesses.
          makeAccessesStatic(of: projectBox, context)
        }
        projectBox.replace(with: stack, context)
      case is MarkUninitializedInst, is CopyValueInst, is BeginBorrowInst, is MoveValueInst:
        // First, replace the instruction with the original `box`, which adds more uses to `box`.
        // In a later iteration those additional uses will be handled.
        (user as! SingleValueInstruction).replace(with: box, context)
      case let markDep as MarkDependenceInstruction:
        // The value now depends on the stack location instead of the box.
        assert(use == markDep.baseOperand, "box must only be the base of a mark_dependence")
        use.set(to: stack, context)
      case let debugValue as DebugValueInst:
        if debugValue.debugReconstructionBlock != nil {
          // A box cannot be salvaged.
          debugValue.killOperand(index: use.index, context)
        } else {
          // A bare debug_value on an alloc_box describes the box content: repoint it to the alloc_stack with a deref.
          use.set(to: stack, context)
          debugValue.prependDeref(index: use.index)
        }
      case let apply as ApplySite:
        specialize(apply: apply, context)
      default:
        fatalError("unhandled box user")
      }
    }
  }

  /// Replaces `apply` with a new apply of the specialized callee.
  private func specialize(apply: ApplySite, _ context: FunctionPassContext) {
    let fri = apply.callee as! FunctionRefInst
    let callee = fri.referencedFunction
    let builder = Builder(before: apply, context)
    let newArgs = apply.argumentOperands.map { (argOp) -> Value in
      if promotableArguments.hasBeenPushed(apply.calleeArgument(of: argOp, in: callee)!) {
        return builder.createProjectBox(box: argOp.value, fieldIndex: 0)
      } else {
        return argOp.value
      }
    }
    apply.replace(withCallTo: originalToSpecialized[callee]!, arguments: newArgs, context)

    // It is important to delete the dead `function_ref`. Otherwise it will still reference the original
    // function which prevents deleting it in the mandatory-allocbox-to-stack pass.
    if fri.uses.isEmpty {
      context.erase(instruction: fri)
    }
  }

  private func createSpecializedDeclaration(for function: Function, _ context: FunctionPassContext) -> Function
  {
    let argIndices = function.arguments.enumerated().filter {
      promotableArguments.hasBeenPushed($0.element)
    }.map { $0.offset }
    let name = context.mangle(withBoxToStackPromotedArguments: argIndices, from: function)

    if let existingSpecialization = context.lookupFunction(name: name) {
      // This can happen if a previous run of the pass already created this specialization.
      return existingSpecialization
    }

    let params = function.convention.parameters.enumerated().map { (paramIdx, param) in
      let arg = function.arguments[function.convention.indirectSILResultCount + paramIdx]
      if promotableArguments.hasBeenPushed(arg) {
        return ParameterInfo(type: param.type.getBoxFields(in: function).singleElement!.canonicalType,
                             convention: .indirectInoutAliasable,
                             options: 0,
                             hasLoweredAddresses: param.hasLoweredAddresses)
      } else {
        return param
      }
    }
    return context.createSpecializedFunctionDeclaration(from: function, withName: name, withParams: params)
  }

  private func createSpecializedBody(for original: Function, _ context: FunctionPassContext)
  {
    let specializedFunc = originalToSpecialized[original]!
    if specializedFunc.isDefinition {
      // This can happen if a previous run of the pass already created this specialization.
      return
    }
    context.buildSpecializedFunction(specializedFunction: specializedFunc) { (specializedFunc, specContext) in
      if original.isGeneric {
        // The specialized function has the same generic environment as the original function.
        // Still, clone with the identity substitutions instead of using a plain cloner, because
        // the identity replacement of a pack archetype `each T` is `Pack{repeat each T}` and not
        // `each T`. A plain cloner would "substitute" `each T` with itself when it remaps a
        // substitution map which contains local archetypes. Inside a pack expansion this increases
        // the pack element level, e.g. `Pack{repeat each T}` would become `Pack{repeat (each T)^1}`.
        cloneAndSpecializeFunction(from: original, toEmpty: specializedFunc,
                                   substitutions: original.forwardingSubstitutionMap, specContext)
      } else {
        cloneFunction(from: original, toEmpty: specializedFunc, specContext)
      }

      replaceBoxWithStackArguments(in: specializedFunc, original: original, specContext)
    }
    context.notifyNewFunction(function: specializedFunc, derivedFrom: original)
  }

  private func replaceBoxWithStackArguments(in specializedFunc: Function, original: Function,
                                            _ context: FunctionPassContext
  ) {
    for (argIdx, (origBoxArg, boxArg)) in zip(original.arguments, specializedFunc.arguments).enumerated() {
      if promotableArguments.hasBeenPushed(origBoxArg) {
        let boxFields = boxArg.type.getBoxFields(in: specializedFunc)
        let stackArg = specializedFunc.entryBlock.insertFunctionArgument(
          atPosition: argIdx, type: boxFields[0], ownership: .none, decl: boxArg.decl, context)
        stackArg.copyFlags(from: boxArg, context)

        rewriteUses(of: boxArg, with: stackArg, context)
        specializedFunc.entryBlock.eraseArgument(at: argIdx + 1, context)

        hoistMarkUnresolvedInsts(
          stackAddress: stackArg,
          checkKind: boxFields.isMutable(fieldIndex: 0) ? .consumableAndAssignable : .noConsumeOrAssign,
          context)
      }
    }
  }
}

/// Replaces an `alloc_box` with an `alloc_stack` and inserts `destroy_addr` and `dealloc_stack`
/// at the end of the lifetime.
private func createAllocStack(for allocBox: AllocBoxInst, flags: Flags, _ context: FunctionPassContext) -> Value {
  let builder = Builder(before: allocBox, context)
  let unboxedType = allocBox.type.getBoxFields(in: allocBox.parentFunction)[0]
  let asi = builder.createAllocStack(unboxedType,
                                     debugVariable: allocBox.debugVariable,
                                     hasDynamicLifetime: allocBox.hasDynamicLifetime,
                                     isLexical: flags.isLexical,
                                     isFromVarDecl: flags.isFromVarDecl)
  let stackLocation: Value
  if let mu = allocBox.uses.singleUser(ofType: MarkUninitializedInst.self) {
    stackLocation = builder.createMarkUninitialized(value: asi, kind: mu.kind)
  } else {
    stackLocation = asi
  }

  for destroy in getFinalDestroys(of: allocBox, context) {
    if destroy.isDeadEndDestroy {
      // Don't bother to create destroy_addr and dealloc_stack instructions in dead-ends.
      continue
    }
    let loc = allocBox.location.asCleanup.withScope(of: destroy.location)
    Builder.insert(after: destroy, location: loc, context) { builder in
      if !unboxedType.isTrivial(in: allocBox.parentFunction), !(destroy is DeallocBoxInst) {
        builder.createDestroyAddr(address: stackLocation)
      }
      builder.createDeallocStack(asi)
    }
  }
  return stackLocation
}

/// Returns the list of final destroy instructions of `allocBox`.
/// In case the box is copied, not all `destroy_value`s are final destroys, e.g.
/// ```
///   %1 = alloc_box  ${ var T }
///   %2 = copy_value %1
///   destroy_value %1            // not a final destroy
///   destroy_value %2            // a final destroy
/// ```
private func getFinalDestroys(of allocBox: AllocBoxInst, _ context: FunctionPassContext) -> [Instruction] {
  var liverange = InstructionRange(for: allocBox, context)
  defer { liverange.deinitialize() }

  var worklist = ValueWorklist(context)
  defer { worklist.deinitialize() }
  worklist.pushIfNotVisited(allocBox)

  var destroys = Stack<Instruction>(context)
  defer { destroys.deinitialize() }

  while let value = worklist.pop() {
    for use in value.uses {
      let user = use.instruction
      liverange.insert(user)
      switch user {
      case is MarkUninitializedInst, is CopyValueInst, is MoveValueInst, is PartialApplyInst, is BeginBorrowInst:
        worklist.pushIfNotVisited(user as! SingleValueInstruction)
      case is DestroyValueInst, is DeallocBoxInst:
        destroys.push(user)
      case let apply as FullApplySite:
        if apply.convention(of: use) == .directOwned {
          destroys.push(user)
        }
      default:
        break
      }
    }
  }
  return destroys.filter { !liverange.contains($0) }
}

/// Hoists `mark_unresolved_non_copyable_value` instructions from inside the def-use chain of `stackAddress`
/// right after the `stackAddress`.
/// ```
///    %1 = alloc_stack $T                                %1 = alloc_stack $T
///    %2 = begin_access [read] %1                  -->   %2 = mark_unresolved_non_copyable_value %1
///    %3 = mark_unresolved_non_copyable_value %2         %3 = begin_access [read] %2
/// ```
private func hoistMarkUnresolvedInsts(stackAddress: Value,
                                      checkKind: MarkUnresolvedNonCopyableValueInst.CheckKind,
                                      _ context: FunctionPassContext
) {
  var worklist = ValueWorklist(context)
  defer { worklist.deinitialize() }
  worklist.pushIfNotVisited(stackAddress)
  var foundMarkUninit = false
  while let addr = worklist.pop() {
    for use in addr.uses {
      switch use.instruction {
      case is BeginAccessInst, is MarkUninitializedInst:
        worklist.pushIfNotVisited(use.instruction as! SingleValueInstruction)
      case let mu as MarkUnresolvedNonCopyableValueInst:
        mu.replace(with: mu.operand.value, context)
        foundMarkUninit = true
      default:
        break
      }
    }
  }
  guard foundMarkUninit else {
    return
  }
  let builder: Builder
  if let inst = stackAddress as? SingleValueInstruction {
    builder = Builder(after: inst, context)
  } else {
    builder = Builder(atBeginOf: stackAddress.parentBlock, context)
  }
  let mu = builder.createMarkUnresolvedNonCopyableValue(value: stackAddress, checkKind: checkKind,  isStrict: false)
  stackAddress.uses.ignore(user: mu).ignoreDebugUses.ignore(usersOfType: DeallocStackInst.self)
    .replaceAll(with: mu, context)
}

private func makeAccessesStatic(of address: Value, _ context: FunctionPassContext) {
  for beginAccess in address.uses.users(ofType: BeginAccessInst.self) {
    if beginAccess.enforcement == .dynamic {
      beginAccess.set(enforcement: .static, context: context)
    }
  }
}

private extension ApplySite {
  func getSpecializableCallee() -> Function? {
    if let callee = referencedFunction,
       callee.isDefinition,
       callee.canBeInlinedIntoCaller(withSerializedKind: parentFunction.serializedKind)
    {
      // Always specialize the callee, regardless of the optimization mode or inlining strategy
      // (`shouldOptimize`, `inlineStrategy`).
      //
      // This is extra work if the callee will be inlined later anyway. We do it to signify to
      // downstream diagnostics (DiagnoseStaticExclusivity) that the argument was already assumed
      // to be non-escaping: the specialized function takes the captured address as
      // `@inout_aliasable`.
      //
      // This must not depend on optimization options. SIL in the diagnostic pipeline cannot
      // deviate based on -O options, otherwise diagnostics would differ between -Onone and -O.
      return callee
    }
    return nil
  }
}

private extension Instruction {
  var isDeadEndDestroy: Bool {
    switch self {
    case let destroy as DestroyValueInst:
      return destroy.isDeadEnd
    case let dealloc as DeallocBoxInst:
      return dealloc.isDeadEnd
    default:
      return false
    }
  }
}
