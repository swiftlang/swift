//===--- OptUtils.swift - Utilities for optimizations ---------------------===//
//
// This source file is part of the Swift.org open source project
//
// Copyright (c) 2014 - 2021 Apple Inc. and the Swift project authors
// Licensed under Apache License v2.0 with Runtime Library Exception
//
// See https://swift.org/LICENSE.txt for license information
// See https://swift.org/CONTRIBUTORS.txt for the list of Swift project authors
//
//===----------------------------------------------------------------------===//

import AST
import SIL
import OptimizerBridging

extension Value {
  /// Infers a user-facing name for this value, such as `x` or `x.y`, along with the value that introduces the named
  /// variable. See `VariableNameInferrer` in C++.
  var inferredNameAndRoot: (name: String, root: Value)? {
    let inferred = VariableNameInferrer_inferNameAndRoot(bridged)
    guard let root = inferred.root.value else {
      return nil
    }
    return (StringRef(bridged: inferred.name).string, root)
  }
}

// Default to SIL.Type within the Optimizer module.
typealias Type = SIL.`Type`

extension Value {
  var lookThroughBorrow: Value {
    if let beginBorrow = self as? BeginBorrowInst {
      return beginBorrow.borrowedValue.lookThroughBorrow
    }
    return self
  }

  var lookThroughCopy: Value {
    if let copy = self as? CopyValueInst {
      return copy.fromValue.lookThroughCopy
    }
    return self
  }

  var lookThoughOwnershipInstructions: Value {
    switch self {
    case let beginBorrow as BeginBorrowInst:
      return beginBorrow.borrowedValue.lookThoughOwnershipInstructions
    case let copy as CopyValueInst:
      return copy.fromValue.lookThoughOwnershipInstructions
    case let move as MoveValueInst:
      return move.fromValue.lookThoughOwnershipInstructions
    default:
      return self
    }
  }

  var lookThroughIndexScalarCast: Value {
    if let castBuiltin = self as? BuiltinInst {
      switch castBuiltin.id {
      case .TruncOrBitCast, .SExtOrBitCast:
        return castBuiltin.arguments[0]
      default:
        return self
      }
    }
    return self
  }

  func isInLexicalLiverange(_ context: some Context) -> Bool {
    var worklist = ValueWorklist(context)
    defer { worklist.deinitialize() }

    worklist.pushIfNotVisited(self)
    while let v = worklist.pop() {
      if v.ownership == .none {
        continue
      }
      if v.isLexical {
        return true
      }
      switch v {
      case let fw as ForwardingInstruction:
        worklist.pushIfNotVisited(contentsOf: fw.definedOperands.values)
      case let ot as OwnershipTransitionInstruction where !(ot is CopyingInstruction):
        worklist.pushIfNotVisited(ot.operand.value)
      case let bf as BorrowedFromInst:
        worklist.pushIfNotVisited(bf.borrowedValue)
      case let arg as Argument:
        if let phi = Phi(arg) {
          worklist.pushIfNotVisited(contentsOf: phi.incomingValues)
        } else if let termResult = TerminatorResult(arg),
               let fw = termResult.terminator as? ForwardingInstruction
        {
          worklist.pushIfNotVisited(contentsOf: fw.definedOperands.values)
        }
      default:
        continue
      }
    }
    return false
  }

  /// Walks over all fields of an aggregate and checks if a reference count
  /// operation for this value is required. This differs from a simple `Type.isTrivial`
  /// check, because it treats a value_to_bridge_object instruction as "trivial".
  /// It can also handle non-trivial enums with trivial cases.
  func isTrivial(_ context: some Context) -> Bool {
    var worklist = ValueWorklist(context)
    defer { worklist.deinitialize() }

    worklist.pushIfNotVisited(self)
    while let v = worklist.pop() {
      if v.type.isTrivial(in: parentFunction) {
        continue
      }
      if v.type.isValueTypeWithDeinit {
        return false
      }
      switch v {
      case is ValueToBridgeObjectInst:
        break
      case let si as StructInst:
        worklist.pushIfNotVisited(contentsOf: si.operands.values)
      case let ti as TupleInst:
        worklist.pushIfNotVisited(contentsOf: ti.operands.values)
      case let en as EnumInst:
        if let payload = en.payload {
          worklist.pushIfNotVisited(payload)
        }
      default:
        return false
      }
    }
    return true
  }

  /// Project out a sub-field of this value according to `path`.
  /// If this is an "owned" value the result is an "owned" value which forwards the original value.
  /// This only works if _all_ non-trivial fields are projected. Otherwise some non-trivial results of
  /// `destructure_struct` or `destructure_tuple` will be leaked.
  func createProjection(path: SmallProjectionPath, builder: Builder) -> Value {
    let (kind, index, subPath) = path.pop()
    let result: Value
    switch kind {
    case .root:
      return self
    case .structField:
      if ownership == .owned {
        result = builder.createDestructureStruct(struct: self).results[index]
      } else {
        result = builder.createStructExtract(struct: self, fieldIndex: index)
      }
    case .tupleField:
      if ownership == .owned {
        result = builder.createDestructureTuple(tuple: self).results[index]
      } else {
        result = builder.createTupleExtract(tuple: self, elementIndex: index)
      }
    default:
      fatalError("path is not materializable")
    }
    return result.createProjection(path: subPath, builder: builder)
  }

  func createAddressProjection(path: SmallProjectionPath, builder: Builder) -> Value {
    let (kind, index, subPath) = path.pop()
    switch kind {
    case .root:
      return self
    case .structField:
      let structExtract = builder.createStructElementAddr(structAddress: self, fieldIndex: index)
      return structExtract.createAddressProjection(path: subPath, builder: builder)
    case .tupleField:
      let tupleExtract = builder.createTupleElementAddr(tupleAddress: self, elementIndex: index)
      return tupleExtract.createAddressProjection(path: subPath, builder: builder)
    default:
      fatalError("path is not materializable")
    }
  }

  /// Projects into `self` along `path`, replacing the sub-value found there with `replacement`.
  ///
  /// Returns a tuple of:
  /// - `oldProjected`: the original value at `path` (forwarded out of `self` via destructuring)
  /// - `updated`: a reconstructed aggregate equal to `self` but with the field at `path`
  ///   replaced by `replacement`
  ///
  /// Each aggregate along the path is split with `destructure_struct`/`destructure_tuple` and
  /// then rebuilt with `struct`/`tuple`, so `self` must be an owned value. Structs that have a
  /// value-type destructor are wrapped in a `drop_deinit` before destructuring. The path must
  /// be materializable (only `.structField` and `.tupleField` components are supported).
  func createProjectionAndReplace(with replacement: Value,
                                  path: SmallProjectionPath, builder: Builder
  ) -> (oldProjected: Value, updated: Value) {
    let (kind, index, subPath) = path.pop()
    switch kind {
    case .root:
      assert(type == replacement.type, "wrong type when replacing a projected value")
      return (oldProjected: self, updated: replacement)
    case .structField:
      let v: Value
      if (type.nominal as! StructDecl).valueTypeDestructor != nil {
        v = builder.createDropDeinit(of: self)
      } else {
        v = self
      }
      let ds = builder.createDestructureStruct(struct: v)
      var elements = Array(ds.results)
      let (oldSubValue, updatedSubValue) = elements[index].createProjectionAndReplace(with: replacement,
                                                                                      path: subPath,
                                                                                      builder: builder)
      elements[index] = updatedSubValue
      let updatedStruct = builder.createStruct(type: type, elements: elements)
      return (oldProjected: oldSubValue, updated: updatedStruct)
    case .tupleField:
      let ds = builder.createDestructureTuple(tuple: self)
      var elements = Array(ds.results)
      let (oldSubValue, updatedSubValue) = elements[index].createProjectionAndReplace(with: replacement,
                                                                                      path: subPath,
                                                                                      builder: builder)
      elements[index] = updatedSubValue
      let updatedTuple = builder.createTuple(type: type, elements: elements)
      return (oldProjected: oldSubValue, updated: updatedTuple)
    default:
      fatalError("path is not materializable")
    }
  }

  func createProjectionAndCopy(path: SmallProjectionPath, builder: Builder) -> Value {
    if path.isEmpty {
      return self.copyIfNotTrivial(builder)
    }
    if self.ownership == .owned {
      let borrow = builder.createBeginBorrow(of: self)
      let projectedValue = borrow.createProjection(path: path, builder: builder)
      let result = projectedValue.copyIfNotTrivial(builder)
      builder.createEndBorrow(of: borrow)
      return result
    }
    let projectedValue = self.createProjection(path: path, builder: builder)
    return projectedValue.copyIfNotTrivial(builder)
  }

  func copyIfNotTrivial(_ builder: Builder) -> Value {
    if type.isTrivial(in: parentFunction) {
      return self
    }
    return builder.createCopyValue(operand: self)
  }

  /// True if this value is a valid in a static initializer, including all its operands.
  func isValidGlobalInitValue(_ context: some Context) -> Bool {
    guard let svi = self as? SingleValueInstruction else {
      return false
    }
    if let beginAccess = svi as? BeginAccessInst {
      return beginAccess.address.isValidGlobalInitValue(context)
    }
    if !svi.isValidInStaticInitializerOfGlobal(context) {
      return false
    }
    for op in svi.operands {
      if !op.value.isValidGlobalInitValue(context) {
        return false
      }
    }
    return true
  }

  /// Performs a simple dominance check without using the dominator tree.
  /// Returns true if `instruction` is in the same block as this value, but "after" this value,
  /// or if this value is a function argument.
  func triviallyDominates(_ instruction: Instruction) -> Bool {
    switch self {
    case is FunctionArgument:
      return true
    case let arg as Argument:
      return arg.parentBlock == instruction.parentBlock
    case let svi as SingleValueInstruction where svi.parentBlock == instruction.parentBlock:
      return svi.dominatesInBlock(instruction)
    case let mvi as MultipleValueInstructionResult where mvi.parentBlock == instruction.parentBlock:
      return mvi.parentInstruction.dominatesInBlock(instruction)
    default:
      return false
    }
  }
}

extension FullApplySite {
  func isSemanticCall(_ name: StaticString, withArgumentCount: Int) -> Bool {
    if arguments.count == withArgumentCount,
       let callee = referencedFunction,
       callee.hasSemanticsAttribute(name)
    {
      return true
    }
    return false
  }
}

extension ApplySite {
  /// Replaces this apply with an apply of `callee`, taking all other properties from the original apply.
  /// Returns the new apply.
  @discardableResult
  func replace(withCallTo callee: Function, arguments newArguments: [Value],
               _ context: some MutatingContext) -> ApplySite {
    let calleeRef = Builder(before: self, context).createFunctionRef(callee)
    return replace(withCallee: calleeRef, arguments: newArguments, context)
  }

  /// Replaces this apply with an apply of the function value `calleeRef`, taking all other properties
  /// from the original apply. Returns the new apply.
  @discardableResult
  func replace(withCallee calleeRef: Value, arguments newArguments: [Value],
               _ context: some MutatingContext) -> ApplySite {
    let builder = Builder(before: self, context)

    // Preserve any per-argument SILLocations stored on the original apply.
    // The bridged Builder factories silently drop the locations when the
    // count doesn't match the rewritten argument list (e.g., callee shape
    // change); see SILBridgingImpl.h:getBridgedArgLocsFrom for the
    // count-match guard.
    switch self {
    case let applyInst as ApplyInst:
      // The new callee can have an error result although the original one has none, for example
      // the operand of a `thin_to_thick_function` which converts a throwing function to a
      // non-throwing one. An `apply` can only call such a function if it's non-throwing.
      let calleeHasErrorResult =
        FunctionConvention(for: calleeRef.type.canonicalType, in: parentFunction).errorResult != nil
      let newApply = builder.createApply(function: calleeRef,
                                         applyInst.substitutionMap,
                                         arguments: newArguments,
                                         isNonThrowing: applyInst.isNonThrowing || calleeHasErrorResult,
                                         isNonAsync: applyInst.isNonAsync,
                                         specializationInfo: applyInst.specializationInfo,
                                         argumentLocationsFrom: self)
      applyInst.replace(with: newApply, context)
      return newApply

    case let partialAp as PartialApplyInst:
      let newApply = builder.createPartialApply(function: calleeRef,
                                                substitutionMap: partialAp.substitutionMap,
                                                capturedArguments: newArguments,
                                                calleeConvention: partialAp.calleeConvention,
                                                hasUnknownResultIsolation: partialAp.hasUnknownResultIsolation,
                                                isOnStack: partialAp.isOnStack,
                                                isNested:  partialAp.isNested,
                                                executionSemantics: partialAp.executionSemantics,
                                                argumentLocationsFrom: self)
      partialAp.replace(with: newApply, context)
      return newApply

    case let tryApply as TryApplyInst:
      let newApply = builder.createTryApply(function: calleeRef,
                                            tryApply.substitutionMap,
                                            arguments: newArguments,
                                            normalBlock: tryApply.normalBlock, errorBlock: tryApply.errorBlock,
                                            isNonAsync: tryApply.isNonAsync,
                                            specializationInfo: tryApply.specializationInfo,
                                            argumentLocationsFrom: self)
      context.erase(instruction: tryApply)
      return newApply

    case let beginApply as BeginApplyInst:
      let newApply = builder.createBeginApply(function: calleeRef,
                                              beginApply.substitutionMap,
                                              arguments: newArguments,
                                              isNonThrowing: beginApply.isNonThrowing,
                                              isNonAsync: beginApply.isNonAsync,
                                              argumentLocationsFrom: self)
      beginApply.replace(with: newApply, context)
      return newApply

    case let tryBeginApply as TryBeginApplyInst:
      let newApply = builder.createTryBeginApply(function: calleeRef,
                                                 tryBeginApply.substitutionMap,
                                                 arguments: newArguments,
                                                 normalBlock: tryBeginApply.normalBlock,
                                                 errorBlock: tryBeginApply.errorBlock,
                                                 argumentLocationsFrom: self)
      context.erase(instruction: tryBeginApply)
      return newApply

    default:
      fatalError("unknown apply")
    }
  }
}

extension Builder {
  static func insert(after inst: Instruction, _ context: some MutatingContext, insertFunc: (Builder) -> ()) {
    Builder.insert(after: inst, location: inst.location, context, insertFunc: insertFunc)
  }

  static func insert(after inst: Instruction, location: Location,
                     _ context: some MutatingContext, insertFunc: (Builder) -> ()) {
    if inst is TermInst {
      for succ in inst.parentBlock.successors {
        assert(succ.hasSinglePredecessor,
               "the terminator instruction must not have critical successors")
        let builder = Builder(before: succ.instructions.first!, location: location,
                              context)
        insertFunc(builder)
      }
    } else {
      let builder = Builder(after: inst, location: location, context)
      insertFunc(builder)
    }
  }

  static func insertCleanupAtFunctionExits(
    of function: Function,
    _ context: some MutatingContext,
    insert: (Builder) -> ()
  ) {
    for exitBlock in function.blocks where exitBlock.terminator.isFunctionExiting {
      let terminator = exitBlock.terminator
      let builder = Builder(before: terminator, location: terminator.location.asCleanup, context)
      insert(builder)
    }
  }

  func destroyCapturedArgs(for paiOnStack: PartialApplyInst) {
    precondition(paiOnStack.isOnStack, "Function must only be called for `partial_apply`s on stack!")
    self.bridged.destroyCapturedArgs(paiOnStack.bridged)
  }
}

extension Value {
  /// Return true if all elements occur on or after `instruction` in
  /// control flow order. If this returns true, then zero or more uses
  /// of `self` may be operands of `instruction` itself.
  ///
  /// This performs a backward CFG walk from `instruction` to `self`.
  func usesOccurOnOrAfter(instruction: Instruction, _ context: some Context)
  -> Bool {
    var users = InstructionSet(context)
    defer { users.deinitialize() }
    users.insert(contentsOf: self.users)

    var worklist = InstructionWorklist(context)
    defer { worklist.deinitialize() }

    let pushPreds = { (block: BasicBlock) in
      block.predecessors.lazy.map({ pred in pred.terminator }).forEach {
        worklist.pushIfNotVisited($0)
      }
    }
    if let prev = instruction.previous {
      worklist.pushIfNotVisited(prev)
    } else {
      pushPreds(instruction.parentBlock)
    }
    let definingInst = self.definingInstruction
    while let lastInst = worklist.pop() {
      for inst in ReverseInstructionList(first: lastInst) {
        if users.contains(inst) {
          return false
        }
        if inst == definingInst {
          break
        }
      }
      if lastInst.parentBlock != self.parentBlock {
        pushPreds(lastInst.parentBlock)
      }
    }
    return true
  }
}

extension Value {
  /// Makes this new owned value available to be used in the block `destBlock`.
  ///
  /// Inserts required `copy_value` and `destroy_value` operations in case the `destBlock`
  /// is in a different control region than this value. For example, if `destBlock` is
  /// in a loop while this value is not in that loop, the value has to be copied for
  /// each loop iteration.
  func makeAvailable(in destBlock: BasicBlock, _ context: some MutatingContext) -> Value {
    assert(uses.isEmpty)
    assert(ownership == .owned)

    let beginBlock = parentBlock
    var useToDefRange = BasicBlockRange(begin: beginBlock, context)
    defer { useToDefRange.deinitialize() }

    useToDefRange.insert(destBlock)

    // The value needs to be destroyed at every exit of the liverange.
    for exitBlock in useToDefRange.exits {
      let builder = Builder(before: exitBlock.instructions.first!, context)
      builder.createDestroyValue(operand: self)
    }
  
    if useToDefRange.contains(destBlock) {
      // The `destBlock` is within a loop, so we need to copy the value at each iteration.
      let builder = Builder(before: destBlock.instructions.first!, context)
      return builder.createCopyValue(operand: self)
    }
    return self
  }

  /// Copies this value at `insertionPoint` and makes the copy available to be used in `destBlock`.
  ///
  /// For details see `makeAvailable`.
  func copy(at insertionPoint: Instruction, andMakeAvailableIn destBlock: BasicBlock,
            _ context: some MutatingContext) -> Value {
    let builder = Builder(before: insertionPoint, context)
    let copiedValue = builder.createCopyValue(operand: self)
    return copiedValue.makeAvailable(in: destBlock, context)
  }

  /// Whether a use lets a pointer to this value escape, so that its liveness can't be derived from its uses.
  /// An escape nested within a borrow scope is bounded by that scope instead.
  var hasDirectPointerEscape: Bool {
    uses.contains { $0.ownership == .pointerEscape || $0.ownership == .forwardingUnowned }
  }
}

extension Instruction {
  func endsLifetime(of value: Value) -> Bool {
    return operands.contains { $0.value == value && $0.endsLifetime }
  }

  var isTriviallyDead: Bool {
    if results.contains(where: { !$0.uses.isEmpty }) {
      return false
    }
    return self.canBeRemovedIfNotUsed
  }

  var isTriviallyDeadIgnoringDebugUses: Bool {
    if results.contains(where: { !$0.uses.ignoreDebugUses.isEmpty }) {
      return false
    }
    return self.canBeRemovedIfNotUsed
  }

  private var canBeRemovedIfNotUsed: Bool {
    // TODO: it is horrible to hard-code exceptions here, but currently there is no Instruction API for this.
    switch self {
    case is TermInst, is MarkUninitializedInst, is DebugValueInst:
      return false
    case is BorrowedFromInst:
      // A dead borrowed-from can only be removed if the argument (= operand) is also removed.
      return false
    case let bi as BuiltinInst:
      if bi.id == .OnFastPath {
        return false
      }
    case is UncheckedEnumDataInst:
      // Don't remove UncheckedEnumDataInst in OSSA in case it is responsible
      // for consuming an enum value.
      return !parentFunction.hasOwnership
    case is ExtendLifetimeInst:
      // An extend_lifetime can only be removed if the operand is also removed.
      // If its operand is trivial, it will be removed by MandatorySimplification.
      return false
    case let dsi as DestructureStructInst:
      // A dead `destructure_struct` with an owned argument can appear for a non-copyable or
      // non-escapable struct which has only trivial elements. The instruction is not trivially
      // dead because it ends the lifetime of its operand.
      if dsi.struct.ownership == .owned {
        return false
      }
      return true
    default:
      break
    }
    return !mayReadOrWriteMemory && !hasUnspecifiedSideEffects
  }

  func isValidInStaticInitializerOfGlobal(_ context: some Context) -> Bool {
    // Rule out SILUndef and SILArgument.
    if operands.contains(where: { $0.value.definingInstruction == nil }) {
      return false
    }
    switch self {
    case let bi as BuiltinInst:
      switch bi.id {
      case .ZeroInitializer:
        return bi.arguments.count == 0
      case .PtrToInt:
        return bi.operands[0].value is StringLiteralInst
      case .IntToPtr:
        return bi.operands[0].value is IntegerLiteralInst
      case .StringObjectOr:
        // The first operand can be a string literal (i.e. a pointer), but the
        // second operand must be a constant. This enables creating a
        // a pointer+offset relocation.
        // Note that StringObjectOr requires the or'd bits in the first
        // operand to be 0, so the operation is equivalent to an addition.
        return bi.operands[1].value is IntegerLiteralInst
      case .ZExtOrBitCast:
        return true;
      case .USubOver:
        // Handle StringObjectOr(tuple_extract(usub_with_overflow(x, offset)), bits)
        // This pattern appears in UTF8 String literal construction.
        if let tei = bi.uses.singleUser(ofType: TupleExtractInst.self),
           tei.isResultOfOffsetSubtract {
          return true
        }
        return false
      case .OnFastPath:
        return true
      default:
        return false
      }
    case let tei as TupleExtractInst:
      // Handle StringObjectOr(tuple_extract(usub_with_overflow(x, offset)), bits)
      // This pattern appears in UTF8 String literal construction.
      if tei.isResultOfOffsetSubtract,
         let bi = tei.uses.singleUser(ofType: BuiltinInst.self),
         bi.id == .StringObjectOr {
        return true
      }
      return false
    case let sli as StringLiteralInst:
      switch sli.encoding {
      case .Bytes, .UTF8, .UTF8_OSLOG:
        return true
      case .ObjCSelector:
        // Objective-C selector string literals cannot be used in static
        // initializers.
        return false
      }
    case let gvi as GlobalValueInst:
      return context.canMakeStaticObjectReadOnly(objectType: gvi.type)
    case is StructInst,
         is TupleInst,
         is EnumInst,
         is IntegerLiteralInst,
         is FloatLiteralInst,
         is ObjectInst,
         is VectorInst,
         is UncheckedRefCastInst,
         is UpcastInst,
         is ValueToBridgeObjectInst,
         is ConvertFunctionInst,
         is ThinToThickFunctionInst,
         is AddressToPointerInst,
         is GlobalAddrInst,
         is FunctionRefInst:
      return true
    default:
      return false
    }
  }

  /// If this instruction uses a (single) existential archetype, i.e. it has a type-dependent operand,
  /// returns the concrete type if it is known.
  var concreteTypeOfDependentExistentialArchetype: CanonicalType? {
    // For simplicity only support a single type dependent operand, which is true in most of the cases anyway.
    if let openArchetypeOp = typeDependentOperands.singleElement,
       // Match the sequence
       //   %1 = metatype $T
       //   %2 = init_existential_metatype %1, any P.Type
       //   %3 = open_existential_metatype %2 to $@opened(...)
       //   this_instruction_which_uses $@opened(...)  // type-defs: %3
       let oemt = openArchetypeOp.value as? OpenExistentialMetatypeInst,
       let iemt = oemt.operand.value as? InitExistentialMetatypeInst,
       let mt = iemt.metatype as? MetatypeInst
    {
      return mt.type.canonicalType.instanceTypeOfMetatype
    }
    // TODO: also handle open_existential_addr and open_existential_ref.
    // Those cases are currently handled in SILCombine's `propagateConcreteTypeOfInitExistential`.
    // Eventually we want to replace the SILCombine implementation with this one.
    return nil
  }

  /// Returns true if a destroy of `type` must not be moved across this instruction.
  func isBarrierForDestroy(of type: Type, _ context: some Context) -> Bool {
    let instEffects = memoryEffects
    if instEffects == .noEffects || type.isTrivial(in: parentFunction) {
      return false
    }
    guard type.isMoveOnly else {
      // Non-trivial copyable types only have to consider deinit-barriers for classes.
      return isDeinitBarrier(context.calleeAnalysis)
    }

    // Check side-effects of non-copyable deinits.

    guard let nominal = type.nominal else {
      return true
    }

    guard type.mayHaveCustomDeinit(in: parentFunction) else {
      return false
    }

    if nominal.valueTypeDestructor != nil {
      guard let deinitFunc = context.lookupDeinit(ofNominal: nominal) else {
        return true
      }
      let destructorEffects = deinitFunc.getSideEffects().memory
      if instEffects.write || destructorEffects.write {
        return true
      }
    }

    switch nominal {
    case is StructDecl:
      guard let fields = type.getNominalFields(in: parentFunction) else {
        return true
      }
      return fields.contains { isBarrierForDestroy(of: $0, context) }
    case is EnumDecl:
      guard let enumCases = type.getEnumCases(in: parentFunction) else {
        return true
      }
      return enumCases.contains {
        if let payload = $0.payload {
          return isBarrierForDestroy(of: payload, context)
        }
        return false
      }
    default:
      return true
    }
  }

}

// Match the pattern:
// tuple_extract(usub_with_overflow(x, integer_literal, integer_literal 0), 0)
private extension TupleExtractInst {
  var isResultOfOffsetSubtract: Bool {
    if fieldIndex == 0,
       let bi = tuple as? BuiltinInst,
       bi.id == .USubOver,
       bi.operands[1].value is IntegerLiteralInst,
       let overflowLiteral = bi.operands[2].value as? IntegerLiteralInst,
       let overflowValue = overflowLiteral.value,
       overflowValue == 0
    {
      return true
    }
    return false
  }
}

extension StoreInst {
  func trySplit(_ context: FunctionPassContext) {
    let builder = Builder(after: self, context)
    let type = source.type
    if type.isStruct {
      let structDecl = type.nominal as! StructDecl
      if structDecl.hasUnreferenceableStorage {
        return
      }
      if parentFunction.hasOwnership && source.ownership != .none {
        let v: Value
        if structDecl.valueTypeDestructor != nil {
          if storeOwnership == .assign {
            // We must not drop the original (implicit) destroy of the `store [assign]`.
            // Therefore replace the `store [assign]` with a `destroy_addr` - `store [init]` pair
            // and then split the `store [init]`.
            builder.createDestroyAddr(address: destination)
            let initStore = builder.createStore(source: source, destination: destination, ownership: .initialize)
            context.erase(instruction: self)
            initStore.trySplit(context)
            return
          }
          v = builder.createDropDeinit(of: source)
        } else {
          v = source
        }
        let destructure = builder.createDestructureStruct(struct: v)
        for (fieldIdx, fieldValue) in destructure.results.enumerated() {
          let destFieldAddr = builder.createStructElementAddr(structAddress: destination, fieldIndex: fieldIdx)
          builder.createStore(source: fieldValue, destination: destFieldAddr, ownership: splitOwnership(for: fieldValue))
        }
      } else {
        guard let fields = type.getNominalFields(in: parentFunction) else {
          return
        }
        for idx in 0..<fields.count {
          let srcField = builder.createStructExtract(struct: source, fieldIndex: idx)
          let fieldAddr = builder.createStructElementAddr(structAddress: destination, fieldIndex: idx)
          builder.createStore(source: srcField, destination: fieldAddr, ownership: splitOwnership(for: srcField))
        }
      }
    } else if type.isTuple {
      if parentFunction.hasOwnership && source.ownership != .none {
        let destructure = builder.createDestructureTuple(tuple: source)
        for (elementIdx, elementValue) in destructure.results.enumerated() {
          let elementAddr = builder.createTupleElementAddr(tupleAddress: destination, elementIndex: elementIdx)
          builder.createStore(source: elementValue, destination: elementAddr, ownership: splitOwnership(for: elementValue))
        }
      } else {
        for idx in 0..<type.tupleElements.count {
          let srcField = builder.createTupleExtract(tuple: source, elementIndex: idx)
          let destFieldAddr = builder.createTupleElementAddr(tupleAddress: destination, elementIndex: idx)
          builder.createStore(source: srcField, destination: destFieldAddr, ownership: splitOwnership(for: srcField))
        }
      }
    } else {
      return
    }
    context.erase(instruction: self)
  }

  /// Splits the store along `projectionPath` and returns the store of the projected element.
  ///
  /// For an `.enumCase` component of a `store [assign]` the memory must contain a value of that enum case
  /// and projecting the payload address must not be destructive.
  ///
  /// If `useConstructureOperands` is true and the stored value is a `struct` or `tuple` instruction,
  /// its operands are stored directly instead of destructuring the aggregate. In this case the `struct`
  /// or `tuple` instruction may be deleted.
  func split(alongPath projectionPath: SmallProjectionPath, useConstructureOperands: Bool = false,
             _ context: FunctionPassContext
  ) -> StoreInst {
    let (fieldKind, index, subPath) = projectionPath.pop()
    var projectedStore: StoreInst? = nil
    let constructedElements = useConstructureOperands ? self.constructedElements : nil

    switch fieldKind {
    case .root:
      return self
    case .structField:
      assert(!(source.type.nominal as! StructDecl).hasUnreferenceableStorage)
      let builder = Builder(before: self, context)
      let fieldValues: [Value]
      if let elements = constructedElements {
        fieldValues = elements
      } else {
        let v = if source.ownership != .none,
                   (source.type.nominal as! StructDecl).valueTypeDestructor != nil
        {
          builder.createDropDeinit(of: source)
        } else {
          source
        }
        fieldValues = Array(builder.createDestructureStruct(struct: v).results)
      }
      for (fieldIdx, fieldValue) in fieldValues.enumerated() {
        let destFieldAddr = builder.createStructElementAddr(structAddress: destination, fieldIndex: fieldIdx)
        let ownership = splitOwnership(for: fieldValue)
        let s = builder.createStore(source: fieldValue, destination: destFieldAddr, ownership: ownership)
        if fieldIdx == index {
          projectedStore = s
        }
      }
    case .tupleField:
      let builder = Builder(before: self, context)
      let elementValues = constructedElements ?? Array(builder.createDestructureTuple(tuple: source).results)
      for (elementIdx, elementValue) in elementValues.enumerated() {
        let elementAddr = builder.createTupleElementAddr(tupleAddress: destination, elementIndex: elementIdx)
        let ownership = splitOwnership(for: elementValue)
        let s = builder.createStore(source: elementValue, destination: elementAddr, ownership: ownership)
        if elementIdx == index {
          projectedStore = s
        }
      }
    case .enumCase:
      let builder = Builder(before: self, context)
      let ty = source.type.getEnumCasePayload(of: index, in: parentFunction)!
      let payload = builder.createUncheckedEnumData(enum: source, caseIndex: index, resultType: ty)
      let payloadAddr: Value
      if storeOwnership == .assign {
        // The memory must already contain a value of that enum case.
        assert(!(source.type.nominal as! EnumDecl).gettingPayloadAddressIsDestructive(in: parentFunction))
        payloadAddr = builder.createUncheckedInPlaceEnumDataAddr(enumAddress: destination, caseIndex: index)
      } else {
        payloadAddr = builder.createInitEnumDataAddr(enumAddress: destination, caseIndex: index, type: ty.addressType)
      }
      let ownership = splitOwnership(for: payload)
      projectedStore = builder.createStore(source: payload, destination: payloadAddr, ownership: ownership)
      builder.createInjectEnumAddr(enumAddress: destination, caseIndex: index)
    default:
      fatalError("unsupported projection")
    }
    let constructure = source as? SingleValueInstruction
    context.erase(instruction: self)
    if let constructure, constructedElements != nil, constructure.uses.ignoreDebugUses.isEmpty {
      context.erase(instruction: constructure)
    }
    guard let projectedStore else {
      fatalError("wrong projection path")
    }
    return projectedStore.split(alongPath: subPath, useConstructureOperands: useConstructureOperands, context)
  }

  /// If the stored value is a `struct` or `tuple` instruction, returns its operands, so that the elements
  /// can be stored directly instead of destructuring the aggregate. Destructuring a just constructed
  /// aggregate would hide the original element values from other optimizations, like the reference
  /// root of a `ref_element_addr`.
  private var constructedElements: [Value]? {
    guard let constructure = source as? SingleValueInstruction,
          constructure is StructInst || constructure is TupleInst
    else {
      return nil
    }
    if source.ownership == .owned {
      // The aggregate is consumed by this store. Its operands can only be moved to the new stores if
      // there are no other uses.
      guard constructure.uses.ignoreDebugUses.singleUse?.instruction == self,
            (source.type.nominal as? StructDecl)?.valueTypeDestructor == nil
      else {
        return nil
      }
    }
    return Array(constructure.operands.values)
  }

  private func splitOwnership(for fieldValue: Value) -> StoreOwnership {
    switch self.storeOwnership {
    case .trivial, .unqualified:
      return self.storeOwnership
    case .assign, .initialize:
      return fieldValue.type.isTrivial(in: parentFunction) ? .trivial : self.storeOwnership
    }
  }
}

extension LoadInst {
  @discardableResult
  func trySplit(_ context: FunctionPassContext) -> Bool {
    if type.isStruct {
      guard !(type.nominal as! StructDecl).hasUnreferenceableStorage,
            let fields = type.getNominalFields(in: parentFunction) else {
        return false
      }
      
      _ = splitStruct(fields: fields, context)
      
      return true
    } else if type.isTuple {
      _ = splitTuple(context)
      
      return true
    } else {
      return false
    }
  }

  private func splitOwnership(for fieldValue: Value) -> LoadOwnership {
    switch self.loadOwnership {
    case .trivial, .unqualified:
      return self.loadOwnership
    case .copy, .take:
      return fieldValue.type.isTrivial(in: parentFunction) ? .trivial : self.loadOwnership
    }
  }
  
  /// Splits the load along `projectionPath` and returns the load of the projected element.
  ///
  /// For an `.enumCase` component the payload is projected with an `unchecked_inplace_enum_data_addr`.
  /// Therefore this is only supported for enums where projecting the payload address is not destructive.
  /// Also, the loaded value must be of that enum case.
  func split(alongPath projectionPath: SmallProjectionPath, _ context: FunctionPassContext) -> LoadInst {
    let (fieldKind, index, pathRemainder) = projectionPath.pop()
    
    switch fieldKind {
    case .root:
      return self
    case .structField where type.isStruct:
      assert(!(type.nominal as! StructDecl).hasUnreferenceableStorage)
      let fields = type.getNominalFields(in: parentFunction)!

      let elements = splitStruct(fields: fields, context)
      return elements[index].split(alongPath: pathRemainder, context)
    case .tupleField where type.isTuple:
      let elements = splitTuple(context)
      return elements[index].split(alongPath: pathRemainder, context)
    case .enumCase where type.isEnum:
      assert(!(type.nominal as! EnumDecl).gettingPayloadAddressIsDestructive(in: parentFunction))
      let builder = Builder(before: self, context)
      let payloadAddr = builder.createUncheckedInPlaceEnumDataAddr(enumAddress: address, caseIndex: index)
      let payload = builder.createLoad(fromAddress: payloadAddr, ownership: self.splitOwnership(for: payloadAddr))
      let newEnum = builder.createEnum(caseIndex: index, payload: payload, enumType: self.type)
      self.replace(with: newEnum, context)
      return payload.split(alongPath: pathRemainder, context)
    default:
      fatalError("unsupported projection")
    }
  }
  
  private func splitStruct(fields: NominalFieldsArray, _ context: FunctionPassContext) -> [LoadInst] {
    var elements = [LoadInst]()
    let builder = Builder(before: self, context)
    
    for idx in 0..<fields.count {
      let fieldAddr = builder.createStructElementAddr(structAddress: address, fieldIndex: idx)
      let splitLoad = builder.createLoad(fromAddress: fieldAddr, ownership: self.splitOwnership(for: fieldAddr))
      elements.append(splitLoad)
    }
    let newStruct = builder.createStruct(type: self.type, elements: elements)
    self.replace(with: newStruct, context)
    
    return elements
  }
  
  private func splitTuple(_ context: FunctionPassContext) -> [LoadInst] {
    var elements = [LoadInst]()
    let builder = Builder(before: self, context)
    
    for idx in 0..<type.tupleElements.count {
      let fieldAddr = builder.createTupleElementAddr(tupleAddress: address, elementIndex: idx)
      let splitLoad = builder.createLoad(fromAddress: fieldAddr, ownership: self.splitOwnership(for: fieldAddr))
      elements.append(splitLoad)
    }
    let newTuple = builder.createTuple(type: self.type, elements: elements)
    self.replace(with: newTuple, context)
    
    return elements
  }
}

extension FunctionPassContext {
  /// Returns true if any blocks were removed.
  func removeDeadBlocks(in function: Function) -> Bool {
    var reachableBlocks = ReachableBlocks(function: function, self)
    defer { reachableBlocks.deinitialize() }

    var blocksRemoved = false
    for block in function.blocks {
      if !reachableBlocks.isReachable(block: block) {
        block.dropAllReferences(self)
        erase(block: block)
        blocksRemoved = true
      }
    }
    return blocksRemoved
  }

  func removeTriviallyDeadInstructionsPreservingDebugInfo(in function: Function) {
    for inst in function.reversedInstructions {
      if inst.isTriviallyDead {
        erase(instruction: inst)
      }
    }
  }

  func removeTriviallyDeadInstructionsIgnoringDebugUses(in function: Function) {
    for inst in function.reversedInstructions {
      if inst.isTriviallyDeadIgnoringDebugUses {
        erase(instruction: inst)
      }
    }
  }
}

extension MutatingContext {
  /// Splits the block before `inst` into a diamond that branches on `condition`:
  /// ```
  ///   start:      cond_br condition, trueBlock, falseBlock
  ///   trueBlock:  br cont
  ///   falseBlock: br cont
  ///   cont:       <inst> ...
  /// ```
  /// Returns the branch ending each side, before which that side's code is inserted.
  func splitIntoDiamond(before inst: Instruction, on condition: Value) -> (ifTrue: BranchInst, ifFalse: BranchInst) {
    let start = inst.parentBlock
    let cont = splitBlock(before: inst)
    let trueBlock = createBlock(after: start)
    let falseBlock = createBlock(after: trueBlock)
    let ifTrue = Builder(atEndOf: trueBlock, location: inst.location, self).createBranch(to: cont)
    let ifFalse = Builder(atEndOf: falseBlock, location: inst.location, self).createBranch(to: cont)
    Builder(atEndOf: start, location: inst.location, self)
      .createCondBranch(condition: condition, trueBlock: trueBlock, falseBlock: falseBlock)
    return (ifTrue, ifFalse)
  }
}

extension BasicBlock {
  func dropAllReferences(_ context: FunctionPassContext) {
    for arg in arguments {
      arg.uses.replaceAll(with: Undef.get(type: arg.type, context), context)
    }
    for inst in instructions.reversed() {
      for result in inst.results {
        result.uses.replaceAll(with: Undef.get(type: result.type, context), context)
      }
      context.erase(instruction: inst)
    }
  }
}

extension SimplifyContext {

  /// Replaces a pair of redundant instructions, like
  /// ```
  ///   %first = enum $E, #E.CaseA!enumelt, %replacement
  ///   %second = unchecked_enum_data %first : $E, #E.CaseA!enumelt
  /// ```
  /// Replaces `%second` with `%replacement` and deletes the instructions if possible - or required.
  /// The operation is not done if it would require to insert a copy due to keep ownership correct.
  func tryReplaceRedundantInstructionPair(first: SingleValueInstruction, second: SingleValueInstruction,
                                          with replacement: Value) {
    let singleUse = preserveDebugInfo ? first.uses.singleUse : first.uses.ignoreDebugUses.singleUse
    let canEraseFirst = singleUse?.instruction == second

    if !canEraseFirst && first.parentFunction.hasOwnership {
      if replacement.ownership == .owned {
        // We cannot add more uses to `replacement` without inserting a copy.
        return
      }
      if first.ownership == .owned {
        // We have to insert a compensating destroy because we are deleting the second instruction but
        // not the first one. This can happen if the first instruction is an `enum` which constructs a
        // non-trivial enum from a trivial payload.
        let builder = Builder(before: second, self)
        builder.createDestroyValue(operand: first)
      }
    }

    second.replace(with: replacement, self)

    if canEraseFirst {
      erase(instruction: first)
    }
  }
}

extension ProjectedValue {
  /// Returns true if the address can alias with `rhs`.
  ///
  /// Example:
  ///   %1 = struct_element_addr %s, #field1
  ///   %2 = struct_element_addr %s, #field2
  ///
  /// `%s`.canAddressAlias(with: `%1`) -> true
  /// `%s`.canAddressAlias(with: `%2`) -> true
  /// `%1`.canAddressAlias(with: `%2`) -> false
  ///
  func canAddressAlias(with rhs: ProjectedValue, complexityBudget: Int = Int.max, _ context: some Context) -> Bool {
    // self -> rhs will succeed (= return false) if self is a non-escaping "local" object,
    // but not necessarily rhs.
    if !isEscaping(using: EscapesToValueVisitor(target: rhs), complexityBudget: complexityBudget, context) {
      return false
    }
    // The other way round: rhs -> self will succeed if rhs is a non-escaping "local" object,
    // but not necessarily self.
    if !rhs.isEscaping(using: EscapesToValueVisitor(target: self), complexityBudget: complexityBudget, context) {
      return false
    }
    return true
  }
}

private struct EscapesToValueVisitor : EscapeVisitor {
  let target: ProjectedValue

  mutating func visitUse(operand: Operand, path: EscapePath) -> UseResult {
    if operand.value == target.value && path.projectionPath.mayOverlap(with: target.path) {
      return .abort
    }
    if operand.instruction.isReturnInstruction {
      // Anything which is returned cannot escape to an instruction inside the function.
      return .ignore
    }
    return .continueWalk
  }

  var followTrivialTypes: Bool { true }
  var followLoads: Bool { false }
}

extension Function {
  /// Analyzes the global initializer function and returns global it initializes (from `alloc_global` instruction).
  var initializedGlobal: GlobalVariable? {
    guard isGlobalInitOnceFunction,
          let firstBlock = blocks.first
    else {
      return nil
    }
    for inst in firstBlock.instructions {
      if let allocGlobal = inst as? AllocGlobalInst {
        return allocGlobal.global
      }
    }
    return nil
  }

  /// True if this function has a dynamic-self metadata argument and any instruction is type dependent on it.
  var mayBindDynamicSelf: Bool {
    guard let dynamicSelf = self.dynamicSelfMetadata else {
      return false
    }
    return dynamicSelf.uses.contains { $0.isTypeDependent }
  }

  /// The blocks whose terminator exits the function. The CFG must not change while iterating.
  /// NOTE: This scans the entire function!
  var exitingBlocks: LazyFilterSequence<BasicBlockList> {
    return blocks.lazy.filter { $0.terminator.isFunctionExiting }
  }
}

extension FullApplySite {
  var inliningCanInvalidateStackNesting: Bool {
    guard let calleeFunction = referencedFunction else {
      return false
    }

    // In OSSA `partial_apply [on_stack]`s are represented as owned values rather than stack locations.
    // It is possible for their destroys to violate stack discipline.
    // When inlining into non-OSSA, those destroys are lowered to dealloc_stacks.
    // This can result in invalid stack nesting.
    if calleeFunction.hasOwnership && !parentFunction.hasOwnership {
      return true
    }
    // Inlining of coroutines can result in improperly nested stack allocations.
    if self is BeginApplyInst {
      return true
    }
    return false
  }
}

extension BeginApplyInst {
  var canInline: Bool { BeginApply_canInline(bridged) }
}

extension GlobalVariable {
  /// Removes all `begin_access` and `end_access` instructions from the initializer.
  ///
  /// Access instructions are not allowed in the initializer, because the initializer must not contain
  /// instructions with side effects (initializer instructions are not executed).
  /// Exclusivity checking does not make sense in the initializer.
  ///
  /// The initializer functions of globals, which reference other globals by address, contain access
  /// instructions. After the initializing code is copied to the global's initializer, those access
  /// instructions must be stripped.
  func stripAccessInstructionFromInitializer(_ context: FunctionPassContext) {
    guard let initInsts = staticInitializerInstructions else {
      return
    }
    for initInst in initInsts {
      switch initInst {
      case let beginAccess as BeginAccessInst:
        beginAccess.replace(with: beginAccess.address, context)
      case let endAccess as EndAccessInst:
        context.erase(instruction: endAccess)
      default:
        break
      }
    }
  }
}

extension InstructionRange {
  /// Adds the instruction range of a borrow-scope by transitively visiting all (potential) re-borrows.
  mutating func insert(borrowScopeOf borrow: BeginBorrowInstruction, _ context: some Context) {
    var worklist = ValueWorklist(context)
    defer { worklist.deinitialize() }

    worklist.pushIfNotVisited(borrow)
    while let value = worklist.pop() {
      for use in value.uses {
        switch use.instruction {
        case let endBorrow as EndBorrowInst:
          self.insert(endBorrow)
        case let branch as BranchInst:
          worklist.pushIfNotVisited(branch.getArgument(for: use).lookThroughBorrowedFromUser)
        default:
          break
        }
      }
    }
  }
}

func canDynamicallyCast(from sourceType: CanonicalType, to destType: CanonicalType,
                        in function: Function, sourceTypeIsExact: Bool
) -> Bool? {
  switch classifyDynamicCastBridged(sourceType.bridged, destType.bridged, function.bridged, sourceTypeIsExact) {
    case .willSucceed: return true
    case .maySucceed:  return nil
    case .willFail:    return false
    default: fatalError("unknown result from classifyDynamicCastBridged")
  }
}

func isCastSupportedInEmbeddedSwift(from sourceType: Type,
                                    to destType: Type ) -> Bool {
  // The runtime unwraps an Optional source, so an Optional of an existential
  // works as well as the existential.
  var source = sourceType.rawType
  while source.isOptional {
    source = source.optionalObjectType
  }
  if !source.isExistential {
    return false
  }
  // Unwrapping Optionals down to exactly the destination existential only
  // checks for `nil`; the runtime answers it by matching metadata.
  if destType.isExistential {
    return source.canonical == destType.rawType.canonical
  }
  if destType.hasArchetype {
    return false
  }

  if !destType.isStruct && !destType.isClass && !destType.isEnum &&
      !destType.isTuple && !destType.isLoweredFunction {
    return false
  }

  return true
}

extension CheckedCastAddrBranchInst {
  var dynamicCastResult: Bool? {
    switch classifyDynamicCastBridged(bridged) {
      case .willSucceed: return true
      case .maySucceed:  return nil
      case .willFail:    return false
      default: fatalError("unknown result from classifyDynamicCastBridged")
    }
  }

  var supportedInEmbeddedSwift: Bool {
    // Not `destination.type`: a test_only cast has no destination operand.
    return isCastSupportedInEmbeddedSwift(from: source.type,
                                          to: targetLoweredType)
  }
}

extension UnconditionalCheckedCastAddrInst {
  var supportedInEmbeddedSwift: Bool {
    return isCastSupportedInEmbeddedSwift(from: source.type,
                                          to: destination.type)
  }
}

extension CopyAddrInst {
  @discardableResult
  func trySplit(_ context: FunctionPassContext) -> Bool {
    let builder = Builder(before: self, context)
    if source.type.isStruct {
      if (source.type.nominal as! StructDecl).hasUnreferenceableStorage {
        return false
      }
      guard let fields = source.type.getNominalFields(in: parentFunction) else {
        return false
      }
      for idx in 0..<fields.count {
        let srcFieldAddr = builder.createStructElementAddr(structAddress: source, fieldIndex: idx)
        let destFieldAddr = builder.createStructElementAddr(structAddress: destination, fieldIndex: idx)
        builder.createCopyAddr(from: srcFieldAddr, to: destFieldAddr,
                               takeSource: isTake(for: srcFieldAddr), initializeDest: isInitializationOfDestination)
      }
      context.erase(instruction: self)
      return true
    } else if source.type.isTuple {
      let builder = Builder(before: self, context)
      for idx in 0..<source.type.tupleElements.count {
        let srcFieldAddr = builder.createTupleElementAddr(tupleAddress: source, elementIndex: idx)
        let destFieldAddr = builder.createTupleElementAddr(tupleAddress: destination, elementIndex: idx)
        builder.createCopyAddr(from: srcFieldAddr, to: destFieldAddr,
                               takeSource: isTake(for: srcFieldAddr), initializeDest: isInitializationOfDestination)
      }
      context.erase(instruction: self)
      return true
    }
    return false
  }

  private func isTake(for fieldValue: Value) -> Bool {
    return isTakeOfSource && !fieldValue.type.objectType.isTrivial(in: parentFunction)
  }

  @discardableResult
  func replaceWithLoadAndStore(_ context: some MutatingContext) -> (load: LoadInst, store: StoreInst) {
    let builder = Builder(before: self, context)
    let load = builder.createLoad(fromAddress: source, ownership: loadOwnership)
    let store = builder.createStore(source: load, destination: destination, ownership: storeOwnership)
    context.erase(instruction: self)
    return (load, store)
  }

  var loadOwnership: LoadInst.LoadOwnership {
    if !parentFunction.hasOwnership {
      return .unqualified
    }
    if type.isTrivial(in: parentFunction) {
      return .trivial
    }
    if isTakeOfSource {
      return .take
    }
    return .copy
  }

  var storeOwnership: StoreInst.StoreOwnership {
    if !parentFunction.hasOwnership {
      return .unqualified
    }
    if type.isTrivial(in: parentFunction) {
      return .trivial
    }
    if isInitializationOfDestination {
      return .initialize
    }
    return .assign
  }
}

extension DestroyAddrInst {
  /// Splits the `destroy_addr` of a struct or tuple into `destroy_addr`s of the non-trivial elements.
  /// This enables to eliminate a `destroy_addr` for which the value is only available in the form of
  /// stores to the elements, e.g.
  ///
  ///     %1 = struct_element_addr %0, #S.x
  ///     store %2 to [init] %1
  ///     ...
  ///     destroy_addr %0
  ///
  func trySplit(_ context: FunctionPassContext) -> Bool {
    let type = destroyedAddress.type
    let elementTypes: [Type]
    if type.isStruct {
      guard let structDecl = type.nominal as? StructDecl,
            !structDecl.hasUnreferenceableStorage,
            // Destroying the fields individually would skip the deinit of the struct.
            structDecl.valueTypeDestructor == nil,
            let fields = type.getNominalFields(in: parentFunction)
      else {
        return false
      }
      elementTypes = Array(fields)
    } else if type.isTuple {
      elementTypes = Array(type.tupleElements)
    } else {
      return false
    }
    let builder = Builder(before: self, context)
    for (index, elementType) in elementTypes.enumerated() where !elementType.isTrivial(in: parentFunction) {
      let elementAddr = type.isStruct
        ? builder.createStructElementAddr(structAddress: destroyedAddress, fieldIndex: index)
        : builder.createTupleElementAddr(tupleAddress: destroyedAddress, elementIndex: index)
      builder.createDestroyAddr(address: elementAddr)
    }
    context.erase(instruction: self)
    return true
  }
}

extension Type {
  /// True if a type can be expanded without a significant increase to code
  /// size.
  /// Expanding a type can mean expressing it as a SSA value (which ultimately
  /// is represented as multiple SSA values in LLVM IR) instead of indirectly
  /// via memory operations (copy_addr), or exploding an SSA value into its
  /// constituent projections.
  /// Once a value is represented as its projections we don't "reconstitute" the
  /// aggregate value anymore leading to register pressure and code size bloat.
  /// Therefore, we try to keep "larger" values indirect and not exploated
  /// throughout the pipeline.
  ///
  /// False if expanding a type is invalid. For example, expanding a
  /// struct-with-deinit drops the deinit.
  func shouldExpand(_ context: some Context) -> Bool {
    return context.bridgedPassContext.shouldExpand(self.bridged)
  }

  /// Returns the type of the sub-value which `path` projects out of a value of `self`'s type,
  /// or nil if `path` cannot be applied to `self`.
  ///
  /// Only struct and tuple field components are supported; any other path component (e.g.
  /// enum cases, class fields, or "any"-kinds) causes the projection to fail.
  func project(path: SmallProjectionPath, in function: Function) -> Type? {
    let (kind, index, subPath) = path.pop()
    switch kind {
    case .root:
      return self
    case .structField:
      guard let fields = getNominalFields(in: function),
            index < fields.count,
            !(nominal as! StructDecl).hasUnreferenceableStorage
      else {
        return nil
      }
      return fields[index].project(path: subPath, in: function)
    case .tupleField:
      guard isTuple,
            index < tupleElements.count
      else {
        return nil
      }
      return tupleElements[index].project(path: subPath, in: function)
    default:
      return nil
    }
  }

  func canProject(path: SmallProjectionPath, in function: Function) -> Bool {
    return project(path: path, in: function) != nil
  }
}

/// Used by LoopInvariantCodeMotion, TempLValueElimination and TempRValueElimination to make the optimization work
/// by both, `copy_addr` and `load`-`store`-pairs.
protocol CopyLikeInstruction: Instruction {
  var sourceAddress: Value { get }
  var destinationAddress: Value { get }
  var isTakeOfSource: Bool { get }
  var isInitializationOfDestination: Bool { get }
  var loadingInstruction: Instruction { get }
}

extension CopyAddrInst: CopyLikeInstruction {
  var sourceAddress: Value { source }
  var destinationAddress: Value { destination }
  var loadingInstruction: Instruction { self }
}

// A `store` which has a `load` as source operand. This is basically the same as a `copy_addr`.
extension StoreInst: CopyLikeInstruction {
  var sourceAddress: Value { load.address }
  var destinationAddress: Value { destination }
  var isTakeOfSource: Bool { load.loadOwnership == .take }
  var isInitializationOfDestination: Bool { storeOwnership != .assign }
  var loadingInstruction: Instruction { load }
  private var load: LoadInst { source as! LoadInst }
}

/// Erase the functions that are not referenced.
///
/// If `ignoringDebuggerPreservation` is true, a private function is erased even if it is kept for
/// the debugger at -Onone: it can't be used externally otherwise.
func eraseIfDead(functions: [Function], _ context: ModulePassContext,
                 ignoringDebuggerPreservation: Bool = false) {
  var toDelete = functions
  while true {
    var remaining = [Function]()
    for fn in toDelete {
      let isUsedExternally = fn.isPossiblyUsedExternally &&
        !(ignoringDebuggerPreservation && fn.linkage == .private)
      if !isUsedExternally && !fn.isReferencedInModule {
        context.erase(function: fn)
      } else {
        remaining.append(fn)
      }
    }
    if remaining.count == toDelete.count {
      return
    }
    toDelete = remaining
  }
}

func isInLoop(block startBlock: BasicBlock, _ context: FunctionPassContext) -> Bool {
  var worklist = BasicBlockWorklist(context)
  defer { worklist.deinitialize() }

  worklist.pushIfNotVisited(contentsOf: startBlock.successors)
  while let block = worklist.pop() {
    if block == startBlock {
      return true
    }
    worklist.pushIfNotVisited(contentsOf: block.successors)
  }
  return false
}

func cloneFunction(from originalFunction: Function, toEmpty targetFunction: Function, _ context: FunctionPassContext) {
  var cloner = Cloner(cloneToEmptyFunction: targetFunction, context)
  defer { cloner.deinitialize() }
  cloner.cloneFunctionBody(from: originalFunction)

  // Cloning a whole function may clone some `unreachable` instructions but doesn't
  // introduce any incomplete lifetimes in the cloned function.
  context.setNeedCompleteLifetimes(to: false)
}

func cloneAndSpecializeFunction(from originalFunction: Function,
                                toEmpty targetFunction: Function,
                                substitutions: SubstitutionMap,
                                _ context: FunctionPassContext
) {
  var cloner = TypeSubstitutionCloner(fromFunction: originalFunction, toEmptyFunction: targetFunction,
                                      substitutions: substitutions, context)
  defer { cloner.deinitialize() }
  cloner.cloneFunctionBody()

  // Cloning a whole function may clone some `unreachable` instructions but doesn't
  // introduce any incomplete lifetimes in the cloned function.
  context.setNeedCompleteLifetimes(to: false)
}

let destroyBarrierTest = FunctionTest("destroy_barrier") { function, arguments, context in
  let type = arguments.takeValue().type
  for inst in function.instructions {
    if inst.isBarrierForDestroy(of: type, context) {
      print("barrier: \(inst)")
    } else {
      print("transparent: \(inst)")
    }
  }
}

/// If the memory location depends on something, insert a dependency for the loaded value:
///
///     %2 = mark_dependence %1 on %0
///     %3 = load %2
/// ->
///     %2 = mark_dependence %1 on %0 // not needed anymore, can be removed eventually
///     %3 = load %2
///     %4 = mark_dependence %3 on %0
///     // replace %3 with %4
///
func insertMarkDependencies(for load: LoadInstruction, _ context: FunctionPassContext) {
  var inserter = MarkDependenceInserter(load: load, context: context)
  _ = inserter.walkUp(address: load.address, path: UnusedWalkingPath())
}

private struct MarkDependenceInserter : AddressUseDefWalker {
  let load: LoadInstruction
  let context: FunctionPassContext

  mutating func walkUp(address: Value, path: UnusedWalkingPath) -> WalkResult {
    if let mdi = address as? MarkDependenceInst {
      let builder = Builder(after: load, context)
      let newMdi = builder.createMarkDependence(value: load, base: mdi.base, kind: mdi.dependenceKind)
      let svi = load as SingleValueInstruction
      svi.uses.ignore(user: newMdi).replaceAll(with: newMdi, context)
    }
    return walkUpDefault(address: address, path: path)
  }

  mutating func rootDef(address: Value, path: UnusedWalkingPath) -> WalkResult {
    return .continueWalk
  }
}

extension OpenExistentialRefInst {
  /// Redirects all uses of this opened-existential value to `replacement` and remaps this
  /// instruction's opened archetype to `replacement`'s opened archetype throughout the
  /// (transitive) users. Users whose result or argument types mention the old archetype are
  /// cloned so that their types get updated to the new archetype.
  ///
  /// This does *not* erase `self`; the caller is responsible for deleting it (and any now-dead
  /// operands) if desired.
  ///
  /// The caller must guarantee that `self` and `replacement` denote the same underlying
  /// existential instance, so that redirecting uses is semantics-preserving.
  func replaceAllUsesAndRemapOpenedArchetype(
    with replacement: OpenExistentialRefInst, _ context: some MutatingContext
  ) {
    var usersToHandle = InstructionWorklist(context)
    defer { usersToHandle.deinitialize() }

    // Collect all direct users that may contain opened archetypes that need to
    // be replaced.
    for use in uses {
      usersToHandle.pushIfNotVisited(use.instruction)
    }

    let oldEnv = definedGenericEnvironment
    let newEnv = replacement.definedGenericEnvironment

    // Use a cloner. It makes copying the instruction and remapping of opened
    // archetypes trivial.
    var cloner = Cloner(in: parentFunction, context)
    defer { cloner.deinitialize() }
    cloner.registerLocalArchetypeRemapping(from: oldEnv, to: newEnv)
    // This cloner only remaps *types* containing local archetypes; it reuses
    // SSA operands verbatim unless the operand's own defining instruction is
    // itself cloned in this session. So direct (non-type-dependent) uses of
    // `self` must be redirected to `replacement` before any user gets cloned
    // below. Otherwise a clone whose result type is derived from its operand's
    // type at construction time (e.g. `copy_value`) would bake in the stale
    // (old-archetype) type, and a later RAUW of the operand cannot retroactively
    // fix that already-cached type.
    uses.ignoreTypeDependence.replaceAll(with: replacement, context)

    // Now clone each candidate and replace the opened archetype by the
    // replacement one.
    while let user = usersToHandle.pop() {
      if let term = user as? TermInst {
        // The current use of the opened archetype is a terminator instruction.
        // Check if any of the successor blocks use this opened archetype in
        // the types of their arguments, and if so, replace those uses too.
        for successor in term.successors where !successor.arguments.isEmpty {
          updateBasicBlockArgTypes(successor, &cloner, &usersToHandle, context)
        }
      }

      // Compute if this candidate depends on the old opened archetype. It
      // always does if it has a type-dependent operand on `self`.
      var dependsOnOldOpenedArchetype = user.operands.contains {
        $0.isTypeDependent && $0.value == self
      }

      // Look for dependencies propagated via the candidate's results.
      for result in user.results where !result.uses.isEmpty && result.type.hasExistentialArchetype {
        // Check if the result type depends on this specific opened existential.
        if result.type.canonicalType.hasLocalArchetype(from: oldEnv) {
          dependsOnOldOpenedArchetype = true
          // The users of this candidate are new candidates.
          usersToHandle.pushIfNotVisited(contentsOf: result.uses.users)
        }
      }

      // No need to clone if there is no dependency on the old opened archetype.
      if !dependsOnOldOpenedArchetype {
        continue
      }

      cloner.setInsertionPoint(before: user)
      let newInst = cloner.clone(instruction: user)
      // Result types of this candidate's users may be using this archetype.
      // Thus, we need to try to replace it there too.
      for (origResult, newResult) in zip(user.results, newInst.results) {
        origResult.uses.replaceAll(with: newResult, context)
      }
      context.erase(instruction: user)
    }
  }
}

/// Update SIL basic block's arguments types which refer to opened archetypes.
/// Replace such types by performing type substitutions according to the
/// local-archetype remappings registered in `cloner`.
private func updateBasicBlockArgTypes<Context: MutatingContext>(
  _ block: BasicBlock,
  _ cloner: inout Cloner<Context>,
  _ usersToHandle: inout InstructionWorklist,
  _ context: Context
) {
  for index in 0..<block.arguments.count {
    let arg = block.arguments[index]
    if !arg.type.hasExistentialArchetype {
      continue
    }
    // Try to apply the archetype remapping to this argument's type. If it
    // produces a different type, use it as the argument's new type.
    let oldArgType = arg.type
    let newArgType = cloner.getOpType(oldArgType)
    if newArgType == oldArgType {
      continue
    }
    let newArg = block.replacePhiArgumentAndReplaceAllUses(
      at: index, type: newArgType, ownership: arg.ownership, decl: arg.decl, context
    )
    // The old argument's borrowed-from instruction (if any) still refers to
    // the stale archetype and was not carried over by the replacement above.
    if newArg.ownership == .guaranteed, let phi = Phi(newArg) {
      updateGuaranteedPhis(phis: [phi], context)
    }
    usersToHandle.pushIfNotVisited(contentsOf: newArg.users)
  }
}
