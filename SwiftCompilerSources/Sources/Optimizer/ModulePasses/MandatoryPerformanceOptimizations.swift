//===--- MandatoryPerformanceOptimizations.swift --------------------------===//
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

import AST
import SIL

/// Performs mandatory optimizations for performance-annotated functions, and global
/// variable initializers that are required to be statically initialized.
///
/// Optimizations include:
/// * de-virtualization
/// * mandatory inlining
/// * generic specialization
/// * mandatory memory optimizations
/// * dead alloc elimination
/// * instruction simplification
///
/// The pass starts with performance-annotated functions / globals and transitively handles
/// called functions.
///
let mandatoryPerformanceOptimizations = ModulePass(name: "mandatory-performance-optimizations",
                                                    recordsDeserializedFunctions: true) {
  (moduleContext: ModulePassContext) in

  var worklist = FunctionWorklist()
  // Types whose deinits have already been specialized, shared across the whole
  // pass so that no aggregate is walked twice.
  var handledDeinitTypes = Set<Type>()
  var specializationHistory = SpecializationHistory()
  // For embedded Swift, optimize all the functions (there cannot be any
  // generics, type metadata, etc.)
  if moduleContext.options.enableEmbeddedSwift {
    worklist.addAllNonGenericFunctionsAndEmbeddedThunks(of: moduleContext)

    // IRGen emits the value witnesses of a type's metadata, and the destroy
    // witness calls the deinits of the type and its members. Those deinits must
    // be fully specialized, because unspecialized generic functions take type
    // metadata, which doesn't exist in embedded Swift. Seed the worklist with
    // the specializations so that they get optimized like any other function.
    //
    // This covers types which are `@export(interface)`, whose metadata is
    // emitted eagerly. The other things IRGen emits metadata for -- boxes and
    // existentials -- are handled in `optimize` when their instructions are
    // visited.
    specializeDeinitsOfEmittedMetadata(moduleContext, &handledDeinitTypes, &worklist)

    // IRGen also emits the metadata of exported type specializations eagerly,
    // even if nothing in this module uses them. A class's metadata contains
    // its vtable, whose entries must be specialized. Usually an instruction
    // using the class triggers that (see `optimize`), but an exported class
    // specialization may have no such use, so specialize its vtable here.
    for type in moduleContext.typesWithEmittedMetadata where type.isClass {
      Optimizer.specializeVTable(forClassType: type, errorLocation: .artificialUnreachableLocation,
                                 history: &specializationHistory, moduleContext) {
        worklist.pushIfNotVisited($0)
      }
    }

    // Likewise, IRGen emits the witness tables of `@export(interface)`
    // conformances eagerly. Their base-protocol and associated conformance
    // entries point directly to the witness tables of the nested
    // conformances, which must be specialized if they are generic (e.g. the
    // `SubSequence: Collection` conformance `Slice<Self>: Collection`).
    for conformance in moduleContext.conformancesWithEagerlyEmittedWitnessTables {
      if specializeWitnessTable(for: conformance, errorLocation: .artificialUnreachableLocation,
                                history: &specializationHistory, moduleContext) {
        worklist.addWitnessMethods(of: conformance, moduleContext)
      }
    }
  } else {
    worklist.addAllMandatoryRequiredFunctions(of: moduleContext)
  }

  optimizeFunctionsTopDown(using: &worklist, &handledDeinitTypes, &specializationHistory, moduleContext)

  // It's not required to set the perf_constraint flag on all functions in embedded mode.
  // Embedded mode already implies that flag.
  if !moduleContext.options.enableEmbeddedSwift {
    setPerformanceConstraintFlags(moduleContext)
  }
}

private func optimizeFunctionsTopDown(using worklist: inout FunctionWorklist,
                                      _ handledDeinitTypes: inout Set<Type>,
                                      _ specializationHistory: inout SpecializationHistory,
                                      _ moduleContext: ModulePassContext) {
  while true {
    // In embedded Swift, optimizing a function can deserialize functions that
    // aren't reachable from any function on the worklist. Add them now.
    if moduleContext.options.enableEmbeddedSwift {
      worklist.addDeserializedFunctions(moduleContext)
    }

    guard let f = worklist.pop() else {
      break
    }

    moduleContext.transform(function: f) { context in
      if context.loadFunction(function: f, loadCalleesRecursively: true) {
        optimize(function: f, context, moduleContext, &worklist, &handledDeinitTypes,
                 &specializationHistory)
      }
    }

    // Generic specialization takes care of removing metatype arguments of generic functions.
    // But sometimes non-generic functions have metatype arguments which must be removed.
    // We need handle this case with a function signature optimization.
    removeMetatypeArgumentsInCallees(of: f, moduleContext)

    worklist.addCallees(of: f, moduleContext)
  }
}

/// Creates specialized deinits for the non-copyable types whose metadata IRGen
/// may emit, so that the destroy value witness can call a concrete deinit.
private func specializeDeinitsOfEmittedMetadata(_ moduleContext: ModulePassContext,
                                                _ handled: inout Set<Type>,
                                                _ worklist: inout FunctionWorklist) {
  // Any function works to answer type-lowering queries about these types; the
  // types are fully concrete, so the answers don't depend on the context.
  // Prefer a definition, but a declaration is enough to lower a concrete type.
  guard let anyFunction = moduleContext.functions.first(where: { $0.isDefinition })
                          ?? moduleContext.functions.first(where: { _ in true }) else {
    return
  }
  for type in moduleContext.typesWithEmittedMetadata {
    Optimizer.specializeDeinits(forType: type, in: anyFunction, handled: &handled,
                                moduleContext) {
      worklist.pushIfNotVisited($0)
    }
  }
}

/// Specializes the deinits of the non-copyable `type`, and of its stored
/// properties and enum payloads, because IRGen is about to emit metadata for it.
private func specializeDeinits(ofType type: Type,
                               in function: Function,
                               _ handled: inout Set<Type>,
                               _ moduleContext: ModulePassContext,
                               _ worklist: inout FunctionWorklist) {
  let objectType = type.objectType
  guard objectType.isMoveOnly, !handled.contains(objectType) else {
    return
  }
  Optimizer.specializeDeinits(forType: objectType, in: function, handled: &handled,
                              moduleContext) {
    worklist.pushIfNotVisited($0)
  }
}

private func setPerformanceConstraintFlags(_ moduleContext: ModulePassContext) {
  var worklist = FunctionWorklist()
  for f in moduleContext.functions where f.performanceConstraints != .none && f.isDefinition {
    worklist.pushIfNotVisited(f)
  }
  while let f = worklist.pop() {
    moduleContext.transform(function: f) { f.set(isPerformanceConstraint: true, $0) }
    worklist.addCallees(of: f, moduleContext)
  }
}

fileprivate struct PathFunctionTuple: Hashable {
  var path: SmallProjectionPath
  var function: Function
}

private func optimize(function: Function, _ context: FunctionPassContext, _ moduleContext: ModulePassContext,
                      _ worklist: inout FunctionWorklist, _ handledDeinitTypes: inout Set<Type>,
                      _ specializationHistory: inout SpecializationHistory) {
  var alreadyInlinedFunctions: Set<PathFunctionTuple> = Set()

  // ObjectOutliner replaces calls to findStringSwitchCase with _findStringSwitchCaseWithCache, but this happens as a late SIL optimization,
  // which is a problem for Embedded Swift, because _findStringSwitchCaseWithCache will then reference non-specialized code. Solve this by
  // eagerly linking and specializing _findStringSwitchCaseWithCache whenever findStringSwitchCase is found in the module.
  if context.options.enableEmbeddedSwift {
    if function.hasSemanticsAttribute("findStringSwitchCase"),
        let f = context.lookupStdlibFunction(name: "_findStringSwitchCaseWithCache"),
        context.loadFunction(function: f, loadCalleesRecursively: true) {
      worklist.pushIfNotVisited(f)
    }
  }

  func specializeVTable(for type: Type, instruction: Instruction) {
    // A class type containing archetypes can appear in the unspecialized code
    // of a class-bound generic function (e.g. a witness thunk). There is
    // nothing to specialize the vtable with, so don't.
    if context.options.enableEmbeddedSwift,
       type.isClass,
       !type.hasArchetype
    {
      Optimizer.specializeVTable(forClassType: type, errorLocation: instruction.location,
                                 history: &specializationHistory, moduleContext) {
        worklist.pushIfNotVisited($0)
      }
    }
  }

  // IRGen emits type metadata for a boxed or existential value, and for the
  // destination of a checked cast. The destroy value witness of that metadata
  // calls the type's deinit, which in embedded Swift has to be fully
  // specialized first.
  func specializeDeinitsOfMetadata(for type: Type) {
    if context.options.enableEmbeddedSwift {
      specializeDeinits(ofType: type, in: function, &handledDeinitTypes, moduleContext,
                        &worklist)
    }
  }

  func specializeDeinitsOfMetadata(forFormalType type: CanonicalType) {
    specializeDeinitsOfMetadata(for: type.loweredType(in: function))
  }

  // In embedded Swift there is no runtime which can instantiate witness tables. Therefore the
  // witness tables of the conformances of an existential must be specialized.
  func specializeWitnessTables(of initExistential: some InitExistentialInstruction) {
    for c in initExistential.conformances where c.isConcrete && !c.protocol.isMarkerProtocol {
      if specializeWitnessTable(for: c, errorLocation: initExistential.location,
                                history: &specializationHistory, moduleContext) {
        worklist.addWitnessMethods(of: c, moduleContext)
      }
    }
  }

  var changed = true
  while changed {
    changed = runSimplification(on: function, context, preserveDebugInfo: true) { instruction, simplifyCtxt in
      if let i = instruction as? OnoneSimplifiable {
        i.simplify(simplifyCtxt)
        if instruction.isDeleted {
          return
        }
      }
      switch instruction {
      case let apply as FullApplySite:
        inlineAndDevirtualize(apply: apply, alreadyInlinedFunctions: &alreadyInlinedFunctions, context, simplifyCtxt)

      // Embedded Swift specific transformations
      case let alloc as AllocRefInst:
        specializeVTable(for: alloc.type, instruction: alloc)
      case let metatype as MetatypeInst:
        if metatype.type.representationOfMetatype == .thick {
          specializeVTable(for: metatype.type.loweredInstanceTypeOfMetatype(in: function), instruction: metatype)
        }
      case let cast as UnconditionalCheckedCastInst:
        specializeVTable(for: cast.type, instruction: cast)
        specializeDeinitsOfMetadata(forFormalType: cast.targetFormalType)
      case let cast as UncheckedRefCastInst:
        specializeVTable(for: cast.type, instruction: cast)

      // The destination of a checked cast needs metadata for the runtime check.
      case let cast as UnconditionalCheckedCastAddrInst:
        specializeDeinitsOfMetadata(forFormalType: cast.targetFormalType)
      case let cast as CheckedCastBranchInst:
        specializeDeinitsOfMetadata(forFormalType: cast.targetFormalType)
      case let cast as CheckedCastAddrBranchInst:
        specializeDeinitsOfMetadata(forFormalType: cast.targetFormalType)

      case let kpi as KeyPathInst:
        // In Embedded Swift, specialize the functions that are referenced
        // by the key path.
        if context.options.enableEmbeddedSwift,
           let specialized = context.specializeKeyPathInst(kpi) {
          // `kpi` has been replaced and erased. Add it to the worklist so
          // the vtable of the static instance class is specialized.
          simplifyCtxt.notifyInstructionChanged(specialized)
          return
        }
        // In embedded Swift, IRGen may emit a `keypath` inst as an immortal
        // static object of a specific concrete `KeyPath` subclass (chosen
        // per the pattern's mutability/root kind).  IRGen requests the
        // class's metadata when emitting the object, which requires a
        // specialized vtable — force it here before IRGen runs.
        if let classType = kpi.staticInstanceClassType {
          specializeVTable(for: classType, instruction: kpi)
        }
      case let classMethod as ClassMethodInst:
        if context.options.enableEmbeddedSwift {
          _ = context.specializeClassMethodInst(classMethod)
        }
      case let witnessMethod as WitnessMethodInst:
        if context.options.enableEmbeddedSwift {
          _ = context.specializeWitnessMethodInst(witnessMethod)
        }

      case let initExRef as InitExistentialRefInst:
        if context.options.enableEmbeddedSwift {
          specializeDeinitsOfMetadata(for: initExRef.instance.type)
          specializeWitnessTables(of: initExRef)
        }

      case let initExAddr as InitExistentialAddrInst:
        if context.options.enableEmbeddedSwift {
          specializeDeinitsOfMetadata(for: initExAddr.formalConcreteType.loweredType(in: function))
          specializeWitnessTables(of: initExAddr)
        }

      case let allocBox as AllocBoxInst:
        // Metadata is emitted for the boxed type, and its destroy value witness
        // calls that type's deinit.
        if context.options.enableEmbeddedSwift {
          for field in allocBox.type.getBoxFields(in: function) {
            specializeDeinitsOfMetadata(for: field)
          }
        }

      case let bi as BuiltinInst:
        switch bi.id {
        case .BuildOrdinaryTaskExecutorRef,
             .BuildOrdinarySerialExecutorRef,
             .BuildComplexEqualitySerialExecutorRef:
          let conformance = bi.substitutionMap.conformances[0]
          if specializeWitnessTable(for: conformance, errorLocation: bi.location,
                                    history: &specializationHistory, moduleContext) {
            worklist.addWitnessMethods(of: conformance, moduleContext)
          }

        default:
          _ = devirtualizeDeinits(of: bi, isMandatory: true, simplifyCtxt)
        }

      // We need to de-virtualize deinits of non-copyable types to be able to specialize the deinitializers.
      case let destroyValue as DestroyValueInst:
        _ = devirtualizeDeinits(of: destroyValue, isMandatory: true, simplifyCtxt)

      case let destroyAddr as DestroyAddrInst:
        _ = devirtualizeDeinits(of: destroyAddr, isMandatory: true, simplifyCtxt)

      case let iem as InitExistentialMetatypeInst:
        if iem.uses.ignoreDebugUses.isEmpty {
          context.erase(instruction: iem)
        } else if context.options.enableEmbeddedSwift {
          specializeWitnessTables(of: iem)
        }

      case let fri as FunctionRefInst:
        // Mandatory de-virtualization and mandatory inlining might leave referenced functions in "serialized"
        // functions with wrong linkage. Fix this by making the referenced function public.
        // It's not great, because it can prevent dead code elimination. But it's only a rare case.
        if function.serializedKind != .notSerialized,
           !fri.referencedFunction.hasValidLinkageForFragileRef(function.serializedKind)
        {
          fri.referencedFunction.set(linkage: .public, moduleContext)
        }
        
      case let copy as CopyAddrInst:
        if function.isGlobalInitOnceFunction, copy.source.type.isLoadable(in: function) {
          // In global init functions we have to make sure that redundant load elimination can remove all
          // loads (from temporary stack locations) so that globals can be statically initialized.
          // For this it's necessary to load copy_addr instructions to loads and stores.
          copy.replaceWithLoadAndStore(simplifyCtxt)
        }

      default:
        break
      }
    }

    if context.unrollPackLoops(in: function) {
      changed = true
    }

    // Eliminate @pack_element types here to allow any applies that use them to be specialized.
    if tryEliminateOpenedPackElementTypes(in: function, context) {
      changed = true
    }

    _ = context.specializeApplies(in: function, isMandatory: true)

    removeUnusedMetatypeInstructions(in: function, context)

    // If this is a just specialized function, try to optimize copy_addr, etc.
    if eliminateRedundantLoads(in: function,
                               variant: function.isGlobalInitOnceFunction ? .mandatoryInGlobalInit : .mandatory,
                               context)
    {
      changed = true
    }

    changed = removeDeadStackAllocations(in: function, context) || changed
  }

  if function.isGlobalInitOnceFunction {
    // Cleanup leftovers from simplification. The InitializeStaticGlobals pass cannot deal with dead
    // stores in global init functions.
    eliminateDeadStores(in: function, context)
  }

  // This cleanup is already done in `runSimplification`. However, `specializeApplies`, which runs
  // afterwards, can create unreachable blocks and incomplete lifetimes, again.
  _ = context.removeDeadBlocks(in: function)
  if context.needBreakInfiniteLoops {
    breakInfiniteLoops(in: function, context)
  }
  if context.needCompleteLifetimes {
    completeLifetimes(in: function, context)
  }
}

private func inlineAndDevirtualize(apply: FullApplySite, alreadyInlinedFunctions: inout Set<PathFunctionTuple>,
                                   _ context: FunctionPassContext, _ simplifyCtxt: SimplifyContext) {
  // De-virtualization and inlining in/into a "serialized" function might create function references to functions
  // with wrong linkage. We need to fix this later (see handling of FunctionRefInst in `optimize`).
  if simplifyCtxt.tryDevirtualize(apply: apply, isMandatory: true) != nil {
    return
  }

  guard let callee = apply.referencedFunction else {
    return
  }

  if !context.loadFunction(function: callee, loadCalleesRecursively: true) {
    // We don't have the function body of the callee.
    return
  }

  if shouldInline(apply: apply, callee: callee, alreadyInlinedFunctions: &alreadyInlinedFunctions,
                  context) {
    if apply.inliningCanInvalidateStackNesting  {
      simplifyCtxt.notifyInvalidatedStackNesting()
    }

    simplifyCtxt.inlineFunction(apply: apply, mandatoryInline: true)
  }
}

private func removeMetatypeArgumentsInCallees(of function: Function, _ context: ModulePassContext) {
  for inst in function.instructions {
    if let apply = inst as? FullApplySite {
      specializeByRemovingMetatypeArguments(apply: apply, context)
    }
  }
}

private func removeUnusedMetatypeInstructions(in function: Function, _ context: FunctionPassContext) {
  for inst in function.instructions {
    if let mt = inst as? MetatypeInst,
       mt.isTriviallyDeadIgnoringDebugUses {
      context.erase(instruction: mt)
    }
  }
}

private func shouldInline(apply: FullApplySite, callee: Function, alreadyInlinedFunctions: inout Set<PathFunctionTuple>,
                          _ context: FunctionPassContext) -> Bool {
  if let beginApply = apply as? BeginApplyInst,
     !beginApply.canInline
  {
    return false
  }

  // In embedded Swift, a non-final class conforming to a protocol via a
  // protocol-extension default implementation gets a witness thunk that is
  // generic over its (class-constrained) conforming type — the covariant-Self
  // pattern, `<τ : ConcreteClass>`. We want to inline the default impl into
  // such a thunk to strip the thunk's dependence on the still-generic default
  // implementation. See the corresponding `return true` below.
  let isEmbeddedGenericThunkCaller = context.options.enableEmbeddedSwift &&
                                     apply.parentFunction.thunkKind == .thunk &&
                                     apply.parentFunction.isGeneric

  guard callee.canBeInlinedIntoCaller(withSerializedKind: apply.parentFunction.serializedKind) ||
        // Even if the serialization kind doesn't match, we need to make sure to inline witness method thunks
        // in embedded swift.
        callee.thunkKind == .thunk ||
        // Likewise, the default implementation we fold into an embedded generic
        // witness thunk may not share the thunk's serialization kind.
        isEmbeddedGenericThunkCaller ||
        // Force inlining transparent co-routines. This might be necessary if `-enable-testing` is turned on.
        (apply is BeginApplyInst && callee.isTransparent)
  else {
    return false
  }

  // Cannot inline a non-ossa function into an ossa function
  if apply.parentFunction.hasOwnership && !callee.hasOwnership {
    return false
  }

  if callee.isTransparent {
    precondition(callee.hasOwnership, "transparent functions should have ownership at this stage of the pipeline")
    return true
  }

  if callee.mayBindDynamicSelf {
    // We don't support inlining a function that binds dynamic self, e.g. into a
    // global-init function, because the caller cannot provide the self metadata
    // for the cloner to rewrite the callee's references to.
    return false
  }

  if apply is BeginApplyInst {
    // Avoid co-routines because they might allocate (their context).
    return true
  }

  if apply.parentFunction.isGlobalInitOnceFunction && (
      callee.inlineStrategy == .heuristicAlways ||
      callee.inlineStrategy == .always) {
    // Some arithmetic operations, like integer conversions, are not transparent but `inline(__always)`.
    // Force inlining them in global initializers so that it's possible to statically initialize the global.
    return true
  }

  if apply.substitutionMap.isEmpty,
     let pathIntoGlobal = apply.resultIsUsedInGlobalInitialization(),
     alreadyInlinedFunctions.insert(PathFunctionTuple(path: pathIntoGlobal, function: callee)).inserted {
    return true
  }

  // In Embedded Swift, inline the protocol-extension default implementation
  // that a generic witness thunk dispatches to, when that default impl's
  // own generic signature cannot be emitted in embedded Swift (e.g. it is
  // generic over `<Self : Protocol>`).
  // Folding it into the thunk removes the reference to the un-emittable generic
  // callee; the thunk itself stays generic over the class-constrained type,
  // which IRGen can emit.
  if isEmbeddedGenericThunkCaller,
     !callee.genericSignature.isEmpty,
     !callee.genericSignature.canBeEmittedInEmbeddedSwift,
     alreadyInlinedFunctions.insert(PathFunctionTuple(path: SmallProjectionPath(), function: callee)).inserted {
    return true
  }

  return false
}

private extension FullApplySite {
  func resultIsUsedInGlobalInitialization() -> SmallProjectionPath? {
    guard let global = parentFunction.initializedGlobal else {
      return nil
    }

    switch numIndirectResultArguments {
    case 0:
      return singleDirectResult?.isStored(to: global)
    case 1:
      let resultAccessPath = arguments[0].accessPath
      switch resultAccessPath.base {
      case .global(let resultGlobal) where resultGlobal == global:
        return resultAccessPath.materializableProjectionPath
      case .stack(let allocStack) where resultAccessPath.projectionPath.isEmpty:
        return allocStack.getStoredValue(by: self)?.isStored(to: global)
      default:
        return nil
      }
    default:
      return nil
    }
  }
}

private extension AllocStackInst {
  func getStoredValue(by storingInstruction: Instruction) -> Value? {
    // If the only use (beside `storingInstruction`) is a load, it's the value which is
    // stored by `storingInstruction`.
    var loadedValue: Value? = nil
    for use in self.uses {
      switch use.instruction {
      case is DeallocStackInst:
        break
      case let load as LoadInst:
        if loadedValue != nil {
          return nil
        }
        loadedValue = load
      default:
        if use.instruction != storingInstruction {
          return nil
        }
      }
    }
    return loadedValue
  }
}

private extension Value {
  /// Analyzes the def-use chain of an apply instruction, and looks for a single chain that leads to a store instruction
  /// that initializes a part of a global variable or the entire variable:
  ///
  /// Example:
  ///   %g = global_addr @global
  ///   ...
  ///   %f = function_ref @func
  ///   %apply = apply %f(...)
  ///   store %apply to %g   <--- is a store to the global trivially (the apply result is immediately going into a store)
  ///
  /// Example:
  ///   %apply = apply %f(...)
  ///   %apply2 = apply %f2(%apply)
  ///   store %apply2 to %g   <--- is a store to the global (the apply result has a single chain into the store)
  ///
  /// Example:
  ///   %a = apply %f(...)
  ///   %s = struct $MyStruct (%a, %b)
  ///   store %s to %g   <--- is a partial store to the global (returned SmallProjectionPath is MyStruct.s0)
  ///
  /// Example:
  ///   %a = apply %f(...)
  ///   %as = struct $AStruct (%other, %a)
  ///   %bs = struct $BStruct (%as, %bother)
  ///   store %bs to %g   <--- is a partial store to the global (returned SmallProjectionPath is MyStruct.s0.s1)
  ///
  /// Returns nil if we cannot find a singular def-use use chain (e.g. because a value has more than one user)
  /// leading to a store to the specified global variable.
  func isStored(to global: GlobalVariable) -> SmallProjectionPath? {
    var singleUseValue: any Value = self
    var path = SmallProjectionPath()
    while true {
      // The initializer value of a global can contain access instructions if it references another
      // global variable by address, e.g.
      //   var p = Point(x: 10, y: 20)
      //   let o = UnsafePointer(&p)
      // Therefore ignore the `end_access` use of a `begin_access`.
      let relevantUses = singleUseValue.uses.ignoreDebugUses.ignore(usersOfType: EndAccessInst.self)

      guard let use = relevantUses.singleUse else {
        return nil
      }
      
      switch use.instruction {
      case is StructInst:
        path = path.push(.structField, index: use.index)
        break
      case is TupleInst:
        path = path.push(.tupleField, index: use.index)
        break
      case let ei as EnumInst:
        path = path.push(.enumCase, index: ei.caseIndex)
        break
      case let si as StoreInst:
        let accessPath = si.destination.getAccessPath(fromInitialPath: path)
        switch accessPath.base {
        case .global(let storedGlobal) where storedGlobal == global:
          return accessPath.materializableProjectionPath
        default:
          return nil
        }
      case is PointerToAddressInst, is AddressToPointerInst, is BeginAccessInst:
        break
      default:
        return nil
      }

      guard let nextInstruction = use.instruction as? SingleValueInstruction else {
        return nil
      }

      singleUseValue = nextInstruction
    }
  }
}

extension FunctionWorklist {
  mutating func addAllMandatoryRequiredFunctions(of moduleContext: ModulePassContext) {
    for f in moduleContext.functions {
      // Performance annotated functions
      if f.performanceConstraints != .none {
        pushIfNotVisited(f)
      }
      
      // Initializers of globals which must be initialized statically.
      if let global = f.initializedGlobal,
         global.mustBeInitializedStatically {
        pushIfNotVisited(f)
      }
    }
  }

  mutating func addAllNonGenericFunctions(of moduleContext: ModulePassContext) {
    for f in moduleContext.functions where !f.isGeneric {
      pushIfNotVisited(f)
    }
    return
  }

  /// Like `addAllNonGenericFunctions`, but also pulls in generic protocol
  /// witness thunks whose signature satisfies the embedded-Swift rules.
  /// These thunks aren't reachable via the usual "specialize callees of
  /// non-generic functions" traversal, but their bodies may contain calls to
  /// generic protocol-extension default implementations that MUST be inlined
  /// away before IRGen sees them (otherwise the still-generic callee trips
  /// `hasValidSignatureForEmbedded` in IRGen). Optimizing the thunk itself
  /// gives the inliner a chance to fold in those default-impl calls.
  mutating func addAllNonGenericFunctionsAndEmbeddedThunks(of moduleContext: ModulePassContext) {
    for f in moduleContext.functions {
      pushIfNonGenericOrEmbeddedThunk(f)
    }
  }

  /// Adds the functions whose bodies were deserialized since the last call.
  mutating func addDeserializedFunctions(_ moduleContext: ModulePassContext) {
    while let f = moduleContext.popDeserializedFunction() {
      pushIfNonGenericOrEmbeddedThunk(f)
    }
  }

  /// Pushes `f` if it's non-generic, or if it's a generic thunk which can be
  /// emitted in embedded Swift.
  private mutating func pushIfNonGenericOrEmbeddedThunk(_ f: Function) {
    if !f.isGeneric {
      pushIfNotVisited(f)
    } else if f.thunkKind == .thunk && f.genericSignature.canBeEmittedInEmbeddedSwift {
      pushIfNotVisited(f)
    }
  }

  mutating func addCallees(of function: Function, _ context: ModulePassContext) {
    for inst in function.instructions {
      switch inst {
      case let fri as FunctionRefInst:
        // In embedded swift all reachable functions must be handled - even if they are not called,
        // e.g. referenced by a global.
        if context.options.enableEmbeddedSwift {
          pushIfNotVisited(fri.referencedFunction)
        }
      case let apply as ApplySite:
        if let callee = apply.referencedFunction {
          pushIfNotVisited(callee)
        }
      case let thinToThick as ThinToThickFunctionInst:
        // A closure without a context.
        if let fri = thinToThick.operand.value as? FunctionRefInst {
          pushIfNotVisited(fri.referencedFunction)
        }
      case let kpi as KeyPathInst:
        // A key path pattern's accessor thunks are referenced by the pattern
        // rather than by a `function_ref`, so they are invisible to the cases
        // above. In embedded Swift they must still be optimized: after
        // `specializeKeyPathInst` folds the substitutions into the pattern, the
        // specialized thunk bodies can contain calls to the still-generic
        // accessors they wrap, and those have to be specialized before IRGen.
        if context.options.enableEmbeddedSwift {
          kpi.visitReferencedFunctions { pushIfNotVisited($0) }
        }
      case let bi as BuiltinInst:
        switch bi.id {
        case .Once, .OnceWithContext:
          if let fri = bi.operands[1].value as? FunctionRefInst {
            pushIfNotVisited(fri.referencedFunction)
          }
        default:
          break
        }
      case let alloc as AllocRefInst:
        if context.options.enableEmbeddedSwift {
          addVTableMethods(forClassType: alloc.type, context)
        }
      case let metatype as MetatypeInst:
        if context.options.enableEmbeddedSwift {
          let instanceType = metatype.type.loweredInstanceTypeOfMetatype(in: function)
          if instanceType.isClass {
            addVTableMethods(forClassType: instanceType, context)
          }
        }

      default:
        break
      }
    }
  }

  mutating func addVTableMethods(forClassType classType: Type, _ context: ModulePassContext) {
    guard let vtable = classType.isGenericAtAnyLevel ?
                        context.lookupSpecializedVTable(for: classType) :
                        context.lookupVTable(for: classType.nominal!)
    else {
      return
    }
    for entry in vtable.entries where !entry.implementation.isGeneric {
      pushIfNotVisited(entry.implementation)
    }
  }

  mutating func addWitnessMethods(of conformance: Conformance, _ context: ModulePassContext) {
    var visited = Set<Conformance>()
    addWitnessMethodsRecursively(of: conformance, visited: &visited, context)
  }

  private mutating func addWitnessMethodsRecursively(of conformance: Conformance,
                                                     visited: inout Set<Conformance>,
                                                     _ context: ModulePassContext)
  {
    // If an associated type is an opaque result type the conformance is abstract. The witness
    // methods of the underlying type's conformance still need to be optimized, because IRGen
    // looks through the opaque type when it emits the witness table entry.
    let conformance = conformance.lookingThroughOpaqueTypes(context)
    guard conformance.isConcrete,
          visited.insert(conformance).inserted
    else {
      return
    }
    let witnessTable: WitnessTable
    if let wt = context.lookupWitnessTable(for: conformance) {
      witnessTable = wt
    } else if let wt = context.lookupWitnessTable(for: conformance.rootConformance) {
      witnessTable = wt
    } else {
      return
    }
    for entry in witnessTable.entries {
      switch entry {
      case .invalid, .associatedType:
        break
      case .method(_, let witness):
        if let method = witness,
           // A witness table can still contain a generic function, even though it's not actually
           // callable through the witness table.
           !method.isGeneric
        {
          pushIfNotVisited(method)
        }
      case .baseProtocol(_, let baseConf):
        addWitnessMethodsRecursively(of: baseConf, visited: &visited, context)
      case .associatedConformance(_, let assocConf):
        addWitnessMethodsRecursively(of: assocConf, visited: &visited, context)
      }
    }
  }
}
