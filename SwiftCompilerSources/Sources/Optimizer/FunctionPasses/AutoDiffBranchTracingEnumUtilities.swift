import AST
import OptimizerBridging
import SIL

extension Type {
  func isBranchTracingEnum(in vjp: Function) -> Bool {
    return self.bridged.isAutodiffBranchTracingEnumInVJP(vjp.bridged)
  }
}

// Information required to specialize one closure stored in a payload tuple of a branch tracing enum case.
struct ClosureInBTE : Equatable {
  let closure: SingleValueInstruction
  // Ordered from the root closure to the stored closure.
  let adapters: [SingleValueInstruction]
  let optionalWrapper: EnumInst?
  let useInPayload: Operand
  let enumType: Type
  let enumCase: EnumCase

  var payloadTuple: TupleInst { useInPayload.instruction as! TupleInst }
  var indexInPayload: Int { useInPayload.index }

  func hasSameClosureReconstruction(as other: ClosureInBTE) -> Bool {
    // The .some and .none constructors share the recipe used on the .some edge.
    closure == other.closure && adapters == other.adapters && optionalWrapper?.type == other.optionalWrapper?.type
  }
}

private func getCapturedArgTypesTupleForClosure(
  closure: SingleValueInstruction, context: FunctionPassContext
) -> AST.`Type` {
  var capturedArgTypes = [AST.`Type`]()
  if let pai = closure as? PartialApplyInst {
    capturedArgTypes.append(contentsOf: pai.arguments.map{ $0.type.rawType })
  } else {
    assert(closure is ThinToThickFunctionInst)
  }
  return context.getTupleType(elements: capturedArgTypes)
}

// For a given branch tracing enum type, return an array of branch tracing enum types
// which are used for "predecessor" elements of payload tuples of the given branch tracing enum.
// For example, for the enum below, return [_AD__$xxx_bbB__Pred__xxx, _AD__$xxx_bbC__Pred__xxx].
// Note that the "predecessor" element in the payload tuple is optional and might be not present.
//
//   enum _AD__$xxx_bbA__Pred__xxx {
//     case bbB((predecessor: _AD__$xxx_bbB__Pred__xxx, /* closure types */))
//     case bbC((predecessor: _AD__$xxx_bbC__Pred__xxx, /* closure types */))
//   }
private func getBranchTracingEnumPreds(bteType: Type, in vjp: Function) -> [Type]? {
  guard let enumCases = bteType.getEnumCases(in: vjp) else {
    return nil
  }

  var btePreds = [Type]()
  for enumCase in enumCases {
    guard let payload = enumCase.payload, payload.isTuple else { return nil }
    guard let firstTupleElementType = payload.tupleElements.first else {
      continue
    }
    if firstTupleElementType.isBranchTracingEnum(in: vjp) {
      btePreds.append(firstTupleElementType)
    }
  }

  return btePreds
}

// Get branch tracing enum type queue for further specialization. The types in the queue
// are ordered from most nested ones (which contain no predecessor branch tracing enums in their
// case payloads) to least nested ones (which are not stored as predecessor elements in other
// branch tracing enums).
// Visit sibling predecessors in enum case order to keep declaration order deterministic.
//
// For the enums below, an example of the correct order might be:
// 1. _AD__$xxx_bbD__Pred__xxx
// 2. _AD__$xxx_bbB__Pred__xxx
// 3. _AD__$xxx_bbC__Pred__xxx
// 4. _AD__$xxx_bbA__Pred__xxx
//
//   enum _AD__$xxx_bbA__Pred__xxx {
//     case bbB((predecessor: _AD__$xxx_bbB__Pred__xxx, /* closure types */))
//     case bbC((predecessor: _AD__$xxx_bbC__Pred__xxx, /* closure types */))
//   }
//   enum _AD__$xxx_bbB__Pred__xxx {
//     case bbD((predecessor: _AD__$xxx_bbD__Pred__xxx, /* closure types */))
//   }
//   enum _AD__$xxx_bbC__Pred__xxx {
//     case bbD((predecessor: _AD__$xxx_bbD__Pred__xxx, /* closure types */))
//   }
//   enum _AD__$xxx_bbD__Pred__xxx {
//     case bbE((/* closure types */))
//   }
func getBranchTracingEnumSpecializationQueue(topBTEType: Type?, in vjp: Function) -> [Type]? {
  guard let topBTEType else { return [] }
  var active = Set<Type>()
  var finished = Set<Type>()
  var bteSpecializationQueue = [Type]()

  func visit(_ type: Type) -> Bool {
    if finished.contains(type) { return true }
    guard active.insert(type).inserted,
          let predecessors = getBranchTracingEnumPreds(bteType: type, in: vjp)
    else { return false }

    for predecessor in predecessors {
      guard visit(predecessor) else { return false }
    }
    active.remove(type)
    finished.insert(type)
    bteSpecializationQueue.append(type)
    return true
  }

  return visit(topBTEType) ? bteSpecializationQueue : nil
}

// NOTE: this is adopted from lib/SILOptimizer/Differentiation/PullbackCloner.cpp.
// Remap any archetypes into the current function's context.
func remapType(type: Type, function: Function) -> Type {
  let astType =
    if type.rawType.hasArchetype { type.rawType.mapOutOfEnvironment() }
    else { type.rawType }
  var remappedCanType = astType.getReducedType(
    of: function.loweredFunctionType.substitutedGenericSignatureOfFunctionType.genericSignature)
  // Enter the function's generic environment before lowering the type.
  if !function.genericSignature.isEmpty {
    remappedCanType = function.mapTypeIntoEnvironment(remappedCanType.rawType).canonical
  }
  return remappedCanType.loweredTypeWithAbstractionPattern(in: function)
}

private func getBranchTracingEnumLoweredType(ed: EnumDecl, vjp: Function) -> Type {
  vjp.mapTypeIntoEnvironment(ed.declaredInterfaceType).canonical.loweredTypeWithAbstractionPattern(in: vjp)
}

private func getSourceFileFor(derivative: Function, context: FunctionPassContext) -> SourceFile {
  // Prefer the primary file so IRGen emits the specialized enum in this compilation unit.
  if let sourceFile = context.parentSourceFileOfAssociatedContext {
    return sourceFile
  }
  return derivative.bridged.getFilesForModule().withElements(ofType: FileUnit.self) {
    for fileUnit in $0 {
      if let sourceFile = fileUnit.asSourceFile {
        return sourceFile
      }
    }
    assert(false)
    return nil
  }!
}

private func cloneGenericParameters(
  canonicalGenericSig: CanonicalGenericSignature, astContext: ASTContext, declContext: DeclContext
) -> GenericParameterList {
  let params = canonicalGenericSig.genericSignature.genericParameters.map {
    assert($0.isGenericTypeParameter)
    return GenericTypeParamDecl.create(
      declContext: declContext,
      name: $0.nameOfGenericTypeParameter,
      depth: $0.depthOfGenericTypeParameter,
      index: $0.indexOfGenericTypeParameter,
      paramKind: $0.kindOfGenericTypeParameter)
  }

  return GenericParameterList.create(
    leftAngleLoc: nil, parameters: params,
    genericWhereClause: nil,
    rightAngleLoc: nil, astContext)
}

// Create specialized payload tuple type for a given enum case. Specialization implies replacing
// closures with tuples of arguments captured by these closures. Note that the last closure might be
// wrapped in an optional (this is used for supporting derivatives of throwing functions).
// Consider the enum case below:
//   case bbB((predecessor: _AD__$xxx_bbB__Pred__xxx, (Float) -> Float, Optional<() -> Float>))
//
// Assuming that the closure at index 1 is capturing one Float argument and the closure at index 2 is
// capturing two Float arguments, the specialized case would look like this:
//   case bbB((predecessor: _AD__$xxx_bbB__Pred__xxx_spec, (Float), Optional<(Float, Float)>))
private func specializedCaseLayout(
  _ enumCase: EnumCase, fields: [ClosureInBTE], specializedEnums: [Type: Type], context: FunctionPassContext
) -> (payloadType: AST.`Type`, nameSuffix: String) {
  assert(Set(fields.map(\.indexInPayload)).count == fields.count)
  let oldPayloadTupleElementTypes = enumCase.payload!.tupleElements
  var nameSuffix = ""
  var newPayloadTupleElementTypes = [(label: Identifier, type: AST.`Type`)]()

  for (elementIndex, oldElementType) in oldPayloadTupleElementTypes.enumerated() {
    var newElementType: AST.`Type`
    if let closureInBTE = fields.first(where: { $0.indexInPayload == elementIndex }) {
      nameSuffix += "_\(elementIndex)"
      newElementType = getCapturedArgTypesTupleForClosure(
        closure: closureInBTE.closure, context: context)
      if oldElementType.isOptional {
        assert(elementIndex + 1 == oldPayloadTupleElementTypes.count)
        newElementType = newElementType.optionalType
      }
    } else {
      newElementType = oldElementType.rawType
      if elementIndex == 0, let predecessor = specializedEnums[oldElementType] {
        newElementType = predecessor.rawType
      }
    }
    newPayloadTupleElementTypes.append((label: oldPayloadTupleElementTypes.label(at: elementIndex), type: newElementType))
  }
  let payloadType = context.getTupleType(elements: newPayloadTupleElementTypes).mapOutOfEnvironment()
  return (payloadType, nameSuffix.isEmpty ? "" : "_\(enumCase.enumElementDecl.name)\(nameSuffix)")
}

// The specialized enum type contains a suffix with info on what was specialized. Consider:
//   _AD__$xxx_bbA__Pred__xxx_spec_bbB_1_bbC_0_1_<schema digest>
// This means that for enum case bbB closure at index 1 in payload tuple was replaced with
// its captured arguments tuple, and for enum case bbC closures at indexes 0 and 1 were
// replaced the same way.
// The digest covers the schema and emitting file.
private func autodiffSpecializeBranchTracingEnum(
  bteType: Type, topVJP: Function,
  fieldsByCase: [BTECaseKey: [ClosureInBTE]],
  specializedBTEDict: [Type: Type],
  context: FunctionPassContext
) -> Type? {
  assert(specializedBTEDict[bteType] == nil)
  let cases = bteType.getEnumCases(in: topVJP)!
  func fields(for enumCase: EnumCase) -> [ClosureInBTE] {
    fieldsByCase[BTECaseKey(type: bteType, index: enumCase.index)] ?? []
  }
  guard cases.contains(where: { enumCase in
    if !fields(for: enumCase).isEmpty { return true }
    guard let predecessor = enumCase.payload!.tupleElements.first else { return false }
    return specializedBTEDict[predecessor] != nil
  }) else { return nil }

  let oldED = bteType.nominal as! EnumDecl
  // An imported enum's specialization belongs to the current module.
  let sourceFile = getSourceFileFor(derivative: topVJP, context: context)
  let layouts = cases.map {
    specializedCaseLayout($0, fields: fields(for: $0), specializedEnums: specializedBTEDict, context: context)
  }
  let namePrefix = oldED.name.string + "_spec" + layouts.map(\.nameSuffix).joined()
  let newPayloadTypes = layouts.map(\.payloadType)
  // Include the original instantiation even when its generic arguments do not
  // occur in a payload.
  let schema = context.getTupleType(elements:
    [bteType.rawType.mapOutOfEnvironment()] + newPayloadTypes)
  let newEDName = context.mangleBranchTracingEnum(
    prefix: namePrefix, schema: schema, in: topVJP, sourceFile: sourceFile)
  let matches = context.lookupValue(newEDName)
  assert(matches.count <= 1, "expected an unambiguous specialized enum name")
  if let existingDecl = matches.first {
    let existing = existingDecl as! EnumDecl
    let existingType = getBranchTracingEnumLoweredType(ed: existing, vjp: topVJP)
    assert(existingType.getEnumCases(in: topVJP)!.map {
      $0.payload!.rawType.mapOutOfEnvironment().canonical
    } == newPayloadTypes.map { $0.canonical })
    return existingType
  }

  let declContext = context.getOrCreateSynthesizedFileContext(for: sourceFile)
  let astContext = declContext.astContext
  let canonicalGenericSig = topVJP.genericSignature.canonicalSignature
  let genericParams =
    if canonicalGenericSig.isEmpty { GenericParameterList?(nil) }
    else { cloneGenericParameters(canonicalGenericSig: canonicalGenericSig, astContext: astContext, declContext: declContext) }

  let newED = EnumDecl.create(
    declContext: declContext,
    enumKeywordLoc: nil,
    name: newEDName,
    nameLoc: nil,
    genericParamList: genericParams,
    inheritedTypes: [],
    genericWhereClause: nil,
    braceRange: SourceRange(start: nil),
    astContext)

  newED.setImplicit()
  if !canonicalGenericSig.isEmpty {
    newED.setGenericSignature(canonicalGenericSig.genericSignature)
  }

  for (enumCase, payloadType) in zip(cases, newPayloadTypes) {
    let parameter = enumCase.enumElementDecl.parameterList.singleElement!.cloneWithoutType()
    parameter.setInterfaceType(type: payloadType)
    let parameters = ParameterList.create(
      leftParenLoc: nil, parameters: [parameter], rightParenLoc: nil, astContext)
    let newEED = EnumElementDecl.create(
      declContext: newED,
      name: enumCase.enumElementDecl.baseIdentifier, nameLoc: nil,
      parameterList: parameters,
      equalsLoc: nil, rawValue: nil, astContext)
    // BitwiseCopyable inference inspects case declarations for payload types.
    let caseDecl = BridgedPassContext.createSingleElementEnumCase(newEED.bridged).getAs(EnumCaseDecl.self)
    newEED.setImplicit()
    newED.add(member: newEED)
    caseDecl.setImplicit()
    newED.add(member: caseDecl)
  }

  // Only nonserialized derivative bodies use the specialized enum.
  newED.setAccess(swift.AccessLevel.internal)
  sourceFile.addTopLevelDecl(newED.bridgedDecl)

  return getBranchTracingEnumLoweredType(ed: newED, vjp: topVJP)
}

// Specialize the branch tracing enums which store control-flow graph info in topVJP.
func autodiffSpecializeBranchTracingEnums(
  topVJP: Function, bteSpecializationQueue: [Type], fieldsByCase: [BTECaseKey: [ClosureInBTE]],
  context: FunctionPassContext
) -> [Type: Type] {
  var specializedBTEDict = [Type: Type]()
  for bteType in bteSpecializationQueue {
    specializedBTEDict[bteType] = autodiffSpecializeBranchTracingEnum(
      bteType: bteType, topVJP: topVJP,
      fieldsByCase: fieldsByCase,
      specializedBTEDict: specializedBTEDict, context: context)
  }

  return specializedBTEDict
}
