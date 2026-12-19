//===--- Instruction.swift - Defines the Instruction classes --------------===//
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

import Basic
import AST
import SILBridging

//===----------------------------------------------------------------------===//
//                       Instruction base classes
//===----------------------------------------------------------------------===//

@_semantics("arc.immortal")
public class Instruction : CustomStringConvertible, Hashable {
  final public var next: Instruction? {
    bridged.getNext().instruction
  }

  final public var previous: Instruction? {
    bridged.getPrevious().instruction
  }

  final public var parentBlock: BasicBlock {
    bridged.getParent().block
  }

  final public var parentFunction: Function { parentBlock.parentFunction }

  final public var description: String {
    return String(taking: bridged.getDebugDescription())
  }

  final public var isDeleted: Bool {
    return bridged.isDeleted()
  }

  final public var isInStaticInitializer: Bool { bridged.isInStaticInitializer() }

  final public var operands: OperandArray {
    let operands = bridged.getOperands()
    return OperandArray(base: operands.base, count: operands.count)
  }

  // All operands defined by the operation.
  // Returns the prefix of `operands` that does not include trailing type dependent operands.
  final public var definedOperands: OperandArray {
    let allOperands = operands
    let typeOperands = bridged.getTypeDependentOperands()
    return allOperands[0 ..< (allOperands.count - typeOperands.count)]
  }

  final public var typeDependentOperands: OperandArray {
    let allOperands = operands
    let typeOperands = bridged.getTypeDependentOperands()
    return allOperands[(allOperands.count - typeOperands.count) ..< allOperands.count]
  }

  public final func setOperand(at index : Int, to value: Value, _ context: some MutatingContext) {
    if let apply = self as? FullApplySite, apply.isCallee(operand: operands[index]) {
      context.notifyCallsChanged()
    }
    context.notifyInstructionsChanged()

    if let definingInst = value.definingInstruction {
      assert(!definingInst.isDeleted, "tried to set operand of a deleted instruction")
    }

    bridged.setOperand(index, value.bridged)
    context.notifyInstructionChanged(self)
  }

  fileprivate var resultCount: Int { 0 }
  fileprivate func getResult(index: Int) -> Value { fatalError() }

  public struct Results : RandomAccessCollection {
    fileprivate let inst: Instruction
    fileprivate let numResults: Int

    public var startIndex: Int { 0 }
    public var endIndex: Int { numResults }
    public subscript(_ index: Int) -> Value { inst.getResult(index: index) }
  }

  final public var results: Results {
    Results(inst: self, numResults: resultCount)
  }

  final public var location: Location {
    return Location(bridged: bridged.getLocation())
  }

  final public func set(location: Location, _ context: some MutatingContext) {
    bridged.setLocation(location.bridged)
    context.notifyInstructionsChanged()
  }

  public final func move(before otherInstruction: Instruction, _ context: some MutatingContext) {
    BridgedContext.moveInstructionBefore(bridged, otherInstruction.bridged)
    context.notifyInstructionsChanged()
  }

  public final func copy(before otherInstruction: Instruction, _ context: some MutatingContext) {
    BridgedContext.copyInstructionBefore(bridged, otherInstruction.bridged)
    context.notifyInstructionsChanged()
  }

  public var mayTrap: Bool { false }

  final public var mayHaveSideEffects: Bool {
    return mayTrap || mayWriteToMemory
  }

  final public var memoryEffects: SideEffects.Memory {
    switch bridged.getMemBehavior() {
    case .None:
      return SideEffects.Memory()
    case .MayRead:
      return SideEffects.Memory(read: true)
    case .MayWrite:
      return SideEffects.Memory(write: true)
    case .MayReadWrite, .MayHaveSideEffects:
      return SideEffects.Memory(read: true, write: true)
    default:
      fatalError("invalid memory behavior")
    }
  }

  final public var mayReadFromMemory: Bool { memoryEffects.read }
  final public var mayWriteToMemory: Bool { memoryEffects.write }
  final public var mayReadOrWriteMemory: Bool { memoryEffects.read || memoryEffects.write }

  public final var maySuspend: Bool {
    return bridged.maySuspend()
  }

  public final var mayRelease: Bool {
    return bridged.mayRelease()
  }

  /// True if this instruction allocates memory on the stack, e.g. an `alloc_stack`.
  public final var isAllocatingStack: Bool {
    return bridged.isAllocatingStack()
  }

  public final var isDeallocatingStack: Bool {
    return bridged.isDeallocatingStack()
  }

  public final var hasUnspecifiedSideEffects: Bool {
    return bridged.mayHaveSideEffects()
  }

  /// True if arbitrary functions may be called by this instruction.
  /// This can be either directly, e.g. by an `apply` instruction, or indirectly by destroying a value which
  /// might have a deinitializer which can call functions.
  public var mayCallFunction: Bool { false }

  public final var isDeinitBarrier: Bool {
    switch self {
    case SIL.isFullApplySite, is EndApplyInst, is AbortApplyInst, is YieldInst:
      return true

    case is LoadWeakInst, is LoadUnownedInst, is StrongCopyUnownedValueInst, is StrongCopyUnmanagedValueInst:
      // Moving a destroy over a load-weak changes its behavior, because if the object is destroyed
      // before the load-weak it yields nil.
      return true

    case is HopToExecutorInst:
      // A synchronization point.
      return true

    case let endAccess as EndAccessInst where endAccess.beginAccess.enforcement == .dynamic:
      // A deinitializer can read and write class properties, global variables or boxes - which are
      // protected by dynamic access scopes: the deinit could modify the memory which the access
      // scope is reading, or vice versa.
      return true

    case let builtin as BuiltinInst:
      // A memory accessing builtin can be an implicit load weak, a synchronization point or a
      // pointer access.
      return builtin.mayReadOrWriteMemory

    case let endBorrow as EndBorrowInst:
      // Accessing memory via an arbitrary pointer is a deinit barrier, because it may conflict
      // with a pointer access in a de-initializer.
      switch endBorrow.borrow {
      case let loadBorrow as LoadBorrowInst:
        return FindPointerOrGlobalWalker.mayAccessPointerOrGlobal(loadBorrow.address)
      default:
        return false
      }

    default:
      // Accessing memory via an arbitrary pointer or a global is a deinit barrier, because it may
      // conflict with such an access in a de-initializer.
      return mayReadOrWriteMemory &&
             operands.contains { op in
               FindPointerOrGlobalWalker.mayAccessPointerOrGlobal(op.value)
             }
    }
  }

  public final var isEndOfScopeMarker: Bool {
    switch self {
    case is EndAccessInst, is EndBorrowInst:
      return true;
    default:
      return false;
    }
  }

  /// Incidental uses are marker instructions that do not propagate
  /// their operand.
  public final var isIncidentalUse: Bool {
    switch self {
    case is DebugValueInst, is FixLifetimeInst, is EndLifetimeInst,
         is IgnoredUseInst:
      return true
    default:
      return isEndOfScopeMarker
    }
  }

  public func visitReferencedFunctions(_ cl: (Function) -> ()) {
  }

  public static func ==(lhs: Instruction, rhs: Instruction) -> Bool {
    lhs === rhs
  }

  public func isIdenticalTo(_ otherInst: Instruction) -> Bool {
    return bridged.isIdenticalTo(otherInst.bridged)
  }

  /// The raw index of this instruction in its parent block, used for ordering.
  /// Returns nil if the index has not been computed yet. Use
  /// `dominatesInBlock` for ordering comparisons instead of comparing raw indices.
  final var rawIndexInBlock: Int? {
    let idx = bridged.getRawIndexInBlock()
    return idx == 0 ? nil : idx
  }

  /// Returns true if this instruction comes before `other` in the same block.
  ///
  /// Complexity: O(1) in the common case.
  ///
  /// Each instruction carries a lazily-computed integer index.  Indices are assigned on demand
  /// by `recomputeInstructionIndices` (spaced by a stride of 8) and persist across optimization
  /// passes. When instructions are inserted or moved, the implementation tries to slot them into
  /// the gap between their neighbors, so a single insertion is still O(1). If no gap is available,
  /// the inserted instruction gets no index assigned; the next call to `dominatesInBlock` that
  /// encounters such an unassigned index triggers a full re-computation of the block, which is O(n)
  /// in the number of instructions.
  ///
  /// **Pathological case:** repeatedly inserting more than 8 instructions between the same two
  /// neighbors (exhausting the stride gap) and then calling `dominatesInBlock` on the inserted
  /// instructions will trigger O(n) re-computations each time.
  ///
  public final func strictlyDominatesInBlock(_ other: Instruction) -> Bool {
    let (idx, otherIdx) = Instruction.getListIndices(lhs: self, rhs: other)
    return idx < otherIdx
  }

  /// Like `strictlyDominatesInBlock`, but also returns true if this instruction is the asme as `other`.
  public final func dominatesInBlock(_ other: Instruction) -> Bool {
    let (idx, otherIdx) = Instruction.getListIndices(lhs: self, rhs: other)
    return idx <= otherIdx
  }

  private static func getListIndices(lhs: Instruction, rhs: Instruction) -> (Int, Int) {
    precondition(lhs.parentBlock == rhs.parentBlock)
    precondition(!lhs.isDeleted)
    precondition(!rhs.isDeleted)
    if let lhsIdx = lhs.rawIndexInBlock, let rhsIdx = rhs.rawIndexInBlock {
      return (lhsIdx, rhsIdx)
    }
    lhs.parentBlock.recomputeInstructionIndices()
    return (lhs.rawIndexInBlock!, rhs.rawIndexInBlock!)
  }

  public func hash(into hasher: inout Hasher) {
    hasher.combine(ObjectIdentifier(self))
  }

  public var bridged: BridgedInstruction {
    BridgedInstruction(SwiftObject(self))
  }
}

/// Returns `abortWalk` if the address stems from a raw pointer or a global variable.
/// We cannot simply use `AccessPath` for this because `AccessPath` looks through
/// `address_to_pointer` - `pointer_to_address` pairs.
private struct FindPointerOrGlobalWalker : AddressUseDefWalker {

  static func mayAccessPointerOrGlobal(_ value: Value) -> Bool {
    guard value.type.isAddress else {
      return false
    }
    var walker = FindPointerOrGlobalWalker()
    return walker.walkUp(address: value, path: UnusedWalkingPath()) == .abortWalk
  }

  func rootDef(address: Value, path: UnusedWalkingPath) -> WalkResult {
    let accessBase = AccessBase(baseAddress: address)
    switch accessBase {
    case .box, .stack, .class, .tail, .argument, .valueToAddress, .yield, .storeBorrow, .index:
      return .continueWalk
    case .global, .pointer, .borrowMutateAccessor, .unidentified:
      return .abortWalk
    }
  }
}

extension BridgedInstruction {
  public var instruction: Instruction { obj.getAs(Instruction.self) }
  public func getAs<T: Instruction>(_ instType: T.Type) -> T { obj.getAs(T.self) }
  public var optional: OptionalBridgedInstruction {
    OptionalBridgedInstruction(self.obj)
  }
}

extension OptionalBridgedInstruction {
  public var instruction: Instruction? { obj.getAs(Instruction.self) }

  public static var none: OptionalBridgedInstruction {
    OptionalBridgedInstruction()
  }
}

extension Optional where Wrapped == Instruction {
  public var bridged: OptionalBridgedInstruction {
    OptionalBridgedInstruction(self?.bridged.obj)
  }
}

extension Optional where Wrapped == ApplySite {
  /// Bridges an optional ApplySite to OptionalBridgedInstruction. Used by
  /// the Builder.createApply / createTryApply / createBeginApply /
  /// createPartialApply factories so they can take an optional source-apply
  /// hint for per-argument SILLocations without forcing every caller to
  /// materialize the bridged value themselves.
  public var bridged: OptionalBridgedInstruction {
    OptionalBridgedInstruction(self?.bridged.obj)
  }
}

public class SingleValueInstruction : Instruction, Value {
  final public var definingInstruction: Instruction? { self }

  fileprivate final override var resultCount: Int { 1 }
  fileprivate final override func getResult(index: Int) -> Value { self }

  public static func ==(lhs: SingleValueInstruction, rhs: SingleValueInstruction) -> Bool {
    lhs === rhs
  }

  public var isLexical: Bool { false }

  /// Replaces all uses with `replacement` and then erases the instruction.
  public final func replace(with replacement: Value, _ context: some MutatingContext) {
    uses.replaceAll(with: replacement, context)
    context.erase(instruction: self)
  }
  
  /// Replaces this instruction with an undef and erases the instruction.
  public final func replaceWithUndef(_ context: some MutatingContext) {
    replace(with: Undef.get(type: type, context), context)
  }
}

public final class MultipleValueInstructionResult : Value, Hashable {
  public var parentInstruction: MultipleValueInstruction {
    bridged.getParent().getAs(MultipleValueInstruction.self)
  }

  public var definingInstruction: Instruction? { parentInstruction }

  public var parentBlock: BasicBlock { parentInstruction.parentBlock }

  public var isLexical: Bool { false }

  public var index: Int { bridged.getIndex() }

  var bridged: BridgedMultiValueResult {
    BridgedMultiValueResult(obj: SwiftObject(self))
  }

  public static func ==(lhs: MultipleValueInstructionResult, rhs: MultipleValueInstructionResult) -> Bool {
    lhs === rhs
  }

  public func hash(into hasher: inout Hasher) {
    hasher.combine(ObjectIdentifier(self))
  }
}

extension BridgedMultiValueResult {
  var result: MultipleValueInstructionResult {
    obj.getAs(MultipleValueInstructionResult.self)
  }
}

public class MultipleValueInstruction : Instruction {
  fileprivate final override var resultCount: Int {
    bridged.MultipleValueInstruction_getNumResults()
  }
  fileprivate final override func getResult(index: Int) -> Value {
    bridged.MultipleValueInstruction_getResult(index).result
  }

  /// Replaces all uses with the result of `replacement` and then erases the instruction.
  public final func replace(with replacement: MultipleValueInstruction, _ context: some MutatingContext) {
    for (origResult, newResult) in zip(self.results, replacement.results) {
      origResult.uses.replaceAll(with: newResult, context)
    }
    context.erase(instruction: self)
  }
}

/// Instructions, which have a single operand (not including type-dependent operands).
@_semantics("fast_cast")
public protocol UnaryInstruction : Instruction {
  var operand: Operand { get }
}

extension UnaryInstruction {
  public var operand: Operand { operands[0] }
}

//===----------------------------------------------------------------------===//
//                             no-value instructions
//===----------------------------------------------------------------------===//

/// Only one of the operands may have an address type.
@_semantics("fast_cast")
public protocol StoringInstruction : Instruction {
  var operands: OperandArray { get }
}

extension StoringInstruction {
  public var sourceOperand: Operand { return operands[0] }
  public var destinationOperand: Operand { return operands[1] }
  public var source: Value { return sourceOperand.value }
  public var destination: Value { return destinationOperand.value }
}

final public class StoreInst : Instruction, StoringInstruction {
  // must match with enum class StoreOwnershipQualifier
  public enum StoreOwnership: Int {
    case unqualified = 0, initialize = 1, assign = 2, trivial = 3

    public init(for type: Type, in function: Function, initialize: Bool) {
      if function.hasOwnership {
        if type.isTrivial(in: function) {
          self = .trivial
        } else {
          self = initialize ? .initialize : .assign
        }
      } else {
        self = .unqualified
      }
    }
  }
  public var storeOwnership: StoreOwnership {
    StoreOwnership(rawValue: bridged.StoreInst_getStoreOwnership())!
  }
  public func set(ownership: StoreOwnership, _ context: some MutatingContext) {
    context.notifyInstructionsChanged()
    bridged.StoreInst_setStoreOwnership(ownership.rawValue)
    context.notifyInstructionChanged(self)
  }

  public override var mayCallFunction: Bool { storeOwnership == .assign }
}

final public class StoreWeakInst : Instruction, StoringInstruction {
  public var isInitializationOfDestination: Bool {
    bridged.StoreWeakInst_isInitializationOfDest()
  }
  public func set(isInitializationOfDestination: Bool, _ context: some MutatingContext) {
    context.notifyInstructionsChanged()
    bridged.StoreWeakInst_setIsInitializationOfDest(isInitializationOfDestination)
    context.notifyInstructionChanged(self)
  }
}

final public class StoreUnownedInst : Instruction, StoringInstruction {
  public var isInitializationOfDestination: Bool {
    bridged.StoreUnownedInst_isInitializationOfDest()
  }
  public func set(isInitializationOfDestination: Bool, _ context: some MutatingContext) {
    context.notifyInstructionsChanged()
    bridged.StoreUnownedInst_setIsInitializationOfDest(isInitializationOfDestination)
    context.notifyInstructionChanged(self)
  }
}

final public class AssignInst : Instruction, StoringInstruction {
  // must match with enum class swift::AssignOwnershipQualifier
  public enum AssignOwnership: Int {
    case unknown = 0, reassign = 1, reinitialize = 2, initialize = 3
  }

  public var assignOwnership: AssignOwnership {
    AssignOwnership(rawValue: bridged.AssignInst_getAssignOwnership())!
  }
  public func set(ownership: AssignOwnership, _ context: some MutatingContext) {
    context.notifyInstructionsChanged()
    bridged.AssignInst_setAssignOwnership(ownership.rawValue)
    context.notifyInstructionChanged(self)
  }

  public override var mayCallFunction: Bool {
    switch assignOwnership {
    case .unknown, .reassign, .reinitialize:
      true
    case .initialize:
      false
    }
  }
}

final public class AssignOrInitInst : Instruction, StoringInstruction {}

/// Instruction that copy or move from a source to destination address.
@_semantics("fast_cast")
public protocol SourceDestAddrInstruction : Instruction {
  var sourceOperand: Operand { get }
  var destinationOperand: Operand { get }
  var isTakeOfSource: Bool { get }
  var isInitializationOfDestination: Bool { get }
}

extension SourceDestAddrInstruction {
  public var sourceOperand: Operand { operands[0] }
  public var destinationOperand: Operand { operands[1] }
  public var source: Value { sourceOperand.value }
  public var destination: Value { destinationOperand.value }
}

final public class CopyAddrInst : Instruction, SourceDestAddrInstruction {
  public var isTakeOfSource: Bool {
    bridged.CopyAddrInst_isTakeOfSrc()
  }
  public func set(isTakeOfSource: Bool, _ context: some MutatingContext) {
    context.notifyInstructionsChanged()
    bridged.CopyAddrInst_setIsTakeOfSrc(isTakeOfSource)
    context.notifyInstructionChanged(self)
  }

  public var isInitializationOfDestination: Bool {
    bridged.CopyAddrInst_isInitializationOfDest()
  }
  public func set(isInitializationOfDestination: Bool, _ context: some MutatingContext) {
    context.notifyInstructionsChanged()
    bridged.CopyAddrInst_setIsInitializationOfDest(isInitializationOfDestination)
    context.notifyInstructionChanged(self)
  }
  public override var mayCallFunction: Bool { !isInitializationOfDestination }
}

final public class ExplicitCopyAddrInst : Instruction, SourceDestAddrInstruction {
  public var source: Value { return sourceOperand.value }
  public var destination: Value { return destinationOperand.value }

  public var isTakeOfSource: Bool {
    bridged.ExplicitCopyAddrInst_isTakeOfSrc()
  }
  public var isInitializationOfDestination: Bool {
    bridged.ExplicitCopyAddrInst_isInitializationOfDest()
  }
  public override var mayCallFunction: Bool { !isInitializationOfDestination }
}

final public class MarkUninitializedInst : SingleValueInstruction, UnaryInstruction {

  /// This enum captures what the mark_uninitialized instruction is designating.
  ///
  // Warning: this enum must be in sync with MarkUninitializedInst::Kind
  public enum Kind: Int {
    /// The start of a normal variable live range.
    case variable = 0

    /// "self" in a struct, enum, or root class.
    case rootSelf = 1

    /// The same as "RootSelf", but in a case where it's not really safe to treat 'self' as root
    /// because the original module might add more stored properties.
    ///
    /// This is only used for Swift 4 compatibility. In Swift 5, cross-module initializers are always delegatingSelf.
    case crossModuleRootSelf = 2

    /// "self" in a derived (non-root) class.
    case derivedSelf = 3

    /// "self" in a derived (non-root) class whose stored properties have already been initialized.
    case derivedSelfOnly = 4

    /// "self" on a struct, enum, or class in a delegating constructor (one that calls self.init).
    case delegatingSelf = 5

    /// "self" in a delegating class initializer where memory has already been allocated.
    case delegatingSelfAllocated = 6

    /// An indirectly returned result which has to be checked for initialization.
    case indirectResult = 7
  }

  public var kind: Kind { Kind(rawValue: bridged.MarkUninitializedInst_getKind())! }
}

final public class CondFailInst : Instruction, UnaryInstruction {
  public var condition: Value { operand.value }
  public override var mayTrap: Bool { true }

  public var message: StringRef { StringRef(bridged: bridged.CondFailInst_getMessage()) }
}

final public class IncrementProfilerCounterInst : Instruction {}

final public class MarkFunctionEscapeInst : Instruction {}

final public class HopToExecutorInst : Instruction, UnaryInstruction {}

final public class FixLifetimeInst : Instruction, UnaryInstruction {}

/// Marks its operand as needing a diagnostic of the given kind to be emitted by
/// a later diagnostic pass. Produces no result and does not consume its operand.
/// Only valid in Raw SIL.
final public class DiagnoseInst : Instruction, UnaryInstruction {
  // This enum's raw values must match swift::DiagnoseInst::DiagnoseKind
  public enum DiagnoseKind: Int {
    case invalid = 0

    /// The marked value is a copy that is not permitted by the language (use-after-consume, noncopyable, etc)
    case unpermittedCopy

    /// The marked address is the destination of a second initialization of immutable storage.
    case letReinit

    /// The marked address holds `self` in a derived class initializer, which may be used before `super.init`
    /// initializes its superclass part.
    case missingSuperInit
    
    /// The marked address was left partially initialized with an active
    /// deinit.
    case partiallyInitializedDeinit
  }

  public var kind: DiagnoseKind { DiagnoseKind(rawValue: bridged.Diagnose_getKind())! }
}

// See C++ VarDeclCarryingInst
@_semantics("fast_cast")
public protocol VarDeclInstruction : Instruction {
  var varDecl: VarDecl? { get }
}

/// A scoped instruction whose single result introduces a variable scope.
///
/// The scope-ending uses represent the end of the variable scope. This allows trivial 'let' variables to be treated
/// like a value with ownership. 'var' variables are primarily represented as addressable allocations via alloc_box or
/// alloc_stack, but may have redundant VariableScopeInstructions.
public enum VariableScopeInstruction {
  case beginBorrow(BeginBorrowInst)
  case moveValue(MoveValueInst)

  public init?(_ inst: Instruction?) {
    switch inst {
    case let bbi as BeginBorrowInst:
      guard bbi.isFromVarDecl else {
        return nil
      }
      self = .beginBorrow(bbi)
    case let mvi as MoveValueInst:
      guard mvi.isFromVarDecl else {
        return nil
      }
      self = .moveValue(mvi)
    default:
      return nil
    }
  }

  public var instruction: Instruction {
    switch self {
    case let .beginBorrow(bbi):
      return bbi
    case let .moveValue(mvi):
      return mvi
    }
  }

  public var scopeBegin: Value {
    instruction as! SingleValueInstruction
  }

  public var endOperands: LazyFilterSequence<UseList> {
    scopeBegin.uses.lazy.filter { $0.endsLifetime || $0.instruction is ExtendLifetimeInst }
  }

  // TODO: assert that VarDecl is valid whenever isFromVarDecl returns tyue.
  public func findVarDecl() -> VarDecl? {
    // SILGen may produce double var_decl instructions for the same variable:
    //   %box = alloc_box [var_decl] "x"
    //   begin_borrow %box [var_decl]
    //
    // Therefore, first check if begin_borrow or move_value has any debug_value users.
    if let debugVarDecl = instruction.findVarDeclFromDebugUsers() {
      return debugVarDecl
    }
    // Otherwise, assume that the var_decl is associated with its operand's var_decl.
    return instruction.operands[0].value.definingInstruction?.findVarDecl()
  }
}

extension Instruction {
  /// Find a variable declaration assoicated with this instruction.
  public func findVarDecl() -> VarDecl? {
    if let varDeclInst = self as? VarDeclInstruction {
      return varDeclInst.varDecl
    }
    if let varScopeInst = VariableScopeInstruction(self) {
      return varScopeInst.findVarDecl()
    }
    return findVarDeclFromDebugUsers()
  }

  func findVarDeclFromDebugUsers() -> VarDecl? {
    for result in results {
      if let varDecl = result.findVarDeclFromDebugUsers() {
        return varDecl
      }
    }
    return nil
  }
}

extension Value {
  public func findVarDecl() -> VarDecl? {
    if let arg = self as? Argument {
      return arg.findVarDecl()
    }
    return findVarDeclFromDebugUsers()
  }

  func findVarDeclFromDebugUsers() -> VarDecl? {
    for use in uses {
      if let debugVal = use.instruction as? DebugValueInst {
        return debugVal.varDecl
      }
    }
    return nil
  }
}

@_semantics("fast_cast")
public protocol DebugVariableInstruction : VarDeclInstruction {
  typealias DebugVariable = BridgedSILDebugVariable

  var debugVariable: DebugVariable? { get }
}

/// A meta instruction is an instruction whose location is not interesting as
/// it is impossible to set a breakpoint on it.
/// That could be because the instruction does not generate code (such as
/// `debug_value`), or because the generated code would be in the prologue
/// (`alloc_stack`).
/// When we are moving code onto an unknown instruction (such as the start of a
/// basic block), we want to ignore any meta instruction that might be there.
@_semantics("fast_cast")
public protocol MetaInstruction: Instruction {}

final public class DebugValueInst : Instruction, DebugVariableInstruction, MetaInstruction {
  public var varDecl: VarDecl? {
    bridged.DebugValue_getDecl().getAs(VarDecl.self)
  }

  // The debug variable cannot be nil for a DebugValueInst.
  public var debugVariable: DebugVariable? {
    return bridged.DebugValue_getVarInfo()
  }

  /// The type of the variable: the stored variable type, the return type of the debug
  /// reconstruction block or, otherwise, the operand type.
  public var varType: Type { bridged.DebugValue_getVarType().type }

  public var usesMoveableValueDebugInfo: Bool { bridged.DebugValue_usesMoveableValueDebugInfo() }

  public func setUsesMoveableValueDebugInfo(_ context: some MutatingContext) {
    context.notifyInstructionsChanged()
    bridged.DebugValue_setUsesMoveableValueDebugInfo()
    context.notifyInstructionChanged(self)
  }

  public var debugReconstructionBlock: BasicBlock? {
    bridged.DebugValue_getDebugReconstructionBlock().block
  }

  public func getOrCreateDebugReconstructionBlock() -> BasicBlock {
    bridged.DebugValue_getOrCreateDebugReconstructionBlock().block
  }

  /// Destroys the debug reconstruction block, leaving the operand to describe the
  /// variable directly. Only valid when the block does nothing but return its only
  /// argument, as the block's return type is what carries the variable type.
  public func clearDebugReconstructionBlock(_ context: some MutatingContext) {
    context.notifyInstructionsChanged()
    bridged.DebugValue_clearDebugReconstructionBlock()
    context.notifyInstructionChanged(self)
  }

  public func stripDeref(index: Int) { bridged.DebugValue_stripDeref(index) }
  public func prependDeref(index: Int) { bridged.DebugValue_prependDeref(index) }
  public func killOperand(index: Int, withType type: Type? = nil,
                          _ context: some MutatingContext) {
    context.notifyInstructionsChanged()
    bridged.DebugValue_killOperand(index, type?.bridged ?? BridgedType())
    context.notifyInstructionChanged(self)
  }

  /// Replaces this instruction with an equivalent one whose operand list is `values`,
  /// and returns it. The reconstruction block must already match `values`.
  /// This instruction is erased if the change can't be done in place.
  public func replaceOperands(with values: [Value], _ context: some MutatingContext) -> DebugValueInst {
    context.notifyInstructionsChanged()
    let newInst = values.withBridgedValues {
      bridged.DebugValue_replaceOperands($0)
    }.getAs(DebugValueInst.self)
    context.notifyInstructionChanged(newInst)
    return newInst
  }
}

final public class DebugStepInst : Instruction {}

final public class SpecifyTestInst : Instruction {}

final public class UnconditionalCheckedCastAddrInst : Instruction, SourceDestAddrInstruction {
  public var sourceFormalType: CanonicalType {
    CanonicalType(bridged: bridged.UnconditionalCheckedCastAddr_getSourceFormalType())
  }
  public var targetFormalType: CanonicalType {
    CanonicalType(bridged: bridged.UnconditionalCheckedCastAddr_getTargetFormalType())
  }

  public var isCopy: Bool { bridged.UnconditionalCheckedCastAddr_isCopy() }
  public var isTakeOfSource: Bool { !isCopy }
  public var isInitializationOfDestination: Bool { true }
  public override var mayTrap: Bool { true }

  public var checkedCastOptions: CheckedCastInstOptions {
     .init(storage: bridged.UnconditionalCheckedCastAddr_getCheckedCastOptions().storage)
  }
}

final public class BeginDeallocRefInst : SingleValueInstruction, UnaryInstruction {
  public var reference: Value { operands[0].value }
  public var allocation: AllocRefInstBase { operands[1].value as! AllocRefInstBase }
}

final public class EndInitLetRefInst : SingleValueInstruction, UnaryInstruction {}

final public class BindMemoryInst : SingleValueInstruction {}
final public class RebindMemoryInst : SingleValueInstruction {}

public class RefCountingInst : Instruction, UnaryInstruction {
  public var isAtomic: Bool { bridged.RefCountingInst_getIsAtomic() }

  public final func setAtomicity(isAtomic: Bool, _ context: some MutatingContext) {
    context.notifyInstructionsChanged()
    bridged.RefCountingInst_setIsAtomic(isAtomic)
    context.notifyInstructionChanged(self)
  }
}

final public class StrongRetainInst : RefCountingInst {
  public var instance: Value { operand.value }
}

final public class StrongRetainUnownedInst : RefCountingInst {}

final public class UnownedRetainInst : RefCountingInst {
  public var instance: Value { operand.value }
}

final public class RetainValueInst : RefCountingInst {
  public var value: Value { return operand.value }
}

final public class UnmanagedRetainValueInst : RefCountingInst {
  public var value: Value { return operand.value }
}

final public class RetainValueAddrInst : RefCountingInst {
}

final public class ReleaseValueAddrInst : RefCountingInst {
  public override var mayCallFunction: Bool { true }
}

final public class StrongReleaseInst : RefCountingInst {
  public var instance: Value { operand.value }
  public override var mayCallFunction: Bool { true }
}

final public class UnownedReleaseInst : RefCountingInst {
  public var instance: Value { operand.value }
}

final public class ReleaseValueInst : RefCountingInst {
  public var value: Value { return operand.value }
  public override var mayCallFunction: Bool { true }
}

final public class UnmanagedReleaseValueInst : RefCountingInst {
  public var value: Value { return operand.value }
  public override var mayCallFunction: Bool { true }
}

final public class AutoreleaseValueInst : RefCountingInst {}
final public class UnmanagedAutoreleaseValueInst : RefCountingInst {}

final public class DestroyValueInst : Instruction, UnaryInstruction {
  public var destroyedValue: Value { operand.value }

  /// True if this `destroy_value` is inside a dead-end block is only needed to formally
  /// end the lifetime of its operand.
  /// Such `destroy_value` instructions are lowered to no-ops.
  public var isDeadEnd: Bool { bridged.DestroyValueInst_isDeadEnd() }

  public override var mayCallFunction: Bool { true }
}

final public class DestroyAddrInst : Instruction, UnaryInstruction {
  public var destroyedAddress: Value { operand.value }

  public override var mayCallFunction: Bool { true }
}

final public class EndLifetimeInst : Instruction, UnaryInstruction {}

final public class ExtendLifetimeInst : Instruction, UnaryInstruction {}

final public class InjectEnumAddrInst : Instruction, UnaryInstruction, EnumInstruction {
  public var `enum`: Value { operand.value }
  public var caseIndex: Int { bridged.InjectEnumAddrInst_caseIndex() }
  public var element: EnumElementDecl { bridged.InjectEnumAddrInst_element().getAs(EnumElementDecl.self) }
}

//===----------------------------------------------------------------------===//
//                      no-value deallocation instructions
//===----------------------------------------------------------------------===//

@_semantics("fast_cast")
public protocol Deallocation : Instruction {
  var allocatedValue: Value { get }
}

extension Deallocation {
  public var allocatedValue: Value { operands[0].value }
}


final public class DeallocStackInst : Instruction, UnaryInstruction, Deallocation {}

final public class DeallocStackRefInst : Instruction, UnaryInstruction, Deallocation {
  public var allocRef: AllocRefInstBase { operand.value as! AllocRefInstBase }
}

final public class DeallocRefInst : Instruction, UnaryInstruction, Deallocation {}

final public class DeallocPartialRefInst : Instruction, Deallocation {}

final public class DeallocBoxInst : Instruction, UnaryInstruction, Deallocation {
  public var isDeadEnd: Bool { bridged.DeallocBoxInst_isDeadEnd() }
}

final public class DeallocExistentialBoxInst : Instruction, UnaryInstruction, Deallocation {}

//===----------------------------------------------------------------------===//
//                           single-value instructions
//===----------------------------------------------------------------------===//

@_semantics("fast_cast")
public protocol LoadInstruction: SingleValueInstruction {}

extension LoadInstruction {
  public var addressOperand: Operand { operands[0] }
  public var address: Value { addressOperand.value }
}

final public class LoadInst : SingleValueInstruction, LoadInstruction {
  // must match with enum class LoadOwnershipQualifier
  public enum LoadOwnership: Int {
    case unqualified = 0, take = 1, copy = 2, trivial = 3
  }
  public var loadOwnership: LoadOwnership {
    LoadOwnership(rawValue: bridged.LoadInst_getLoadOwnership())!
  }
  public func set(ownership: LoadInst.LoadOwnership, _ context: some MutatingContext) {
    context.notifyInstructionsChanged()
    bridged.LoadInst_setOwnership(ownership.rawValue)
    context.notifyInstructionChanged(self)
  }
}

final public class LoadWeakInst : SingleValueInstruction, LoadInstruction {}
final public class LoadUnownedInst : SingleValueInstruction, LoadInstruction {}

final public class BuiltinInst : SingleValueInstruction {
  public typealias ID = BridgedInstruction.BuiltinValueKind

  public var id: ID {
    return bridged.BuiltinInst_getID()
  }

  public var name: StringRef {
    return StringRef(bridged: bridged.BuiltinInst_getName())
  }

  public var intrinsicID: BridgedInstruction.IntrinsicID {
    return bridged.BuiltinInst_getIntrinsicID()
  }

  public var substitutionMap: SubstitutionMap {
    SubstitutionMap(bridged: bridged.BuiltinInst_getSubstitutionMap())
  }

  public var arguments: LazyMapSequence<OperandArray, Value> {
    operands.values
  }

  public override var mayCallFunction: Bool {
    switch id {
    case .Once, .OnFastPath, .Destroy, .DestroyArray, .DestroyTaskGroup, .DestroyDefaultActor, .Release:
      true
    default:
      false
    }
  }
}

final public class UpcastInst : SingleValueInstruction, UnaryInstruction {
  public var fromInstance: Value { operand.value }
}

final public
class UncheckedRefCastInst : SingleValueInstruction, UnaryInstruction {
  public var fromInstance: Value { operand.value }
}

final public
class UncheckedRefCastAddrInst : Instruction, SourceDestAddrInstruction {
  public var isTakeOfSource: Bool { true }
  public var isInitializationOfDestination: Bool { true }
}

final public class UncheckedAddrCastInst : SingleValueInstruction, UnaryInstruction {
  public var fromAddress: Value { operand.value }
}

final public class UncheckedTrivialBitCastInst : SingleValueInstruction, UnaryInstruction {
  public var fromValue: Value { operand.value }
}

final public class UncheckedBitwiseCastInst : SingleValueInstruction, UnaryInstruction {}
final public class UncheckedValueCastInst : SingleValueInstruction, UnaryInstruction {
  public var fromValue: Value { operand.value }
}

final public class RefToRawPointerInst : SingleValueInstruction, UnaryInstruction {}
final public class RefToUnmanagedInst : SingleValueInstruction, UnaryInstruction {}
final public class RefToUnownedInst : SingleValueInstruction, UnaryInstruction {}
final public class UnmanagedToRefInst : SingleValueInstruction, UnaryInstruction {}
final public class UnownedToRefInst : SingleValueInstruction, UnaryInstruction {}

final public
class RawPointerToRefInst : SingleValueInstruction, UnaryInstruction {
  public var pointer: Value { operand.value }

  /// If true, the resulting object is immortal and therefore doesn't need to be
  /// retained or released.
  public var isImmortal: Bool { bridged.RawPointerToRefInst_isImmortal() }

  public func set(isImmortal: Bool, _ context: some MutatingContext) {
    context.notifyInstructionsChanged()
    bridged.RawPointerToRefInst_setIsImmortal(isImmortal)
    context.notifyInstructionChanged(self)
  }
}

final public
class AddressToPointerInst : SingleValueInstruction, UnaryInstruction {
  public var address: Value { operand.value }

  public var needsStackProtection: Bool {
    bridged.AddressToPointerInst_needsStackProtection()
  }
}

final public
class PointerToAddressInst : SingleValueInstruction, UnaryInstruction {
  public var pointer: Value { operand.value }
  public var isStrict: Bool { bridged.PointerToAddressInst_isStrict() }
  public var isInvariant: Bool { bridged.PointerToAddressInst_isInvariant() }

  public var alignment: Int? {
    let maybeAlign = bridged.PointerToAddressInst_getAlignment()
    if maybeAlign == 0 {
      return nil
    }
    return Int(exactly: maybeAlign)
  }
  public func set(alignment: Int?, _ context: some MutatingContext) {
    context.notifyInstructionsChanged()
    bridged.PointerToAddressInst_setAlignment(UInt64(alignment ?? 0))
    context.notifyInstructionChanged(self)
  }
}

@_semantics("fast_cast")
public protocol IndexingInstruction: SingleValueInstruction {
  var base: Value { get }
  var index: Value { get }
}

extension IndexingInstruction {
  public var base: Value { operands[0].value }
  public var index: Value { operands[1].value }

  public var constantIndex: Int? {
    if let literal = index as? IntegerLiteralInst,
       let indexValue = literal.value
    {
      return indexValue
    }
    return nil
  }
}

final public
class IndexAddrInst : SingleValueInstruction, IndexingInstruction {
  public var needsStackProtection: Bool {
    bridged.IndexAddrInst_needsStackProtection()
  }
  /// True if this instruction projects a single array element address from an
  /// array base, as opposed to being used for general pointer arithmetic.
  /// When set, the result cannot be used to reach other array elements (e.g.
  /// by chaining `index_addr` instructions); without this flag such chaining
  /// is permitted.
  public var isProjection: Bool {
    bridged.IndexAddrInst_isProjection()
  }
}

final public class IndexRawPointerInst : SingleValueInstruction, IndexingInstruction {}

final public
class TailAddrInst : SingleValueInstruction, IndexingInstruction {}

/// An instruction that initializes an existential
@_semantics("fast_cast")
public protocol InitExistentialInstruction: Instruction {
  var conformances: ConformanceArray { get }
  var formalConcreteType: CanonicalType { get }
}

final public
class InitExistentialRefInst : SingleValueInstruction, UnaryInstruction, InitExistentialInstruction {
  public var instance: Value { operand.value }

  public var conformances: ConformanceArray {
    ConformanceArray(bridged: bridged.InitExistentialRefInst_getConformances())
  }

  public var formalConcreteType: CanonicalType {
    CanonicalType(bridged: bridged.InitExistentialRefInst_getFormalConcreteType())
  }
}

final public
class OpenExistentialRefInst : SingleValueInstruction, UnaryInstruction {
  public var existential: Value { operand.value }

  /// The generic environment that this instruction's opened archetype lives in.
  public var definedGenericEnvironment: GenericEnvironment {
    GenericEnvironment(bridged: bridged.OpenExistentialRefInst_getDefinedGenericEnvironment())
  }
}

final public
class OpenCOMExistentialInst : SingleValueInstruction, UnaryInstruction {
  public var existential: Value { operand.value }

  public var definedGenericEnvironment: GenericEnvironment {
    GenericEnvironment(bridged: bridged.OpenCOMExistentialInst_getDefinedGenericEnvironment())
  }
}

final public
class InitExistentialValueInst : SingleValueInstruction, UnaryInstruction, InitExistentialInstruction {
  public var conformances: ConformanceArray {
    ConformanceArray(bridged: bridged.InitExistentialValueInst_getConformances())
  }

  public var formalConcreteType: CanonicalType {
    CanonicalType(bridged: bridged.InitExistentialValueInst_getFormalConcreteType())
  }
}

final public
class OpenExistentialValueInst : SingleValueInstruction, UnaryInstruction {}

final public
class InitExistentialAddrInst : SingleValueInstruction, UnaryInstruction, InitExistentialInstruction {
  public var conformances: ConformanceArray {
    ConformanceArray(bridged: bridged.InitExistentialAddrInst_getConformances())
  }

  public var formalConcreteType: CanonicalType {
    CanonicalType(bridged: bridged.InitExistentialAddrInst_getFormalConcreteType())
  }
}

final public
class DeinitExistentialAddrInst : Instruction, UnaryInstruction {}

final public
class DeinitExistentialValueInst : Instruction {}

final public
class OpenExistentialAddrInst : SingleValueInstruction, UnaryInstruction {
  public var isImmutable: Bool { bridged.OpenExistentialAddr_isImmutable() }

  public func set(isImmutable: Bool, context: some MutatingContext) {
    context.notifyInstructionsChanged()
    bridged.OpenExistentialAddr_setImmutable(isImmutable)
    context.notifyInstructionChanged(self)
  }
}

final public
class OpenExistentialBoxInst : SingleValueInstruction, UnaryInstruction {}

final public
class OpenExistentialBoxValueInst : SingleValueInstruction, UnaryInstruction {}

final public
class InitExistentialMetatypeInst : SingleValueInstruction, UnaryInstruction, InitExistentialInstruction {
  public var metatype: Value { operand.value }

  public var conformances: ConformanceArray {
    ConformanceArray(bridged: bridged.InitExistentialMetatypeInst_getConformances())
  }

  public var formalConcreteType: CanonicalType {
    CanonicalType(bridged: bridged.InitExistentialMetatypeInst_getFormalConcreteType())
  }
}

final public
class OpenExistentialMetatypeInst : SingleValueInstruction, UnaryInstruction {}

final public class MetatypeInst : SingleValueInstruction {}

final public
class ValueMetatypeInst : SingleValueInstruction, UnaryInstruction {}

final public
class ExistentialMetatypeInst : SingleValueInstruction, UnaryInstruction {}

final public class ObjCProtocolInst : SingleValueInstruction {
  public var protocolDecl: ProtocolDecl {
    bridged.ObjCProtocolInst_getProtocol().getAs(ProtocolDecl.self)
  }
}

final public class TypeValueInst: SingleValueInstruction, UnaryInstruction {
  public var paramType: CanonicalType {
    CanonicalType(bridged: bridged.TypeValueInst_getParamType())
  }

  /// Returns the value of the Integer type is known and fits into an `Int`.
  public var value: Int? {
    if paramType.isInteger {
      return paramType.valueOfInteger
    }
    return nil
  }
}

public class GlobalAccessInstruction : SingleValueInstruction {
  final public var global: GlobalVariable {
    bridged.GlobalAccessInst_getGlobal().globalVar
  }
}

public class FunctionRefBaseInst : SingleValueInstruction {
  public var referencedFunction: Function {
    bridged.FunctionRefBaseInst_getReferencedFunction().function
  }

  public override func visitReferencedFunctions(_ cl: (Function) -> ()) {
    cl(referencedFunction)
  }
}

final public class FunctionRefInst : FunctionRefBaseInst {
}

final public class DynamicFunctionRefInst : FunctionRefBaseInst {
}

final public class PreviousDynamicFunctionRefInst : FunctionRefBaseInst {
}

final public class GlobalAddrInst : GlobalAccessInstruction, VarDeclInstruction {
  public var varDecl: VarDecl? {
    bridged.GlobalAddr_getDecl().getAs(VarDecl.self)
  }

  public var dependencyToken: Value? {
    operands.count == 1 ? operands[0].value : nil
  }

  public func clearToken(_ context: some MutatingContext) {
    context.notifyInstructionsChanged()
    bridged.GlobalAddrInst_clearToken()
    context.notifyInstructionChanged(self)
  }
}

final public class GlobalValueInst : GlobalAccessInstruction {
  public var isBare: Bool { bridged.GlobalValueInst_isBare() }

  public func setIsBare(_ context: some MutatingContext) {
    context.notifyInstructionsChanged()
    bridged.GlobalValueInst_setIsBare()
    context.notifyInstructionChanged(self)
  }
}

final public class BaseAddrForOffsetInst : SingleValueInstruction {}

final public class AllocGlobalInst : Instruction {
  public var global: GlobalVariable {
    bridged.AllocGlobalInst_getGlobal().globalVar
  }
}

final public class IntegerLiteralInst : SingleValueInstruction {
  public var value: Int? {
    let optionalInt = bridged.IntegerLiteralInst_getValue()
    if optionalInt.hasValue {
      return optionalInt.value
    }
    return nil
  }
}

final public class FloatLiteralInst : SingleValueInstruction {
  /// The bit pattern of the literal as an integer.
  /// Returns nil if the bit pattern does not fit in an Int (e.g. Float80).
  public var bits: Int? {
    let b = bridged.FloatLiteralInst_getBits()
    return b.hasValue ? b.value : nil
  }
}

final public class StringLiteralInst : SingleValueInstruction {
  public enum Encoding: Hashable {
    case Bytes
    case UTF8
    /// UTF-8 encoding of an Objective-C selector.
    case ObjCSelector
    case UTF8_OSLOG
  }

  public var value: StringRef { StringRef(bridged: bridged.StringLiteralInst_getValue()) }

  public var encoding: Encoding {
    switch bridged.StringLiteralInst_getEncoding() {
    case 0: return .Bytes
    case 1: return .UTF8
    case 2: return .ObjCSelector
    case 3: return .UTF8_OSLOG
    default: fatalError("invalid encoding in StringLiteralInst")
    }
  }
}

final public class HasSymbolInst : SingleValueInstruction {}

final public class TupleInst : SingleValueInstruction {}

final public class TupleExtractInst : SingleValueInstruction, UnaryInstruction  {
  public var `tuple`: Value { operand.value }
  public var fieldIndex: Int { bridged.TupleExtractInst_fieldIndex() }
}

final public
class TupleElementAddrInst : SingleValueInstruction, UnaryInstruction {
  public var `tuple`: Value { operand.value }
  public var fieldIndex: Int { bridged.TupleElementAddrInst_fieldIndex() }
}

final public class TupleAddrConstructorInst : Instruction {
  public var destinationOperand: Operand { operands[0] }

  public var isInitializationOfDestination: Bool {
    bridged.TupleAddrConstructorInst_isInitializationOfDest()
  }
  public func set(isInitializationOfDestination: Bool, _ context: some MutatingContext) {
    context.notifyInstructionsChanged()
    bridged.TupleAddrConstructorInst_setIsInitializationOfDest(isInitializationOfDestination)
    context.notifyInstructionChanged(self)
  }
}

final public class StructInst : SingleValueInstruction {
}

final public class StructExtractInst : SingleValueInstruction, UnaryInstruction {
  public var `struct`: Value { operand.value }
  public var fieldIndex: Int { bridged.StructExtractInst_fieldIndex() }
}

final public
class StructElementAddrInst : SingleValueInstruction, UnaryInstruction {
  public var `struct`: Value { operand.value }
  public var fieldIndex: Int { bridged.StructElementAddrInst_fieldIndex() }
}

@_semantics("fast_cast")
public protocol EnumInstruction : Instruction {
  var caseIndex: Int { get }
}

final public class EnumInst : SingleValueInstruction, EnumInstruction {
  public var caseIndex: Int { bridged.EnumInst_caseIndex() }

  public var operand: Operand? { operands.first }
  public var payload: Value? { operand?.value }
}

final public class UncheckedEnumDataInst : SingleValueInstruction, UnaryInstruction, EnumInstruction {
  public var `enum`: Value { operand.value }
  public var caseIndex: Int { bridged.UncheckedEnumDataInst_caseIndex() }
}

final public class InitEnumDataAddrInst : SingleValueInstruction, UnaryInstruction, EnumInstruction {
  public var `enum`: Value { operand.value }
  public var caseIndex: Int { bridged.InitEnumDataAddrInst_caseIndex() }
}

public class UncheckedEnumDataAddrInstBase : SingleValueInstruction, EnumInstruction {
  public var `enum`: Value { fatalError("implemented in subclasses") }
  public final var caseIndex: Int { bridged.UncheckedEnumDataAddrInstBase_caseIndex() }
}

final public class UncheckedTakeEnumDataAddrInst : UncheckedEnumDataAddrInstBase, UnaryInstruction {
  public override var `enum`: Value { operand.value }
}

final public class UncheckedInPlaceEnumDataAddrInst : UncheckedEnumDataAddrInstBase, UnaryInstruction {
  public override var `enum`: Value { operand.value }
}

final public class UncheckedBorrowEnumDataAddrInst : UncheckedEnumDataAddrInstBase {
  public override var `enum`: Value { operands[0].value }
  public var scratch: Value { operands[1].value }
}

final public class SelectEnumInst : SingleValueInstruction {
  public var enumOperand: Operand { operands[0] }
}

final public class RefElementAddrInst : SingleValueInstruction, UnaryInstruction, VarDeclInstruction {
  public var instance: Value { operand.value }
  public var fieldIndex: Int { bridged.RefElementAddrInst_fieldIndex() }

  public var fieldIsLet: Bool { bridged.RefElementAddrInst_fieldIsLet() }

  public var isImmutable: Bool { bridged.RefElementAddrInst_isImmutable() }

  public func set(isImmutable: Bool, _ context: some MutatingContext) {
    context.notifyInstructionsChanged()
    bridged.RefElementAddrInst_setImmutable(isImmutable)
    context.notifyInstructionChanged(self)
  }

  public var varDecl: VarDecl? {
    bridged.RefElementAddr_getDecl().getAs(VarDecl.self)
  }
}

final public class RefTailAddrInst : SingleValueInstruction, UnaryInstruction {
  public var instance: Value { operand.value }

  public var isImmutable: Bool { bridged.RefTailAddrInst_isImmutable() }
}

final public class KeyPathInst : SingleValueInstruction {
  public var substitutionMap: SubstitutionMap {
    SubstitutionMap(bridged: bridged.KeyPathInst_getSubstitutionMap())
  }

  public var hasPattern: Bool {
    bridged.KeyPathInst_hasPattern()
  }

  public var supportedInEmbeddedSwift: Bool {
    // The `EmbeddedSwiftDiagnostics` pass uses this predicate to decide
    // whether to reject a `keypath` inst with `err_embedded_swift_keypath`.
    // A pattern is supported iff IRGen can turn it into a static immortal
    // instance, so gate this on the same predicate IRGen consults.
    return staticInstanceClassType != nil
  }

  /// If this key path will be statically instantiated in Embedded Swift,
  /// returns the concrete key path class type (`KeyPath<Root, Value>` /
  /// `WritableKeyPath<Root, Value>` / `ReferenceWritableKeyPath<Root,
  /// Value>`) that IRGen will use as the object's isa.  Nil if the key path
  /// isn't statically instantiable.
  public var staticInstanceClassType: Type? {
    return bridged.KeyPathInst_getStaticInstanceClassType().typeOrNil
  }

  public override func visitReferencedFunctions(_ cl: (Function) -> ()) {
    var results = BridgedInstruction.KeyPathFunctionResults()
    for componentIdx in 0..<bridged.KeyPathInst_getNumComponents() {
      bridged.KeyPathInst_getReferencedFunctions(componentIdx, &results)
      let numFuncs = results.numFunctions
      withUnsafePointer(to: &results) {
        $0.withMemoryRebound(to: BridgedFunction.self, capacity: numFuncs) {
          let functions = UnsafeBufferPointer(start: $0, count: numFuncs)
          for idx in 0..<numFuncs {
            cl(functions[idx].function)
          }
        }
      }
    }
  }
}

final public
class UnconditionalCheckedCastInst : SingleValueInstruction, UnaryInstruction {
  public override var mayTrap: Bool { true }

  public var sourceFormalType: CanonicalType {
    CanonicalType(bridged: bridged.UnconditionalCheckedCast_getSourceFormalType())
  }
  public var targetFormalType: CanonicalType {
    CanonicalType(bridged: bridged.UnconditionalCheckedCast_getTargetFormalType())
  }

  public var checkedCastOptions: CheckedCastInstOptions {
     .init(storage: bridged.UnconditionalCheckedCast_getCheckedCastOptions().storage)
  }
}

final public
class ConvertFunctionInst : SingleValueInstruction, UnaryInstruction {
  public var fromFunction: Value { operand.value }

  /// The kind of the conversion. The raw values match `swift::ConvertFunctionInst::Kind`.
  public enum Kind: Int {
    /// An ordinary conversion between ABI-compatible function types.
    case ordinary = 0

    /// The conversion turns a non-escaping closure into an escaping function type.
    case withoutActuallyEscaping = 1

    /// The conversion turns an exactly-once function into an at-most-once function.
    case withoutActuallyDeiniting = 2
  }

  public var conversionKind: Kind { Kind(rawValue: bridged.ConvertFunctionInst_getConversionKind())! }
  public var withoutActuallyEscaping: Bool { conversionKind == .withoutActuallyEscaping }
  public var withoutActuallyDeiniting: Bool { conversionKind == .withoutActuallyDeiniting }
}

final public
class ThinToThickFunctionInst : SingleValueInstruction, UnaryInstruction {
  public var callee: Value { operand.value }

  public var referencedFunction: Function? {
    if let fri = callee as? FunctionRefInst {
      return fri.referencedFunction
    }
    return nil
  }
}

final public class ThickToObjCMetatypeInst : SingleValueInstruction {}
final public class ObjCToThickMetatypeInst : SingleValueInstruction {}

final public class CopyBlockInst : SingleValueInstruction, UnaryInstruction {}
final public class CopyBlockWithoutEscapingInst : SingleValueInstruction {}

final public
class ConvertEscapeToNoEscapeInst : SingleValueInstruction, UnaryInstruction {
  public var fromFunction: Value { operand.value }
}

final public
class ObjCExistentialMetatypeToObjectInst : SingleValueInstruction {}

final public
class ObjCMetatypeToObjectInst : SingleValueInstruction, UnaryInstruction {}

final public
class ValueToBridgeObjectInst : SingleValueInstruction, UnaryInstruction {
  public var value: Value { return operand.value }
}

final public
class GetAsyncContinuationInst : SingleValueInstruction {}

final public
class GetAsyncContinuationAddrInst : SingleValueInstruction, UnaryInstruction {}

final public class ExtractExecutorInst : SingleValueInstruction {}

public enum MarkDependenceKind: Int32 {
  case Unresolved = 0
  case Escaping = 1
  case NonEscaping = 2
}

@_semantics("fast_cast")
public protocol MarkDependenceInstruction: Instruction {
  var dependenceKind: MarkDependenceKind { get }
}

extension MarkDependenceInstruction {
  public var isNonEscaping: Bool { dependenceKind == .NonEscaping }
  public var isUnresolved: Bool { dependenceKind == .Unresolved }

  public var valueOrAddressOperand: Operand { operands[0] }
  public var valueOrAddress: Value { valueOrAddressOperand.value }
  public var baseOperand: Operand { operands[1] }
  public var base: Value { baseOperand.value }

  public func resolveToNonEscaping(_ context: some MutatingContext) {
    context.notifyInstructionsChanged()
    bridged.MarkDependenceInstruction_resolveToNonEscaping()
    context.notifyInstructionChanged(self)
  }
  public func settleToEscaping(_ context: some MutatingContext) {
    context.notifyInstructionsChanged()
    bridged.MarkDependenceInstruction_settleToEscaping()
    context.notifyInstructionChanged(self)
  }
}

final public class MarkDependenceInst : SingleValueInstruction, MarkDependenceInstruction {
  public var valueOperand: Operand { valueOrAddressOperand }
  public var value: Value { return valueOperand.value }

  public var dependenceKind: MarkDependenceKind {
    MarkDependenceKind(rawValue: bridged.MarkDependenceInst_dependenceKind().rawValue)!
  }

  public var hasScopedLifetime: Bool {
    return isNonEscaping && type.isObject && ownership == .owned && type.isEscapable(in: parentFunction)
  }
}

final public class MarkDependenceAddrInst : Instruction, MarkDependenceInstruction {
  public var addressOperand: Operand { valueOrAddressOperand }
  public var address: Value { return addressOperand.value }

  public var dependenceKind: MarkDependenceKind {
    MarkDependenceKind(rawValue: bridged.MarkDependenceAddrInst_dependenceKind().rawValue)!
  }
}

final public class RefToBridgeObjectInst : SingleValueInstruction {
  public var convertedOperand: Operand { operands[0] }
  public var maskOperand: Operand { operands[1] }
}

final public class BridgeObjectToRefInst : SingleValueInstruction, UnaryInstruction {}

final public class BridgeObjectToWordInst : SingleValueInstruction, UnaryInstruction {}

final public class BorrowedFromInst : SingleValueInstruction, BeginBorrowInstruction {
  public var borrowedValue: Value { operands[0].value }
  public var borrowedPhi: Phi { Phi(borrowedValue)! }
  public var enclosingOperands: OperandArray {
    let ops = operands
    return ops[1..<ops.count]
  }
  public var enclosingValues: LazyMapSequence<LazySequence<OperandArray>.Elements, Value> {
    enclosingOperands.values
  }

  public var scopeEndingOperands: LazyFilterSequence<UseList> { uses.endingLifetime }
}

final public class ProjectBoxInst : SingleValueInstruction, UnaryInstruction {
  public var box: Value { operand.value }
  public var fieldIndex: Int { bridged.ProjectBoxInst_fieldIndex() }
}

final public class ProjectExistentialBoxInst : SingleValueInstruction, UnaryInstruction {}

@_semantics("fast_cast")
public protocol CopyingInstruction : SingleValueInstruction, UnaryInstruction, OwnershipTransitionInstruction {}

final public class CopyValueInst : SingleValueInstruction, CopyingInstruction {
  public var fromValue: Value { operand.value }
}

final public class ExplicitCopyValueInst : SingleValueInstruction, CopyingInstruction {
  public var fromValue: Value { operand.value }
}

final public class UnownedCopyValueInst : SingleValueInstruction, CopyingInstruction {}
final public class WeakCopyValueInst : SingleValueInstruction, CopyingInstruction {}

final public class UncheckedOwnershipConversionInst : SingleValueInstruction, UnaryInstruction {}

final public class MoveValueInst : SingleValueInstruction, UnaryInstruction {
  public var fromValue: Value { operand.value }

  public override var isLexical: Bool { bridged.MoveValue_isLexical() }
  public var hasPointerEscape: Bool { bridged.MoveValue_hasPointerEscape() }
  public var isFromVarDecl: Bool { bridged.MoveValue_isFromVarDecl() }
  public var allowsDiagnostics: Bool { bridged.MoveValue_getAllowDiagnostics() }
}

final public class DropDeinitInst : SingleValueInstruction, UnaryInstruction {
  public var fromValue: Value { operand.value }
}

final public class StrongCopyUnownedValueInst : SingleValueInstruction, UnaryInstruction {}
final public class StrongCopyUnmanagedValueInst : SingleValueInstruction, UnaryInstruction  {}
final public class StrongCopyWeakValueInst : SingleValueInstruction, UnaryInstruction  {}

final public class EndCOWMutationInst : SingleValueInstruction, UnaryInstruction {
  public var instance: Value { operand.value }
  public var doKeepUnique: Bool { bridged.EndCOWMutationInst_doKeepUnique() }

  public func set(keepUnique: Bool, _ context: some MutatingContext) {
    context.notifyInstructionsChanged()
    bridged.EndCOWMutationInst_setKeepUnique(keepUnique)
    context.notifyInstructionChanged(self)
  }
}

final public class EndCOWMutationAddrInst : Instruction, UnaryInstruction {
  public var address: Value { operand.value }
}
final public class EndFormalScopeInst : Instruction, UnaryInstruction {
  public var address: Value { operand.value }
}

final public
class ClassifyBridgeObjectInst : SingleValueInstruction, UnaryInstruction {}

final public class PartialApplyInst : SingleValueInstruction, ApplySite {
  public var numArguments: Int { bridged.PartialApplyInst_numArguments() }

  /// The execution semantics of the resulting closure, such as
  /// at-most-once, or nil if it can be called any number of times.
  public var executionSemantics: ExecutionSemantics? {
    let semantics = bridged.PartialApplyInst_getExecutionSemantics()
    return semantics.hasValue ? semantics.value : nil
  }

  /// True if the resulting closure can't be copied.
  public var isNoncopyable: Bool { type.isMoveOnly }

  /// Warning: isOnStack returns false for all closures prior to ClosureLifetimeFixup, even if they capture on-stack
  /// addresses and need to be diagnosed as non-escaping closures. Use mayEscape to determine whether a closure is
  /// non-escaping prior to ClosureLifetimeFixup.
  public var isOnStack: Bool { bridged.PartialApplyInst_isOnStack() }

  // Warning: ClosureLifetimeFixup does not promote all non-escaping closures to on-stack. When that promotion fails, it
  // creates a fake destroy of the closure after the captured values that the closure depends on. This is invalid OSSA,
  // so OSSA utilities need to bail-out when isOnStack is false even if hasNoescapeCapture is true to avoid encoutering
  // an invalid nested lifetime.
  public var mayEscape: Bool { !isOnStack && !hasNoescapeCapture }

  /// True if this closure captures anything nonescaping.
  public var hasNoescapeCapture: Bool {
    if operandConventions.contains(.indirectInoutAliasable) {
      return true
    }
    return arguments.contains { $0.type.containsNoEscapeFunction }
  }

  public var hasUnknownResultIsolation: Bool { bridged.PartialApplyInst_hasUnknownResultIsolation() }
  public var unappliedArgumentCount: Int { bridged.PartialApply_getCalleeArgIndexOfFirstAppliedArg() }
  public var calleeConvention: ArgumentConvention { type.calleeConvention }

  /// True if this `partial_apply [on_stack]` follows proper stack allocation nesting rules.
  /// When true, the closure and its corresponding destroy instructions must be properly nested
  /// with respect to other stack operations, similar to `alloc_stack`/`dealloc_stack` pairs.
  public var isNested: Bool { bridged.PartialApplyInst_isStackAllocationNested() }

  public func set(isNested: Bool, _ context: some MutatingContext) {
    context.notifyInstructionsChanged()
    bridged.PartialApplyInst_setStackAllocationIsNested(isNested)
  }
}

final public class ApplyInst : SingleValueInstruction, FullApplySite {
  public var numArguments: Int { bridged.ApplyInst_numArguments() }

  public var singleDirectResult: Value? { self }
  public var singleDirectErrorResult: Value? { nil }

  public var isNonThrowing: Bool { bridged.ApplyInst_getNonThrowing() }
  public var isNonAsync: Bool { bridged.ApplyInst_getNonAsync() }

  public typealias SpecializationInfo = BridgedGenericSpecializationInformation

  public var specializationInfo: SpecializationInfo { bridged.ApplyInst_getSpecializationInfo() }

  public override var mayCallFunction: Bool { true }

  /// A non-trivial object typed self of a borrow accessor with guaranteed result.
  public var selfObjectOfGuaranteedBorrowAccessorResult: Operand? {
    guard hasGuaranteedResult, !type.isTrivial(in: parentFunction),
          let selfOperand = selfArgumentOperand, !selfOperand.value.type.isAddress else {
      return nil
    }
    return selfOperand
  }

  /// A non-trivial address typed self of a borrow accessor with guaranteed result.
  public var selfAddressOfGuaranteedBorrowAccessorResult: Value? {
    guard hasGuaranteedResult, !type.isTrivial(in: parentFunction),
          let selfAddress = selfArgument, selfAddress.type.isAddress else {
      return nil
    }
    return selfAddress
  }

  /// The self of a borrow or mutate accessor with an address result.
  public var selfOfBorrowMutateAccessorAddressResult: Value? {
    guard functionConvention.hasAddressResult else {
      return nil
    }
    return selfArgument
  }

  /// The address-typed self of a borrow or mutate accessor with an address result.
  public var selfAddressOfBorrowMutateAccessorAddressResult: Value? {
    guard functionConvention.hasAddressResult,
          let selfAddress = selfArgument, selfAddress.type.isAddress else {
      return nil
    }
    return selfAddress
  }

  /// The object-typed self of a borrow or mutate accessor with an address result.
  public var selfObjectOfBorrowMutateAccessorAddressResult: Value? {
    guard functionConvention.hasAddressResult,
          let selfObject = selfArgument, !selfObject.type.isAddress else {
      return nil
    }
    return selfObject
  }
}

final public class FunctionExtractIsolationInst : SingleValueInstruction {}

final public class ClassMethodInst : SingleValueInstruction, UnaryInstruction {
  public var member: DeclRef { DeclRef(bridged: bridged.ClassMethodInst_getMember()) }
}

final public class SuperMethodInst : SingleValueInstruction, UnaryInstruction {}

final public class ObjCMethodInst : SingleValueInstruction, UnaryInstruction {}

final public class COMMethodInst : SingleValueInstruction, UnaryInstruction {}

final public class ObjCSuperMethodInst : SingleValueInstruction, UnaryInstruction {}

final public class WitnessMethodInst : SingleValueInstruction {
  public var member: DeclRef { DeclRef(bridged: bridged.WitnessMethodInst_getMember()) }
  public var lookupType: CanonicalType { CanonicalType(bridged: bridged.WitnessMethodInst_getLookupType()) }
  public var lookupProtocol: ProtocolDecl { bridged.WitnessMethodInst_getLookupProtocol().getAs(ProtocolDecl.self) }
  public var conformance: Conformance { Conformance(bridged: bridged.WitnessMethodInst_getConformance()) }
}

final public class IsUniqueInst : SingleValueInstruction, UnaryInstruction {}

final public class DestroyNotEscapedClosureInst : SingleValueInstruction, UnaryInstruction {}

final public class MarkUnresolvedNonCopyableValueInst: SingleValueInstruction, UnaryInstruction {
  // The raw values must match swift::MarkUnresolvedNonCopyableValueInst::CheckKind
  public enum CheckKind: Int {
    case invalid = 0

    /// A signal to the move only checker to perform checking that allows for
    /// this value to be consumed along its boundary (in the case of let/var
    /// semantics) and also written over in the case of var semantics. NOTE: Of
    /// course this still implies the value cannot be copied and can be consumed
    /// only once along all program paths.
    case consumableAndAssignable

    /// A signal to the move only checker to perform no consume or assign
    /// checking. This forces the result of this instruction owned value to
    /// never be consumed (for let/var semantics) or assigned over (for var
    /// semantics). Of course, we still allow for non-consuming uses.
    case noConsumeOrAssign

    /// A signal to the move checker that the given value cannot be consumed,
    /// but is allowed to be assigned over. This is used for situations like
    /// global_addr/ref_element_addr/closure escape where we do not want to
    /// allow for the user to take the value (leaving the memory in an
    /// uninitialized state), but we are ok with the user assigning a new value,
    /// completely assigning over the value at once.
    case assignableButNotConsumable

    /// A signal to the move checker that the given value cannot be consumed or
    /// assigned, but is allowed to be initialized. This is used for situations
    /// like class initializers.
    case initableButNotConsumable
  }

  var checkKind: CheckKind { CheckKind(rawValue: bridged.MarkUnresolvedNonCopyableValue_getCheckKind())! }
  var isStrict: Bool { bridged.MarkUnresolvedNonCopyableValue_isStrict() }
}

final public class MarkUnresolvedReferenceBindingInst : SingleValueInstruction {}

final public class MarkUnresolvedMoveAddrInst : Instruction, SourceDestAddrInstruction {
  public var isTakeOfSource: Bool { true }
  public var isInitializationOfDestination: Bool { true }
}

final public class CopyableToMoveOnlyWrapperValueInst: SingleValueInstruction, UnaryInstruction {}

final public class MoveOnlyWrapperToCopyableValueInst: SingleValueInstruction, UnaryInstruction {}

final public class MoveOnlyWrapperToCopyableBoxInst: SingleValueInstruction, UnaryInstruction {}

final public class CopyableToMoveOnlyWrapperAddrInst
  : SingleValueInstruction, UnaryInstruction {}

final public class MoveOnlyWrapperToCopyableAddrInst
  : SingleValueInstruction, UnaryInstruction {}

final public class ValueToAddressInst
  : SingleValueInstruction, UnaryInstruction {}

final public class UncheckedOwnershipInst: SingleValueInstruction, UnaryInstruction {}

final public class ObjectInst : SingleValueInstruction {
  public var baseOperands: OperandArray {
    operands[0..<bridged.ObjectInst_getNumBaseElements()]
  }

  public var tailOperands: OperandArray {
    let ops = operands
    return ops[bridged.ObjectInst_getNumBaseElements()..<ops.endIndex]
  }
}

final public class VectorInst : SingleValueInstruction {
}

final public class VectorBaseAddrInst : SingleValueInstruction, UnaryInstruction {
  public var vector: Value { operand.value }
}

public enum DifferentiableFunctionTypeComponent: Int {
  case original = 0
  case jvp = 1
  case vjp = 2
}

final public class DifferentiableFunctionInst: SingleValueInstruction {
  public func getExtractee(extractee: DifferentiableFunctionTypeComponent) -> Value? {
    if bridged.DifferentiableFunctionInst_hasExtractee(extractee.rawValue) {
      return bridged.DifferentiableFunctionInst_getExtractee(extractee.rawValue).value
    }
    return nil
  }
}

final public class LinearFunctionInst: SingleValueInstruction {}

final public class DifferentiableFunctionExtractInst: SingleValueInstruction {
  public var extractee: DifferentiableFunctionTypeComponent {
    DifferentiableFunctionTypeComponent(rawValue: bridged.DifferentiableFunctionExtractInst_getExtractee())!
  }
}

final public class LinearFunctionExtractInst: SingleValueInstruction {}
final public class DifferentiabilityWitnessFunctionInst: SingleValueInstruction {}

final public class ProjectBlockStorageInst: SingleValueInstruction, UnaryInstruction {}

final public class InitBlockStorageHeaderInst: SingleValueInstruction {}

//===----------------------------------------------------------------------===//
//                      single-value allocation instructions
//===----------------------------------------------------------------------===//

@_semantics("fast_cast")
public protocol Allocation : SingleValueInstruction { }

final public class AllocStackInst : SingleValueInstruction, Allocation, DebugVariableInstruction, MetaInstruction {
  public var hasDynamicLifetime: Bool { bridged.AllocStackInst_hasDynamicLifetime() }

  public func setDynamicLifetime(_ context: some MutatingContext) {
    context.notifyInstructionsChanged()
    bridged.AllocStackInst_setDynamicLifetime()
    context.notifyInstructionChanged(self)
  }
  public var isFromVarDecl: Bool { bridged.AllocStackInst_isFromVarDecl() }
  public var usesMoveableValueDebugInfo: Bool { bridged.AllocStackInst_usesMoveableValueDebugInfo() }

  public func invalidateVarInfo(_ context: some MutatingContext) {
    context.notifyInstructionsChanged()
    bridged.AllocStackInst_invalidateVarInfo()
    context.notifyInstructionChanged(self)
  }
  public override var isLexical: Bool { bridged.AllocStackInst_isLexical() }

  public var varDecl: VarDecl? {
    bridged.AllocStack_getDecl().getAs(VarDecl.self)
  }

  public var debugVariable: DebugVariable? {
    return bridged.AllocStack_hasVarInfo() ? bridged.AllocStack_getVarInfo() : nil
  }

  public var deallocations: LazyMapSequence<LazyFilterSequence<UseList>, DeallocStackInst> {
    uses.users(ofType: DeallocStackInst.self)
  }
}

public class AllocRefInstBase : SingleValueInstruction, Allocation {
  final public var isObjC: Bool { bridged.AllocRefInstBase_isObjc() }

  final public var canAllocOnStack: Bool {
    bridged.AllocRefInstBase_canAllocOnStack()
  }

  public final func setIsStackAllocatable(_ context: some MutatingContext) {
    context.notifyInstructionsChanged()
    bridged.AllocRefInstBase_setIsStackAllocatable()
    context.notifyInstructionChanged(self)
  }

  public final var isStackAllocationNested: Bool {
    bridged.AllocRefInstBase_isStackAllocationNested();
  }

  public final func setStackAllocationNested(_ isNested: Bool,
                                             _ context: some MutatingContext) {
    context.notifyInstructionsChanged()
    bridged.AllocRefInstBase_setStackAllocationIsNested(isNested)
    context.notifyInstructionChanged(self)
  }

  final public var tailAllocatedCounts: OperandArray {
    let numTailTypes = bridged.AllocRefInstBase_getNumTailTypes()
    return operands[0..<numTailTypes]
  }

  final public var tailAllocatedTypes: TypeArray {
    TypeArray(bridged: bridged.AllocRefInstBase_getTailAllocatedTypes())
  }
}

final public class AllocRefInst : AllocRefInstBase {
  public var isBare: Bool { bridged.AllocRefInst_isBare() }

  public func setIsBare(_ context: some MutatingContext) {
    context.notifyInstructionsChanged()
    bridged.AllocRefInst_setIsBare()
    context.notifyInstructionChanged(self)
  }
}

final public class AllocRefDynamicInst : AllocRefInstBase {
  public var isDynamicTypeDeinitAndSizeKnownEquivalentToBaseType: Bool {
    bridged.AllocRefDynamicInst_isDynamicTypeDeinitAndSizeKnownEquivalentToBaseType()
  }

  public var metatypeOperand: Operand {
    let numTailTypes = bridged.AllocRefInstBase_getNumTailTypes()
    return operands[numTailTypes]
  }
}

final public class AllocBoxInst : SingleValueInstruction, Allocation, DebugVariableInstruction {

  public var varDecl: VarDecl? {
    bridged.AllocBox_getDecl().getAs(VarDecl.self)
  }

  public var debugVariable: DebugVariable? {
    return bridged.AllocBox_hasVarInfo() ? bridged.AllocBox_getVarInfo() : nil
  }

  public var usesMoveableValueDebugInfo: Bool { bridged.AllocBoxInst_usesMoveableValueDebugInfo() }

  public func invalidateVarInfo(_ context: some MutatingContext) {
    context.notifyInstructionsChanged()
    bridged.AllocBoxInst_invalidateVarInfo()
    context.notifyInstructionChanged(self)
  }

  public var hasDynamicLifetime: Bool { bridged.AllocBoxInst_hasDynamicLifetime() }

  public func setDynamicLifetime(_ context: some MutatingContext) {
    context.notifyInstructionsChanged()
    bridged.AllocBoxInst_setDynamicLifetime()
    context.notifyInstructionChanged(self)
  }
}

final public class AllocExistentialBoxInst : SingleValueInstruction, Allocation {
  public var existentialType: Type {
    results[0].type
  }

  public var formalConcreteType: CanonicalType {
    CanonicalType(bridged: bridged.AllocExistentialBoxInst_getFormalConcreteType())
  }

  public var conformances: ConformanceArray {
    ConformanceArray(bridged: bridged.AllocExistentialBoxInst_getConformances())
  }

}

//===----------------------------------------------------------------------===//
//                           scoped instructions
//===----------------------------------------------------------------------===//

/// An instruction whose side effects extend across a scope including other instructions. These are always paired with a
/// scope ending instruction such as `begin_access` (ending with `end_access`) and `begin_borrow` (ending with
/// `end_borrow`).
@_semantics("fast_cast")
public protocol ScopedInstruction: Instruction {
  var scopeEndingOperands: LazyFilterSequence<UseList> { get }

  var endInstructions: EndInstructions { get }
}

extension Instruction {
  /// Return the sequence of use points of any instruction.
  public var endInstructions: EndInstructions {
    if let scopedInst = self as? ScopedInstruction {
      return .scoped(scopedInst.scopeEndingOperands.users)
    }
    return .single(self)
  }
}

/// Single-value instructions beginning a borrow-scope which end with an `end_borrow` or a branch to a re-borrow phi.
/// See also `BeginBorrowValue` which represents all kind of `Value`s which begin a borrow scope.
@_semantics("fast_cast")
public protocol BeginBorrowInstruction : SingleValueInstruction, ScopedInstruction {
}

final public class EndBorrowInst : Instruction, UnaryInstruction {
  public var borrow: Value { operand.value }
}

final public class BeginBorrowInst : SingleValueInstruction, UnaryInstruction, BeginBorrowInstruction {
  public var borrowedValue: Value { operand.value }

  public override var isLexical: Bool { bridged.BeginBorrow_isLexical() }
  public var hasPointerEscape: Bool { bridged.BeginBorrow_hasPointerEscape() }
  public var isFromVarDecl: Bool { bridged.BeginBorrow_isFromVarDecl() }

  public var scopeEndingOperands: LazyFilterSequence<UseList> { uses.endingLifetime }
}

final public class LoadBorrowInst : SingleValueInstruction, LoadInstruction, BeginBorrowInstruction {

  /// The optional value hint.
  ///
  /// If not nil, the loaded value is exactly the value of the value hint.
  /// This is used if the `load_borrow` cannot be replaced by the value hint in OSSA because it would violate
  /// ownership rules, e.g. if the value hint is consumed (e.g. by a `store`) before the `load_borrow`.
  /// The value hint is not an ownership use, i.e. it does not need to be alive at the `load_borrow`.
  public var valueHint: Value? { operands.count == 2 ? operands[1].value : nil }

  /// Sets the value hint, which must have the same type as the `load_borrow`.
  /// The caller is responsible that the loaded value is exactly the value of `valueHint`.
  public func set(valueHint: Value, _ context: some MutatingContext) {
    context.notifyInstructionsChanged()
    bridged.LoadBorrow_setValueHint(valueHint.bridged)
    context.notifyInstructionChanged(self)
  }

  // True if the invariants on `load_borrow` have not been checked and should not be strictly enforced.
  //
  // This can only occur during raw SIL before move-only checking occurs. Developers can write incorrect
  // code using noncopyable types that consumes or mutates a memory location while that location is borrowed,
  // but the move-only checker must diagnose those problems before canonical SIL is formed.
  public var isUnchecked: Bool { bridged.LoadBorrowInst_isUnchecked() }

  public func set(isUnchecked: Bool, _ context: some MutatingContext) {
    context.notifyInstructionsChanged()
    bridged.LoadBorrowInst_setUnchecked(isUnchecked)
    context.notifyInstructionChanged(self)
  }

  public var scopeEndingOperands: LazyFilterSequence<UseList> { uses.endingLifetime }
}

final public class StoreBorrowInst : SingleValueInstruction, StoringInstruction, BeginBorrowInstruction {
  public var allocStack: AllocStackInst {
    var dest = destination
    if let mark = dest as? MarkUnresolvedNonCopyableValueInst {
      dest = mark.operand.value
    }
    return dest as! AllocStackInst
  }

  public var scopeEndingOperands: LazyFilterSequence<UseList> {
    return self.uses.lazy.filter { $0.instruction is EndBorrowInst }
  }

  public var endBorrows: LazyMapSequence<LazyFilterSequence<UseList>, EndBorrowInst> {
    // A `store_borrow` is an address value.
    // Only `end_borrow`s (with this address operand) can end such a borrow scope.
    uses.users(ofType: EndBorrowInst.self)
  }
}

final public class BeginAccessInst : SingleValueInstruction, UnaryInstruction {
  // The raw values must match SILAccessKind.
  public enum AccessKind: Int {
    case `init` = 0
    case read = 1
    case modify = 2
    case `deinit` = 3

    public func conflicts(with other: AccessKind) -> Bool {
      return self != .read || other != .read
    }
  }

  public var accessKind: AccessKind {
    AccessKind(rawValue: bridged.BeginAccessInst_getAccessKind())!
  }
  public func set(accessKind: AccessKind, context: some MutatingContext) {
    context.notifyInstructionsChanged()
    bridged.BeginAccess_setAccessKind(accessKind.rawValue)
    context.notifyInstructionChanged(self)
  }

  /// True if the access scope forbids mutating the memory.
  public var isReadOnly: Bool {
    switch accessKind {
    case .modify, .deinit:
      return false
    case .read, .`init`:
      return true
    }
  }

  // The raw values must match SILAccessEnforcement.
  public enum Enforcement: Int {
    /// The access's enforcement has not yet been determined.
    case unknown = 0

    /// The access is statically known to not conflict with other accesses.
    case `static` = 1

    /// The access is not statically known to not conflict with anything and must be dynamically checked.
    case dynamic = 2

    /// The access is not statically known to not conflict with anything but dynamic checking should
    /// be suppressed, leaving it undefined behavior.
    case unsafe = 3

    /// Access to pointers that are signed via pointer authentication.
    case signed = 4
  }
  public var enforcement: Enforcement {
    Enforcement(rawValue: bridged.BeginAccessInst_getEnforcement())!
  }
  public func set(enforcement: Enforcement, context: some MutatingContext) {
    context.notifyInstructionsChanged()
    bridged.BeginAccess_setEnforcement(enforcement.rawValue)
    context.notifyInstructionChanged(self)
  }

  public var isStatic: Bool { bridged.BeginAccessInst_isStatic() }
  public var isUnsafe: Bool { bridged.BeginAccessInst_isUnsafe() }

  public var address: Value { operand.value }

  public typealias EndAccessInstructions = LazyMapSequence<LazyFilterSequence<UseList>, EndAccessInst>

  public var endAccessInstructions: EndAccessInstructions {
    scopeEndingOperands.map { $0.instruction as! EndAccessInst }
  }
}

final public class EndAccessInst : Instruction, UnaryInstruction {
  public var beginAccess: BeginAccessInst {
    return operand.value as! BeginAccessInst
  }
}

extension BeginAccessInst : ScopedInstruction {
  public var scopeEndingOperands: LazyFilterSequence<UseList> {
    return uses.lazy.filter { $0.instruction is EndAccessInst }
  }
}

// Unpaired accesses do not have a static scope, are generally unsupported by the optimizer, and should be avoided.
final public class BeginUnpairedAccessInst : Instruction {}

final public class EndUnpairedAccessInst : Instruction {}


/// A begin_apply or a try_begin_apply.
public protocol CoroutineApplySite : FullApplySite {
  var isCalleeAllocated: Bool { get }

  /// The token, which is used by the end_apply, abort_apply or end_borrow that ends the coroutine.
  var token: Value { get }

  /// The callee-allocated coroutine frame, which must be deallocated after the coroutine ends.
  var calleeAllocation: Value? { get }
}

extension CoroutineApplySite {
  public var endApplyUses: LazyFilterSequence<UseList> {
    token.uses.lazy.filter { $0.isScopeEndingUse }
  }

  /// The yielded values of a begin_apply or a try_begin_apply.
  public var yieldedValues: SingleInlineArray<Value> {
    var values = SingleInlineArray<Value>()
    if let beginApply = self as? BeginApplyInst {
      beginApply.yieldedValues.forEach { values.push($0) }
    } else if let tryBeginApply = self as? TryBeginApplyInst {
      tryBeginApply.yieldedValues.forEach { values.push($0) }
    }
    return values
  }

  /// The block in which the coroutine is suspended: the parent block of a begin_apply, or the normal block of a
  /// try_begin_apply.
  public var suspendedBlock: BasicBlock {
    if let tryBeginApply = self as? TryBeginApplyInst {
      return tryBeginApply.normalBlock
    }
    return parentBlock
  }
}

final public class BeginApplyInst : MultipleValueInstruction, FullApplySite, CoroutineApplySite {
  public var numArguments: Int { bridged.BeginApplyInst_numArguments() }
  public var isCalleeAllocated: Bool { bridged.BeginApplyInst_isCalleeAllocated() }

  public var singleDirectResult: Value? { nil }
  public var singleDirectErrorResult: Value? { nil }

  public var token: Value { getResult(index: resultCount - (isCalleeAllocated ? 2 : 1)) }

  /// The callee-allocated coroutine frame, which must be deallocated after the coroutine ends.
  public var calleeAllocation: Value? { isCalleeAllocated ? getResult(index: resultCount - 1) : nil }

  public var yieldedValues: Results {
    Results(inst: self, numResults: resultCount - (isCalleeAllocated ? 2 : 1))
  }

  public var isNonThrowing: Bool { bridged.BeginApplyInst_getNonThrowing() }
  public var isNonAsync: Bool { bridged.BeginApplyInst_getNonAsync() }

  public override var mayCallFunction: Bool { true }
}

final public class EndApplyInst : SingleValueInstruction, UnaryInstruction {
  public var token: Value { operand.value }
  public var beginApply: any CoroutineApplySite { token.coroutineApplySite! }

  public override var mayCallFunction: Bool { true }
}

final public class AbortApplyInst : Instruction, UnaryInstruction {
  public var token: MultipleValueInstructionResult { operand.value as! MultipleValueInstructionResult }
  public var beginApply: BeginApplyInst { token.parentInstruction as! BeginApplyInst }
}

extension Value {
  /// The begin_apply or try_begin_apply that produces this value as a yield, token or callee allocation.
  public var coroutineApplySite: (any CoroutineApplySite)? {
    switch definingInstructionOrTerminator {
    case let beginApply as BeginApplyInst:
      return beginApply
    case let tryBeginApply as TryBeginApplyInst where parentBlock == tryBeginApply.normalBlock:
      return tryBeginApply
    default:
      return nil
    }
  }
}

/// An address yielded by a begin_apply or a try_begin_apply.
public struct YieldedAddress : Hashable {
  public let value: Value
  private let index: Int

  public init?(_ value: Value) {
    guard value.type.isAddress else {
      return nil
    }
    switch value {
    case let result as MultipleValueInstructionResult:
      guard let beginApply = result.parentInstruction as? BeginApplyInst,
            result.index < beginApply.yieldedValues.count else {
        return nil
      }
      self.index = result.index
    case let arg as Argument:
      guard let tryBeginApply = arg.coroutineApplySite as? TryBeginApplyInst,
            arg.index < tryBeginApply.yieldedValues.count else {
        return nil
      }
      self.index = arg.index
    default:
      return nil
    }
    self.value = value
  }

  public var coroutine: any CoroutineApplySite { value.coroutineApplySite! }

  public var convention: ArgumentConvention { coroutine.yieldConventions[index] }

  public static func ==(lhs: YieldedAddress, rhs: YieldedAddress) -> Bool {
    lhs.value == rhs.value
  }

  public func hash(into hasher: inout Hasher) {
    hasher.combine(value.hashable)
  }
}

extension BeginApplyInst : ScopedInstruction {
  public var scopeEndingOperands: LazyFilterSequence<UseList> {
    return token.uses.lazy.filter { $0.isScopeEndingUse }
  }
}

/// A sequence representing the use points of an instruction for the purpose of liveness and the general
/// nesting of scopes.
///
/// Abstracts over simple single-use instructions vs. an instruction that is always paired with scope ending
/// instructions that denote the end of the scoped operation.
public enum EndInstructions: CollectionLikeSequence {
  public typealias EndScopedInstructions = LazyMapSequence<LazyFilterSequence<UseList>, Instruction>

  case single(Instruction)
  case scoped(EndScopedInstructions)

  public enum Iterator : IteratorProtocol {
    case single(Instruction?)
    case scoped(EndScopedInstructions.Iterator)

    public mutating func next() -> Instruction? {
      switch self {
      case let .single(inst):
        if let result = inst {
          self = .single(nil)
          return result
        }
        return nil
      case var .scoped(iter):
        let result = iter.next()
        self = .scoped(iter)
        return result
      }
    }
  }

  public func makeIterator() -> Iterator {
    switch self {
    case let .single(inst):
      return .single(inst)
    case let .scoped(endScoped):
      return .scoped(endScoped.makeIterator())
    }
  }
}

//===----------------------------------------------------------------------===//
//                            multi-value instructions
//===----------------------------------------------------------------------===//

final public class BeginCOWMutationInst : MultipleValueInstruction, UnaryInstruction {
  public var instance: Value { operand.value }
  public var uniquenessResult: Value { return getResult(index: 0) }
  public var instanceResult: Value { return getResult(index: 1) }
}

final public class DestructureStructInst : MultipleValueInstruction, UnaryInstruction {
  public var `struct`: Value { operand.value }
}

final public class DestructureTupleInst : MultipleValueInstruction, UnaryInstruction {
  public var `tuple`: Value { operand.value }
}

//===----------------------------------------------------------------------===//
//                           parameter pack instructions
//===----------------------------------------------------------------------===//

final public class AllocPackInst : SingleValueInstruction, Allocation {
  public var packType: CanonicalType {
    CanonicalType(bridged: bridged.AllocPackInst_getPackType())
  }
}
final public class AllocPackMetadataInst : SingleValueInstruction, Allocation {}

final public class DeallocPackInst : Instruction, UnaryInstruction, Deallocation {}
final public class DeallocPackMetadataInst : Instruction, Deallocation {}

final public class OpenPackElementInst : SingleValueInstruction {
  public var openedGenericEnvironment: GenericEnvironment {
    GenericEnvironment(bridged: bridged.OpenPackElementInst_getOpenedGenericEnvironment())
  }
  public var elementArchetypeSubstitutionMap: SubstitutionMap? {
    let map = SubstitutionMap(
      bridged: bridged.OpenPackElementInst_tryGetElementArchetypeSubstitutionMap())
    if map.isEmpty {
      return nil
    }
    return map
  }
}
final public class PackLengthInst : SingleValueInstruction {
  public var packType: CanonicalType {
    CanonicalType(bridged: bridged.PackLengthInst_getPackType())
  }
}

@_semantics("fast_cast")
public protocol AnyPackIndexInst : SingleValueInstruction {
  var indexedPackType: CanonicalType { get }
  // The structural index of the accessed component within the pack, if it is
  // statically known.
  var structuralIndex: Int? { get }
}

extension AnyPackIndexInst {
  public var indexedPackType: CanonicalType {
    CanonicalType(bridged: bridged.AnyPackIndexInst_getIndexedPackType())
  }
}

final public class DynamicPackIndexInst : SingleValueInstruction, UnaryInstruction, AnyPackIndexInst {
  public var structuralIndex: Int? {
    // If the dynamic index is statically known, and the indexed pack has a
    // prefix of non-pack-expansion elements up to and including the dynamic
    // index, then the dynamic index is equivalent to a structural index with
    // the same value.
    guard let index = (operand.value as? IntegerLiteralInst)?.value
    else {
      return nil
    }

    let elements = indexedPackType.rawType.elementTypesOfPackType
    guard index < elements.count,
          elements[...index].allSatisfy({ !$0.isPackExpansion })
    else {
      return nil
    }

    return index
  }
}

final public class PackPackIndexInst : SingleValueInstruction, UnaryInstruction, AnyPackIndexInst {
  public var componentStartIndex: Int {
    Int(bridged.PackPackIndexInst_getComponentStartIndex())
  }
  public var componentEndIndex: Int {
    Int(bridged.PackPackIndexInst_getComponentEndIndex())
  }
  public var sliceIndexOperand: AnyPackIndexInst {
    operand.value as! AnyPackIndexInst
  }
  public var structuralIndex: Int? {
    if let staticSliceIndex = sliceIndexOperand.structuralIndex {
      // This instruction produces a dynamic index into a slice of the operand
      // pack, which starts at componentStartIndex.
      return componentStartIndex + staticSliceIndex
    }
    return nil
  }
}

final public class ScalarPackIndexInst : SingleValueInstruction, AnyPackIndexInst {
  public var componentIndex: Int {
    Int(bridged.ScalarPackIndexInst_getComponentIndex())
  }
  public var structuralIndex: Int? {
    componentIndex
  }
}

final public class TuplePackExtractInst: SingleValueInstruction {
  public var indexOperand: Operand { operands[0] }
  public var tupleOperand: Operand { operands[1] }
}

final public class TuplePackElementAddrInst: SingleValueInstruction {
  public var indexOperand: Operand { operands[0] }
  public var tupleOperand: Operand { operands[1] }
}

final public class PackElementGetInst: SingleValueInstruction {
  public var indexOperand: Operand { operands[0] }
  public var packOperand: Operand { operands[1] }
}

final public class PackElementSetInst: Instruction {
  public var valueOperand: Operand { operands[0] }
  public var indexOperand: Operand { operands[1] }
  public var packOperand: Operand { operands[2] }
}

//===----------------------------------------------------------------------===//
//                            terminator instructions
//===----------------------------------------------------------------------===//

public class TermInst : Instruction {
  final public var successors: SuccessorArray {
    let succArray = bridged.TermInst_getSuccessors()
    return SuccessorArray(base: succArray.base, count: succArray.count)
  }

  public var isFunctionExiting: Bool { false }

  public final func replaceBranchTarget(from fromBlock: BasicBlock, to toBlock: BasicBlock, _ context: some MutatingContext) {
    context.notifyBranchesChanged()
    bridged.TermInst_replaceBranchTarget(fromBlock.bridged, toBlock.bridged)
  }
}

final public class UnreachableInst : TermInst {
}

// Note: Constraining `ReturnInstruction` on `Instruction` rather than on `TermInst` allows fast casting
//       from `Instruction` to `ReturnInstruction`. This has a significant impact on compile time.
@_semantics("fast_cast")
public protocol ReturnInstruction: Instruction {
  var returnedValue: Value { get }
}

public extension Instruction {
  /// To be used for fast type casting to `isReturnInstruction` in time critical code.
  /// This is a workaround for the slow runtime type casts. After toolchain builders are
  /// upgraded to a compiler version which includes the fix for this problem
  /// (https://github.com/swiftlang/swift/pull/88270), we don't need this anymore and
  /// the regular `as isReturnInstruction` casts can be used instead.
  var isReturnInstruction: Bool {
    self is ReturnInst || self is ReturnBorrowInst
  }
}

/// For pattern matching in switch statements.
public struct IsReturnInstruction {}
public let isReturnInstruction = IsReturnInstruction()

public func ~= (pattern: IsReturnInstruction, value: Instruction) -> Bool {
  return value.isReturnInstruction
}

final public class ReturnInst : TermInst, UnaryInstruction, ReturnInstruction {
  public var returnedValue: Value { operand.value }
  public override var isFunctionExiting: Bool { true }
}

final public class ReturnBorrowInst : TermInst, ReturnInstruction {
  public var returnedValue: Value { operands[0].value }
  public var enclosingOperands: OperandArray {
    let ops = operands
    return ops[1..<ops.count]
  }
  public var enclosingValues: LazyMapSequence<LazySequence<OperandArray>.Elements, Value> {
    enclosingOperands.values
  }
  public override var isFunctionExiting: Bool { true }
}

final public class ThrowInst : TermInst, UnaryInstruction {
  public var thrownValue: Value { operand.value }
  public override var isFunctionExiting: Bool { true }
}

final public class ThrowAddrInst : TermInst {
  public override var isFunctionExiting: Bool { true }
}

final public class YieldInst : TermInst {
  public func convention(of operand: Operand) -> ArgumentConvention {
    return bridged.YieldInst_getConvention(operand.bridged).convention
  }

  public var resumeBlock: BasicBlock { bridged.YieldInst_getResumeBB().block }
  public var unwindBlock: BasicBlock { bridged.YieldInst_getUnwindBB().block }
}

final public class UnwindInst : TermInst {
  public override var isFunctionExiting: Bool { true }
}

final public class TryApplyInst : TermInst, FullApplySite {
  public var numArguments: Int { bridged.TryApplyInst_numArguments() }

  public var normalBlock: BasicBlock { successors[0] }
  public var errorBlock: BasicBlock { successors[1] }

  public var singleDirectResult: Value? { normalBlock.arguments[0] }
  public var singleDirectErrorResult: Value? { errorBlock.arguments[0] }

  public var isNonAsync: Bool { bridged.TryApplyInst_getNonAsync() }
  public var specializationInfo: ApplyInst.SpecializationInfo { bridged.TryApplyInst_getSpecializationInfo() }

  public override var mayCallFunction: Bool { true }
}

final public class TryBeginApplyInst : TermInst, FullApplySite, CoroutineApplySite {
  public var numArguments: Int { bridged.TryBeginApplyInst_numArguments() }
  public var isCalleeAllocated: Bool { true }

  public var normalBlock: BasicBlock { successors[0] }
  public var errorBlock: BasicBlock { successors[1] }

  public var singleDirectResult: Value? { nil }
  public var singleDirectErrorResult: Value? { errorBlock.arguments[0] }

  private var numYields: Int { normalBlock.arguments.count - 2 }

  public var token: Value { normalBlock.arguments[numYields] }

  public var calleeAllocation: Value? { normalBlock.arguments[numYields + 1] }

  public var yieldedValues: Slice<ArgumentArray> { normalBlock.arguments[0..<numYields] }

  public override var mayCallFunction: Bool { true }
}

/// The scope begins in the normal block. There is no scope on the error edge.
extension TryBeginApplyInst : ScopedInstruction {
  public var scopeEndingOperands: LazyFilterSequence<UseList> {
    return token.uses.lazy.filter { $0.isScopeEndingUse }
  }
}

final public class BranchInst : TermInst {
  public var targetBlock: BasicBlock { bridged.BranchInst_getTargetBlock().block }

  /// Returns the target block argument for the cond_br `operand`.
  public func getArgument(for operand: Operand) -> Argument {
    return targetBlock.arguments[operand.index]
  }

  public func getPhi(for operand: Operand) -> Phi {
    return Phi(getArgument(for: operand))!
  }
}

final public class CondBranchInst : TermInst {
  public var trueBlock: BasicBlock { successors[0] }
  public var falseBlock: BasicBlock { successors[1] }

  public var condition: Value { operands[0].value }
}

final public class SwitchValueInst : TermInst {
}

public class SwitchEnumInstBase : TermInst, UnaryInstruction {

  final public var enumOp: Value { operand.value }

  public struct CaseIndexArray : RandomAccessCollection {
    fileprivate let switchEnum: SwitchEnumInstBase

    public var startIndex: Int { return 0 }
    public var endIndex: Int { switchEnum.numCases }

    public subscript(_ index: Int) -> Int { switchEnum.getCaseIndex(index) }
  }

  final public var caseIndices: CaseIndexArray { CaseIndexArray(switchEnum: self) }

  final public var cases: Zip2Sequence<CaseIndexArray, SuccessorArray> {
    zip(caseIndices, successors)
  }

  public var numCases: Int { fatalError("numCases must be implemented by derived class") }

  func getCaseIndex(_ index: Int) -> Int {
    fatalError("getCaseIndex must be implemented by derived class")
  }

  public func getUniqueCaseForDefault() -> Int? {
    fatalError("getUniqueCaseForDefault must be implemented by derived class")
  }

  public func getSuccessorForDefault() -> BasicBlock? {
    fatalError("getSuccessorForDefault must be implemented by derived class")
  }

  // This does not handle the special case where the default covers exactly
  // the "missing" case.
  final public func getUniqueSuccessor(forCaseIndex: Int) -> BasicBlock? {
    cases.first(where: { $0.0 == forCaseIndex })?.1
  }

  final public func getSuccessor(forCaseIndex: Int) -> BasicBlock {
    for (idx, succ) in cases {
      if idx == forCaseIndex {
        return succ
      }
    }
    return getSuccessorForDefault()!
  }

  // This does not handle the special case where the default covers exactly
  // the "missing" case.
  final public func getUniqueCase(forSuccessor: BasicBlock) -> Int? {
    cases.first(where: { $0.1 == forSuccessor })?.0
  }
}

final public class SwitchEnumInst : SwitchEnumInstBase {
  public override var numCases: Int { bridged.SwitchEnumInst_getNumCases() }
  override func getCaseIndex(_ index: Int) -> Int { bridged.SwitchEnumInst_getCaseIndex(index) }

  public override func getUniqueCaseForDefault() -> Int? {
    let uniqueCaseIdx = bridged.SwitchEnumInst_getUniqueCaseForDefault()
    return uniqueCaseIdx >= 0 ? uniqueCaseIdx : nil
  }

  public override func getSuccessorForDefault() -> BasicBlock? {
    return self.bridged.SwitchEnumInst_getSuccessorForDefault().block
  }
}

final public class SwitchEnumAddrInst : SwitchEnumInstBase {
  public override var numCases: Int { bridged.SwitchEnumAddrInst_getNumCases() }
  override func getCaseIndex(_ index: Int) -> Int { bridged.SwitchEnumAddrInst_getCaseIndex(index) }

  public override func getUniqueCaseForDefault() -> Int? {
    let uniqueCaseIdx = bridged.SwitchEnumAddrInst_getUniqueCaseForDefault()
    return uniqueCaseIdx >= 0 ? uniqueCaseIdx : nil
  }

  public override func getSuccessorForDefault() -> BasicBlock? {
    return self.bridged.SwitchEnumAddrInst_getSuccessorForDefault().block
  }
}

final public class SelectEnumAddrInst : SingleValueInstruction {
}

final public class DynamicMethodBranchInst : TermInst {
}

final public class AwaitAsyncContinuationInst : TermInst, UnaryInstruction {
}

public struct CheckedCastInstOptions {
  var storage: UInt8 = 0

  var bridged: BridgedInstruction.CheckedCastInstOptions {
    .init(storage: storage)
  }

  var isolatedConformances: CastingIsolatedConformances {
    return (storage & 0x01) != 0 ? .prohibit : .allow
  }
}

public enum CastingIsolatedConformances {
  case allow
  case prohibit
}

final public class CheckedCastBranchInst : TermInst, UnaryInstruction {
  public var source: Value { operand.value }
  public var successBlock: BasicBlock { bridged.CheckedCastBranch_getSuccessBlock().block }
  public var failureBlock: BasicBlock { bridged.CheckedCastBranch_getFailureBlock().block }

  public var targetFormalType: CanonicalType {
    CanonicalType(bridged: bridged.CheckedCastBranch_getTargetFormalType())
  }

  public func updateSourceFormalTypeFromOperandLoweredType() {
    bridged.CheckedCastBranch_updateSourceFormalTypeFromOperandLoweredType()
  }

  public var checkedCastOptions: CheckedCastInstOptions {
     .init(storage: bridged.CheckedCastBranch_getCheckedCastOptions().storage)
  }
}

final public class CheckedCastAddrBranchInst : TermInst {
  public var sourceOperand: Operand { return operands[0] }

  /// The destination operand, or nil for a `test_only` cast, which produces
  /// no value and so has no destination.
  public var destinationOperand: Operand? {
    consumptionKind == .TestOnly ? nil : operands[1]
  }

  public var source: Value { sourceOperand.value }
  public var destination: Value? { destinationOperand?.value }

  public var sourceFormalType: CanonicalType {
    CanonicalType(bridged: bridged.CheckedCastAddrBranch_getSourceFormalType())
  }
  public var targetFormalType: CanonicalType {
    CanonicalType(bridged: bridged.CheckedCastAddrBranch_getTargetFormalType())
  }

  /// The lowered address type of the cast's target. Available even for a
  /// `test_only` cast, which has no destination operand to read it from.
  public var targetLoweredType: Type {
    bridged.CheckedCastAddrBranch_getTargetLoweredType().type
  }

  public var successBlock: BasicBlock { bridged.CheckedCastAddrBranch_getSuccessBlock().block }
  public var failureBlock: BasicBlock { bridged.CheckedCastAddrBranch_getFailureBlock().block }

  public enum CastConsumptionKind {
    /// The source value is always taken, regardless of whether the cast
    /// succeeds.  That is, if the cast fails, the source value is
    /// destroyed.
    case TakeAlways

    /// The source value is taken only on a successful cast; otherwise,
    /// it is left in place.
    case TakeOnSuccess

    /// The source value is always left in place, and the destination
    /// value is copied into on success.
    case CopyOnSuccess

    /// The cast only reports whether it would have succeeded. The source is
    /// neither taken nor copied, and no destination value is produced -- the
    /// instruction has no destination operand at all.
    case TestOnly
  }

  public var consumptionKind: CastConsumptionKind {
    switch bridged.CheckedCastAddrBranch_getConsumptionKind() {
    case .TakeAlways:    return .TakeAlways
    case .TakeOnSuccess: return .TakeOnSuccess
    case .CopyOnSuccess: return .CopyOnSuccess
    case .TestOnly:      return .TestOnly
    default:
      fatalError("invalid cast consumption kind")
    }
  }

  public var checkedCastOptions: CheckedCastInstOptions {
     .init(storage: bridged.CheckedCastAddrBranch_getCheckedCastOptions().storage)
  }
}

final public class ThunkInst : Instruction {
}

final public class MergeIsolationRegionInst : Instruction {
}

final public class IgnoredUseInst : Instruction, UnaryInstruction {
}

final public class ImplicitActorToOpaqueIsolationCastInst
  : SingleValueInstruction, UnaryInstruction {}

@_semantics("fast_cast")
public protocol MakeBorrowInstruction
  : SingleValueInstruction, UnaryInstruction {
  var referent: Value { get }
}

extension MakeBorrowInstruction {
  public var referent: Value {
    operands[0].value
  }
}

final public class MakeBorrowInst 
  : SingleValueInstruction, MakeBorrowInstruction, UnaryInstruction {}

final public class DereferenceBorrowInst
  : SingleValueInstruction, UnaryInstruction {
  public var borrow: Value {
    operands[0].value
  }
}

final public class MakeAddrBorrowInst
  : SingleValueInstruction, MakeBorrowInstruction, UnaryInstruction {}

final public class DereferenceAddrBorrowInst
  : SingleValueInstruction, UnaryInstruction {
  public var borrow: Value {
    operands[0].value
  }
}

final public class InitBorrowAddrInst: Instruction {
  public var borrow: Value {
    operands[0].value
  }

  public var referent: Value {
    operands[1].value
  }
}

final public class DereferenceBorrowAddrInst
  : SingleValueInstruction, UnaryInstruction {}
