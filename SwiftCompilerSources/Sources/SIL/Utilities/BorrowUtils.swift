//===--- BorrowUtils.swift - Utilities for borrow scopes ------------------===//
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
//
// Utilities that model Ownership SSA (OSSA) borrow scopes.
//
// A BorrowingInstruction borrows one or more operands over a new
// borrow scope, up to its scope-ending uses. This is typically
// checked during a def-use walk.
//
//   %val = some owned value
//   %store = store_borrow %val to %addr // borrowing instruction
//   ...                                 // borrow scope
//   end_borrow %store                   // scope-ending use
//
// A BeginBorrowValue introduces a guaranteed OSSA lifetime. It
// begins a new borrow scope that ends at its scope-ending uses. A
// begin-borrow value may be defined by a borrowing instruction:
//
//   %begin = begin_borrow %val          // %begin borrows %val
//   ...                                 // borrow scope
//   end_borrow %begin                   // scope-ending use
//
// Other kinds of BeginBorrowValues, however, like block arguments and
// `load_borrow`, are not borrowing instructions. BeginBorrowValues
// are typically checked during a use-def walk. Here, walking up from
// `%forward` finds `%begin` as the introducer of its guaranteed
// lifetime:
//
//   %begin = load_borrow %addr          // BeginBorrowValue
//   %forward = struct (%begin)          // forwards a guaranteed value
//   ...
//   end_borrow %begin                   // scope-ending use
//  
// Every guaranteed OSSA value has a set of borrow introducers, each
// of which dominates the value and introduces a borrow scope that
// encloses all forwarded uses of the guaranteed value.
//
//   %1 = begin_borrow %0                // borrow introducer for %2
//   %2 = begin_borrow %1                // borrow introducer for %3
//   %3 = struct (%1, %2)                // forwards two guaranteed values
//   ... all forwarded uses of %3
//   end_borrow %1                       // scope-ending use
//   end_borrow %2                       // scope-ending use
//
// Inner borrow scopes may be nested in outer borrow scopes:
//
//   %1 = begin_borrow %0                // borrow introducer for %2
//   %2 = begin_borrow %1                // borrow introducer for %3
//   %3 = struct (%2)
//   ... all forwarded uses of %3
//   end_borrow %2                       // scope-ending use of %2
//   end_borrow %1                       // scope-ending use of %1
//
// Walking up the nested OSSA lifetimes requires iteratively querying
// "enclosing values" until either a guaranteed function argument or
// owned value is reached. Like a borrow introducer, an enclosing
// value dominates all values that it encloses.
//
//                                Borrow Introducer    Enclosing Value
//                                ~~~~~~~~~~~~~~~~~    ~~~~~~~~~~~~~~~
//   %0 = some owned value        invalid              none
//   %1 = begin_borrow %0         %1                   %0
//   %2 = begin_borrow %1         %2                   %1
//   %3 = struct (%2)             %2                   %2
//
// The borrow introducer of a guaranteed phi is not directly
// determined by a use-def walk because an introducer must dominate
// all uses in its scope:
//
//                                Borrow Introducer    Enclosing Value
//                                ~~~~~~~~~~~~~~~~~    ~~~~~~~~~~~~~~~
//                                
//     cond_br ..., bb1, bb2      
//   bb1:                         
//     %2 = begin_borrow %0       %2                   %0
//     %3 = struct (%2)           %2                   %2
//     br bb3(%2, %3)             
//   bb2:                         
//     %6 = begin_borrow %0       %6                   %0
//     %7 = struct (%6)           %6                   %6
//     br bb3(%6, %7)             
//   bb3(%reborrow: @reborrow,    %reborrow            %0
//       %phi: @guaranteed):      %phi                 %reborrow
//  
// `%reborrow` is an outer-adjacent phi to `%phi` because it encloses
// `%phi`. `%phi` is an inner-adjacent phi to `%reborrow` because its
// uses keep `%reborrow` alive. An outer-adjacent phi is either an
// owned value or a reborrow. An inner-adjacent phi is either a
// reborrow or a guaranteed forwarding phi. Here is an example of an
// owned outer-adjacent phi with an inner-adjacent reborrow:
// 
//                                Borrow Introducer    Enclosing Value
//                                ~~~~~~~~~~~~~~~~~    ~~~~~~~~~~~~~~~
//                                
//     cond_br ..., bb1, bb2      
//   bb1:                         
//     %1 = owned value           
//     %2 = begin_borrow %1       %2                   %1
//     br bb3(%1, %2)             
//   bb2:                         
//     %5 = owned value           
//     %6 = begin_borrow %5       %6                   %5
//     br bb3(%5, %6)             
//   bb3(%phi: @owned,            invalid              none
//       %reborrow: @reborrow):   %reborrow            %phi
//  
// In OSSA, each owned value defines a separate lifetime. It is
// consumed on all paths by a direct use. Owned lifetimes can,
// however, be nested within a borrow scope. In this case, finding the
// scope-ending uses requires traversing owned forwarding
// instructions:
//
//   %1 = partial_apply %f(%0) // borrowing instruction borrows %0 and produces
//                             // an owned closure value.
//   %2 = struct (%1)          // end owned lifetime %1, begin owned lifetime %2
//   destroy_value %2          // end owned lifetime %2, scope-ending use of %1
//
//
// TODO: These utilities should be integrated with OSSA SIL verification and
// guaranteed to be complete (produce known results for all legal SIL
// patterns).
// ===----------------------------------------------------------------------===//

/// A scoped instruction that borrows one or more operands.
///
/// If this instruction produces a borrowed value, then BeginBorrowValue(resultOf: self) != nil.
///
/// This does not include instructions like `apply` and `try_apply` that instantaneously borrow a value from the caller.
///
/// This does not include `load_borrow` because it borrows a memory location, not the value of its operand.
///
/// Note: This must handle all instructions with a .borrow operand ownership.
///
/// Note: borrowed_from is a BorrowingInstruction because it creates a borrow scope for its enclosing operands. Its
/// result, however, is only a BeginBorrowValue (.reborrow) if it forwards a reborrow phi. Otherwise, it simply forwards
/// a guaranteed value and does not introduce a separate borrow scope.
///
/// Note: mark_dependence [nonescaping] is a BorrowingInstruction because it creates a borrow scope for its base
/// operand. Its result, however, is not a BeginBorrowValue. Instead it is a ForwardingInstruction relative to its value
/// operand.
///
/// Note: an apply of a borrow accessor with a @guaranteed self is a BorrowingInstruction because, like begin_borrow, it
/// borrows self over the scope of its @guaranteed result. With an @in_guaranteed self, it borrows a memory location,
/// like load_borrow, and is not a BorrowingInstruction.
///
/// TODO: replace BorrowIntroducingInstruction with this.
public enum BorrowingInstruction : CustomStringConvertible, Hashable {
  case beginBorrow(BeginBorrowInst)
  case borrowedFrom(BorrowedFromInst)
  case storeBorrow(StoreBorrowInst)
  case beginApply(BeginApplyInst)
  case tryBeginApply(TryBeginApplyInst)
  case partialApply(PartialApplyInst)
  case markDependence(MarkDependenceInst)
  case startAsyncLet(BuiltinInst)
  case borrowAccessor(ApplyInst)

  public init?(_ inst: Instruction) {
    switch inst {
    case let bbi as BeginBorrowInst:
      self = .beginBorrow(bbi)
    case let bfi as BorrowedFromInst:
      self = .borrowedFrom(bfi)
    case let sbi as StoreBorrowInst:
      self = .storeBorrow(sbi)
    case let bai as BeginApplyInst:
      self = .beginApply(bai)
    case let tbai as TryBeginApplyInst:
      self = .tryBeginApply(tbai)
    case let pai as PartialApplyInst where !pai.mayEscape:
      self = .partialApply(pai)
    case let mdi as MarkDependenceInst:
      guard mdi.isNonEscaping else {
        return nil
      }
      self = .markDependence(mdi)
    case let bi as BuiltinInst
           where bi.id == .StartAsyncLetWithLocalBuffer:
      self = .startAsyncLet(bi)
    case let ai as ApplyInst where ai.selfObjectOfGuaranteedBorrowAccessorResult != nil:
      self = .borrowAccessor(ai)
    default:
      return nil
    }
  }
  
  public var instruction: Instruction {
    switch self {
    case .beginBorrow(let bbi):
      return bbi
    case .borrowedFrom(let bfi):
      return bfi
    case .storeBorrow(let sbi):
      return sbi
    case .beginApply(let bai):
      return bai
    case .tryBeginApply(let tbai):
      return tbai
    case .partialApply(let pai):
      return pai
    case .markDependence(let mdi):
      return mdi
    case .startAsyncLet(let bi):
      return bi
    case .borrowAccessor(let ai):
      return ai
    }
  }

  public var innerValue: Value? {
    if let dependent = dependentValue {
      return dependent
    }
    return scopedValue
  }

  /// Returns non-nil if this borrowing instruction produces an guaranteed dependent value and does not have immediate
  /// scope-ending uses. Finding the borrow scope in such cases requires recursively following uses of the guaranteed
  /// value.
  public var dependentValue: Value? {
    switch self {
    case .borrowedFrom(let bfi):
      let phi = bfi.borrowedPhi
      if phi.isReborrow {
        return nil
      }
      return phi.value
    case .markDependence(let mdi):
      if mdi.hasScopedLifetime {
        return nil
      }
      return mdi
    case .beginBorrow, .storeBorrow, .beginApply, .tryBeginApply, .partialApply, .startAsyncLet, .borrowAccessor:
      return nil
    }
  }

  /// If this is valid, then visitScopeEndingOperands succeeds.
  public var scopedValue: Value? {
    switch self {
    case .beginBorrow, .storeBorrow, .borrowAccessor:
      return instruction as! SingleValueInstruction
    case let .borrowedFrom(bfi):
      let phi = bfi.borrowedPhi
      guard phi.isReborrow else {
        return nil
      }
      return phi.value
    case .beginApply(let bai):
      return bai.token
    case .tryBeginApply(let tbai):
      return tbai.token
    case .partialApply(let pai):
      // We currently assume that closure lifetimes are always complete (destroyed on all paths).
      return pai
    case .markDependence(let mdi):
      guard mdi.hasScopedLifetime else {
        return nil
      }
      return mdi
    case .startAsyncLet(let builtin):
      return builtin
    }
  }

  /// Visit the operands that end the local borrow scope.
  ///
  /// Returns .abortWalk if the borrow scope cannot be determined from lifetime-ending uses. For example:
  /// - borrowed_from where 'borrowedPhi.isReborrow == false'
  /// - non-owned mark_dependence [nonescaping]
  /// - owned mark_dependence [nonescaping] with a ~Escapable result (LifetimeDependenceDefUseWalker is needed).
  ///
  /// Note: .partialApply and .markDependence cannot currently be forwarded to phis because partial_apply [on_stack] and
  /// mark_dependence [nonescaping] cannot be cloned. Walking through the phi therefore safely returns dominated
  /// scope-ending operands. Handling phis here requires the equivalent of borrowed_from for owned values.
  ///
  /// TODO: For instructions that are not a BeginBorrowValue, verify that scope ending instructions exist on all
  /// paths. These instructions should be complete after SILGen and never cloned to produce phis.
  public func visitScopeEndingOperands(_ context: Context, visitor: @escaping (Operand) -> WalkResult) -> WalkResult {
    guard let val = scopedValue else {
      return .abortWalk
    }
    switch self {
    case .beginBorrow, .storeBorrow:
      return visitEndBorrows(value: val, context, visitor)
    case .borrowedFrom:
      return visitEndBorrows(value: val, context, visitor)
    case .beginApply, .tryBeginApply:
      return val.uses.walk { return visitor($0) }
    case .partialApply:
      // We currently assume that closure lifetimes are always complete (destroyed on all paths).
      //
      // FIXME: This doesn't match PartialApplyInst::visitOnStackLifetimeEnds in C++, which also follows the closure
      // through move_value and into the closures that capture it. This walk stops at those uses instead, so it can
      // end the borrow scope too early.
      return visitOwnedDependent(value: val, context, visitor)
    case .markDependence:
      return visitOwnedDependent(value: val, context, visitor)
    case .startAsyncLet:
      return val.uses.walk {
        if let builtinUser = $0.instruction as? BuiltinInst,
          builtinUser.id == .EndAsyncLetLifetime {
          return visitor($0)
        }
        return .continueWalk
      }
    case .borrowAccessor:
      // end_borrow, return_borrow, or a reborrow.
      return val.uses.endingLifetime.walk { visitor($0) }
    }
  }
}

extension BorrowingInstruction {
  private func visitEndBorrows(value: Value, _ context: Context, _ visitor: @escaping (Operand) -> WalkResult)
    -> WalkResult {
    return value.lookThroughBorrowedFromUser.uses.filter(usersOfType: EndBorrowInst.self).walk {
      visitor($0)
    }
  }

  private func visitOwnedDependent(value: Value, _ context: Context, _ visitor: @escaping (Operand) -> WalkResult)
    -> WalkResult {
    return visitForwardedUses(introducer: value, context) {
      switch $0 {
      case let .operand(operand):
        if operand.endsLifetime {
          return visitor(operand)
        }
        return .continueWalk
      case let .deadValue(_, operand):
        if let operand = operand {
          assert(!operand.endsLifetime,
                 "a dead forwarding instruction cannot end a lifetime")
        }
        return .continueWalk
      }
    }
  }

  public var description: String { instruction.description }
}

/// A value that introduces a borrow scope:
/// begin_borrow, load_borrow, reborrow, guaranteed function argument, begin_apply, unchecked_ownership_conversion,
/// guaranteed result of a borrow accessor.
///
/// If the value introduces a local scope, then that scope is
/// terminated by scope ending operands. Function arguments do not
/// introduce a local scope because the caller owns the scope.
///
/// If the value is a begin_apply result, then it may be the token or
/// one of the yielded values. In any case, the scope ending operands
/// are on the end_apply or abort_apply instructions that use the
/// token.
///
/// The guaranteed result of a borrow accessor is a nested borrow of a
/// @guaranteed self, like begin_borrow, or a borrow of the memory location
/// of an @in_guaranteed self, like load_borrow.
public enum BeginBorrowValue {
  case beginBorrow(BeginBorrowInst)
  case loadBorrow(LoadBorrowInst)
  case dereferenceBorrow(DereferenceBorrowInst)
  case beginApply(Value)
  case uncheckOwnershipConversion(UncheckedOwnershipConversionInst)
  case functionArgument(FunctionArgument)
  case reborrow(Phi)
  case borrowAccessor(ApplyInst)

  public init?(_ value: Value) {
    switch value {
    case let bbi as BeginBorrowInst:
      self = .beginBorrow(bbi)
    case let lbi as LoadBorrowInst:
      self = .loadBorrow(lbi)
    case let dbi as DereferenceBorrowInst:
      self = .dereferenceBorrow(dbi)
    case let ai as ApplyInst where ai.ownership == .guaranteed:
      self = .borrowAccessor(ai)
    case let uoci as UncheckedOwnershipConversionInst where uoci.ownership == .guaranteed:
      self = .uncheckOwnershipConversion(uoci)
    case let arg as FunctionArgument where arg.ownership == .guaranteed:
      self = .functionArgument(arg)
    case let arg as Argument where arg.isReborrow:
      self = .reborrow(Phi(arg)!)
    default:
      if value.coroutineApplySite != nil {
        self = .beginApply(value)
        break
      }
      return nil
    }
  }
  
  public var value: Value {
    switch self {
    case .beginBorrow(let bbi): return bbi
    case .loadBorrow(let lbi): return lbi
    case .dereferenceBorrow(let dbi): return dbi
    case .beginApply(let v): return v
    case .uncheckOwnershipConversion(let uoci): return uoci
    case .functionArgument(let arg): return arg
    case .reborrow(let phi): return phi.value
    case .borrowAccessor(let ai): return ai
    }
  }

  public init?(using operand: Operand) {
    switch operand.instruction {
    case let bbi as BeginBorrowInst:
      self = .beginBorrow(bbi)
    case let lbi as LoadBorrowInst:
      self = .loadBorrow(lbi)
    case let dbi as DereferenceBorrowInst:
      self = .dereferenceBorrow(dbi)
    case is BranchInst:
      guard let phi = Phi(using: operand) else {
        return nil
      }
      guard phi.isReborrow else {
        return nil
      }
      self = .reborrow(phi)
    default:
      return nil
    }
  }

  public init?(resultOf borrowInstruction: BorrowingInstruction) {
    switch borrowInstruction {
    case let .beginBorrow(beginBorrow):
      self.init(beginBorrow)
    case let .borrowedFrom(borrowedFrom):
      // only returns non-nil if borrowedPhi is a reborrow
      self.init(borrowedFrom.borrowedPhi.value)
    case let .beginApply(beginApply):
      self.init(beginApply.token)
    case let .borrowAccessor(apply):
      self.init(apply)
    case let .tryBeginApply(tryBeginApply):
      self.init(tryBeginApply.token)
    case .storeBorrow, .partialApply, .markDependence, .startAsyncLet:
      return nil
    }
  }

  public var hasLocalScope: Bool {
    switch self {
    case .beginBorrow, .loadBorrow, .dereferenceBorrow, .beginApply, .reborrow, .uncheckOwnershipConversion,
         .borrowAccessor:
      return true
    case .functionArgument:
      return false
    }
  }

  // Return the value borrowed by begin_borrow or address borrowed by
  // load_borrow. For a borrow accessor, return the self value or address.
  //
  // Return nil for begin_apply and reborrow, which need special handling.
  public var baseOperand: Operand? {
    switch self {
    case let .beginBorrow(beginBorrow):
      return beginBorrow.operand
    case let .loadBorrow(loadBorrow):
      return loadBorrow.addressOperand
    case let .dereferenceBorrow(derefBorrow):
      return derefBorrow.operand
    case let .borrowAccessor(apply):
      return apply.selfArgumentOperand
    case .beginApply, .functionArgument, .reborrow, .uncheckOwnershipConversion:
      return nil
    }
  }

  /// The EndBorrows, reborrows (phis), and consumes (of closures)
  /// that end the local borrow scope. Empty if hasLocalScope is false.
  public var scopeEndingOperands: LazyFilterSequence<UseList> {
    switch self {
    case let .beginApply(value):
      return value.coroutineApplySite!.token.uses.endingLifetime
    case let .reborrow(phi):
      return phi.value.lookThroughBorrowedFromUser.uses.endingLifetime
    default:
      return value.uses.endingLifetime
    }
  }
}

extension Value {
  public var lookThroughBorrowedFrom: Value {
    if let bfi = self as? BorrowedFromInst {
      return bfi.borrowedValue.lookThroughBorrowedFrom
    }
    return self
  }
}

public struct BorrowIntroducers<Ctxt: Context> : CollectionLikeSequence {
  let initialValue: Value
  let context: Ctxt

  public func makeIterator() -> EnclosingValueIterator {
    EnclosingValueIterator(forBorrowIntroducers: initialValue, context)
  }
}

public struct EnclosingValues<Ctxt: Context> : CollectionLikeSequence {
  let initialValue: Value
  let context: Ctxt

  public func makeIterator() -> EnclosingValueIterator {
    EnclosingValueIterator(forEnclosingValues: initialValue, context)
  }
}

// This iterator must be a class because we need a deinit.
// It shouldn't be a performance problem because the optimizer should always be able to stack promote the iterator.
// TODO: Make it a struct once this is possible with non-copyable types.
public final class EnclosingValueIterator : IteratorProtocol {
  var worklist: ValueWorklist

  init(forBorrowIntroducers value: Value, _ context: some Context) {
    self.worklist = ValueWorklist(context)
    self.worklist.pushIfNotVisited(value)
  }

  init(forEnclosingValues value: Value, _ context: some Context) {
    self.worklist = ValueWorklist(context)
    if value is Undef || value.ownership != .guaranteed {
      return
    }
    if let beginBorrow = BeginBorrowValue(value.lookThroughBorrowedFrom) {
      switch beginBorrow {
      case let .beginBorrow(bbi):
        // Gather the outer enclosing borrow scope.
        worklist.pushIfNotVisited(bbi.borrowedValue)
      case let .borrowAccessor(apply):
        // Gather the outer enclosing borrow scope of a @guaranteed self.
        if let selfOperand = apply.selfObjectOfGuaranteedBorrowAccessorResult {
          worklist.pushIfNotVisited(selfOperand.value)
        }
      case .loadBorrow, .dereferenceBorrow, .beginApply, .functionArgument, .uncheckOwnershipConversion:
        // There is no enclosing value on this path.
        break
      case .reborrow(let phi):
        worklist.pushIfNotVisited(contentsOf: phi.borrowedFrom!.enclosingValues)
      }
    } else {
      // Handle forwarded guaranteed values.
      worklist.pushIfNotVisited(value)
    }
  }

  deinit {
    worklist.deinitialize()
  }

  public func next() -> Value? {
    while let value = worklist.pop() {
      switch value.ownership {
      case .none, .unowned:
        break

      case .owned:
        return value

      case .guaranteed:
        if BeginBorrowValue(value) != nil {
          return value
        } else if let bfi = value as? BorrowedFromInst {
          if bfi.borrowedPhi.isReborrow {
            worklist.pushIfNotVisited(bfi.borrowedValue)
          } else {
            worklist.pushIfNotVisited(contentsOf: bfi.enclosingValues)
          }
        } else if let forwardingInst = value.forwardingInstruction {
          // Recurse through guaranteed forwarding non-phi instructions.
          let ops = forwardingInst.forwardedOperands
          worklist.pushIfNotVisited(contentsOf: ops.values)
        } else {
          fatalError("cannot get borrow introducers for unknown guaranteed value")
        }
      }
    }
    return nil
  }
}


extension Value {
  /// Get the borrow introducers for this value. This gives you a set of
  /// OSSA lifetimes that directly include this value. If this value is owned,
  /// or introduces a borrow scope, then this value is the single introducer for itself.
  ///
  /// If this value is an address or any trivial type, then it has no introducers.
  ///
  /// Example:                                       // introducers:
  ///                                                // ~~~~~~~~~~~~
  ///   bb0(%0 : @owned $Class,                      // %0
  ///       %1 : @guaranteed $Class):                // %1
  ///     %borrow0 = begin_borrow %0                 // %borrow0
  ///     %pair = struct $Pair(%borrow0, %1)         // %borrow0, %1
  ///     %first = struct_extract %pair              // %borrow0, %1
  ///     %field = ref_element_addr %first           // (none)
  ///     %load = load_borrow %field : $*C           // %load
  ///
  public func getBorrowIntroducers<Ctxt: Context>(
    _ context: Ctxt
  ) -> LazyMapSequence<BorrowIntroducers<Ctxt>, BeginBorrowValue> {
    BorrowIntroducers(initialValue: self, context: context).lazy.map { BeginBorrowValue($0)! }
  }

  /// Get "enclosing values" whose OSSA lifetime immediately encloses a guaranteed value.
  ///
  /// The guaranteed value being enclosed effectively keeps these enclosing values alive.
  /// This lets you walk up the levels of nested OSSA lifetimes to determine all the
  /// lifetimes that are kept alive by a given SILValue. In particular, it discovers "outer-adjacent phis":
  /// phis that are kept alive by uses of another phi in the same block.
  ///
  /// If this value is a forwarded guaranteed value, then this finds the
  /// introducers of the current borrow scope, which is never an empty set.
  ///
  /// If this value introduces a borrow scope, then this finds the introducers of the outer
  /// enclosing borrow scope that contains this inner scope.
  ///
  /// If this value is a `begin_borrow`, then this function returns its operand.
  ///
  /// If this value is an owned value, a function argument, or a load_borrow, then this is an empty set.
  ///
  /// If this value is a reborrow, then this either returns a dominating enclosing value or an outer adjacent phi.
  ///
  /// Example:                                       // enclosing value:
  ///                                                // ~~~~~~~~~~~~
  ///   bb0(%0 : @owned $Class,                      // (none)
  ///       %1 : @guaranteed $Class):                // (none)
  ///     %borrow0 = begin_borrow %0                 // %0
  ///     %pair = struct $Pair(%borrow0, %1)         // %borrow0, %1
  ///     %first = struct_extract %pair              // %borrow0, %1
  ///     %field = ref_element_addr %first           // (none)
  ///     %load = load_borrow %field : $*C           // %load
  ///
  /// Example:                                       // enclosing value:
  ///                                                // ~~~~~~~~~~~~
  ///     %outerBorrow = begin_borrow %0             // %0
  ///     %innerBorrow = begin_borrow %outerBorrow   // %outerBorrow
  ///     br bb1(%outerBorrow, %innerBorrow)
  ///   bb1(%outerReborrow : @reborrow,              // %0
  ///       %innerReborrow : @reborrow)              // %outerReborrow
  ///
  public func getEnclosingValues<Ctxt: Context>(_ context: Ctxt) -> EnclosingValues<Ctxt> {
    EnclosingValues(initialValue: self, context: context)
  }

  public var lookThroughBorrowedFromUser: Value {
    for use in uses {
      if let bfi = use.forwardingBorrowedFromUser {
        return bfi
      }
    }
    return self
  }

  public var isGuaranteedApplyResult: Bool {
    guard let definingInstruction = self.definingInstruction else {
      return false
    }
    guard let apply = definingInstruction as? ApplyInst else {
      return false
    }
    guard apply.singleDirectResult != nil else {
      return false
    }
    return apply.hasGuaranteedResult
  }
}

extension Phi {
  /// The inner adjacent phis of this outer "enclosing" phi.
  /// These keep the enclosing (outer adjacent) phi alive.
  public var innerAdjacentPhis: LazyMapSequence<LazyFilterSequence<LazyMapSequence<UseList, Phi?>>, Phi> {
    value.uses.lazy.compactMap { use in
      if let bfi = use.instruction as? BorrowedFromInst,
         use.index != 0
      {
         return Phi(bfi.borrowedValue)
      }
      return nil
    }
  }
}

/// Gathers enclosing values by visiting predecessor blocks.
/// Only used for updating borrowed-from instructions and for verification.
public func gatherEnclosingValuesFromPredecessors(
  for phi: Phi,
  in enclosingValues: inout Stack<Value>,
  _ context: some Context
) {
  var alreadyAdded = ValueSet(context)
  defer { alreadyAdded.deinitialize() }

  for predecessor in phi.predecessors {
    let incomingOperand = phi.incomingOperand(inPredecessor: predecessor)

    if phi.isReborrow {
      for predEV in incomingOperand.value.getEnclosingValues(context) {
        let ev = predecessor.getEnclosingValueInSuccessor(ofIncoming: predEV)
        if alreadyAdded.insert(ev) {
          enclosingValues.push(ev)
        }
      }
    } else {
      for predEV in incomingOperand.value.getBorrowIntroducers(context) {
        let ev = predecessor.getEnclosingValueInSuccessor(ofIncoming: predEV.value)
        if alreadyAdded.insert(ev) {
          enclosingValues.push(ev)
        }
      }
    }
  }
}

extension BasicBlock {
  // Returns either the `incomingEnclosingValue` or an adjacent phi in the successor block.
  public func getEnclosingValueInSuccessor(ofIncoming incomingEnclosingValue: Value) -> Value {
    let branch = terminator as! BranchInst
    if let incomingEV = branch.operands.first(where: { branchOp in
      // Only if the lifetime of `branchOp` ends at the branch (either because it's a reborrow or an owned value),
      // the corresponding phi argument can be the adjacent phi for the incoming value.
      //   bb1:
      //     %incomingEnclosingValue = some_owned_value
      //     %2 = begin_borrow %incomingEnclosingValue  // %incomingEnclosingValue = the enclosing value of %2 in bb1
      //     br bb2(%incomingEnclosingValue, %2)        // lifetime of incomingEnclosingValue ends here
      //   bb2(%4 : @owned, %5 : @guaranteed):          // -> %4 = the enclosing value of %5 in bb2
      //
      branchOp.endsLifetime &&
      branchOp.value.lookThroughBorrowedFrom == incomingEnclosingValue
    }) {
      return branch.getArgument(for: incomingEV)
    }
    // No candidates phi are outer-adjacent phis. The incomingEnclosingValue must dominate the successor block.
    //   bb1: // dominates bb3
    //     %incomingEnclosingValue = some_owned_value
    //   bb2:
    //     %2 = begin_borrow %incomingEnclosingValue
    //     br bb3(%2)
    //   bb3(%5 : @guaranteed):          // -> %incomingEnclosingValue = the enclosing value of %5 in bb3
    //
    return incomingEnclosingValue
  }
}

let borrowIntroducersTest = Test("borrow_introducers") {
  function, arguments, context in
  let value = arguments.takeValue()
  print(function)
  print("Borrow introducers for: \(value)")
  for bi in value.lookThroughBorrowedFromUser.getBorrowIntroducers(context) {
    print(bi)
  }
}

let enclosingValuesTest = Test("enclosing_values") {
  function, arguments, context in
  let value = arguments.takeValue()
  print(function)
  print("Enclosing values for: \(value)")
  var enclosing = Stack<Value>(context)
  defer {
    enclosing.deinitialize()
  }
  for ev in value.lookThroughBorrowedFromUser.getEnclosingValues(context) {
    print(ev)
  }
}

