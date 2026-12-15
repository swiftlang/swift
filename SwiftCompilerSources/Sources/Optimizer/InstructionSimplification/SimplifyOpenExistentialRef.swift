//===--- SimplifyOpenExistentialRef.swift ---------------------------------===//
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

extension OpenExistentialRefInst: OnoneSimplifiable, SILCombineSimplifiable {

  /// Simplifies an `open_existential_ref` of an `init_existential_ref`.
  ///
  /// 1. If the existential was created from another opened existential, forward all uses to
  ///    that inner opened value and remap the outer opened archetype to the inner one:
  ///
  ///   %1 = open_existential_ref %0 to $@opened("A") Self
  ///   %2 = init_existential_ref %1 : $@opened("A") Self, $any P
  ///   %3 = open_existential_ref %2 to $@opened("B") Self
  ///   %4 = apply %f<@opened("B") Self>(%3)
  ///
  /// ->
  ///
  ///   %1 = open_existential_ref %0 to $@opened("A") Self
  ///   %4 = apply %f<@opened("A") Self>(%1)
  ///
  ///    This requires both opened archetypes to have the same generic signature. For owned
  ///    existentials, the `init_existential_ref` must have no other (non-debug) uses.
  ///
  /// 2. Otherwise, remove the existential pack/unpack pair when every use of the opened value is
  ///    something we can redirect to the original (pre-existential) instance:
  ///
  ///   %1 = init_existential_ref %0 : $Klass : $Klass, $AnyObject
  ///   %2 = open_existential_ref %1 to $@opened(...) Self
  ///   %3 = begin_borrow %2
  ///   %4 = unchecked_ref_cast %3 to $Klass   // inside a borrow scope ...
  ///   end_borrow %3
  ///   %5 = unchecked_ref_cast %2 to $Klass   // ... or directly
  ///
  /// ->
  ///
  ///   %3 = begin_borrow %0
  ///   // replace %3 with %3
  ///   end_borrow %3
  ///   // replace %5 with %0
  ///
  ///    For non-owned (guaranteed) existentials, IER/OER pairs can always be removed since
  ///    forwarding a guaranteed value imposes no single-use restriction.
  ///    For owned existentials, these instructions can only be removed if EVERY use of the opened
  ///    existential is one of the two recognized shapes above.
  func simplify(_ context: SimplifyContext) {
    guard let ier = operand.value as? InitExistentialRefInst else {
      return
    }

    // If the existential was initialized from another opened-existential value,
    // re-opening it just yields an equivalent archetype:
    // ```
    //   %inner  = open_existential_ref %e to $@opened("A") Self       // opened archetype A
    //   %rewrap = init_existential_ref %inner : $@opened("A") Self, $any P
    //   %self   = open_existential_ref %rewrap to $@opened("B") Self  // opened archetype B
    // ```
    // Archetype B is dynamically the same type as A, so forward all uses of `self`
    // to `%inner`, remapping B to A. This exposes `%inner`'s underlying (possibly
    // concrete) type to the users -- e.g. enabling devirtualization of a chained
    // witness/protocol-extension call whose self operand is `self`.
    if let innerOpen = ier.instance as? OpenExistentialRefInst,
       simplifyReopenedExistential(ier: ier, innerOpen: innerOpen, context)
    {
      return
    }

    // In OSSA, redirecting an owned existential's uses is only safe if we can
    // account for (and later erase) every use of `self` -- otherwise we'd leave
    // two independent consumers of `ier.instance`. Guaranteed-OSSA and non-OSSA
    // code have no such consuming-use accounting, so partial redirection is
    // always safe there.
    let isOwned = ier.isOwnedInOSSA
    if isOwned {
      guard ier.uses.ignoreDebugUses.isSingleUse else {
        return
      }
    }

    guard let (casts, beginBorrows) = collectRedirectableUses(bailOnUnrecognized: isOwned) else {
      return
    }

    for urc in casts {
      urc.operand.set(to: ier.instance, context)
    }
    for bb in beginBorrows {
      redirectBeginBorrow(bb, to: ier.instance, context)
    }

    // This will always be true for owned existentials.
    if uses.ignoreDebugUses.isEmpty {
      context.erase(instruction: self)
    } else {
      assert(!isOwned, "owned open_existental_ref must not have other uses")
    }

    if ier.uses.ignoreDebugUses.isEmpty {
      context.erase(instruction: ier)
    }
  }

  /// Handles the `open_existential_ref (init_existential_ref (open_existential_ref ...))`
  /// round-trip by forwarding `self`'s uses to `innerOpen` and remapping `self`'s opened
  /// archetype to `innerOpen`'s.
  ///
  /// Returns false (without changing anything) if the transformation is not possible.
  private func simplifyReopenedExistential(
    ier: InitExistentialRefInst, innerOpen: OpenExistentialRefInst, _ context: SimplifyContext
  ) -> Bool {
    guard definedGenericEnvironment.hasEqualGenericSignature(to: innerOpen.definedGenericEnvironment) else {
      return false
    }

    // In OSSA, redirecting an owned value's uses is only safe if the re-wrapping
    // init_existential_ref is the sole (non-debug) consumer -- otherwise we'd
    // leave two independent consumers of `innerOpen`.
    if ier.isOwnedInOSSA {
      guard ier.uses.ignoreDebugUses.isSingleUse else {
        return false
      }
    }

    replaceAllUsesAndRemapOpenedArchetype(with: innerOpen, context)

    // All uses of `self` have either been redirected to `innerOpen` or been
    // replaced by clones (in case of type-dependent uses).
    assert(uses.isEmpty, "all uses of the outer open_existential_ref must be replaced")
    context.erase(instruction: self)
    if ier.uses.ignoreDebugUses.isEmpty {
      context.erase(instruction: ier)
    }
    return true
  }

  /// Classifies each non-debug use of `self` as either a direct `unchecked_ref_cast`
  /// to a concrete class-like type, or a `begin_borrow` scope whose own uses
  /// (besides `end_borrow`) are all such casts.
  ///
  /// If `bailOnUnrecognized` is true, any other use causes the whole classification to
  /// fail (returns nil); otherwise unrecognized uses are simply left untouched.
  private func collectRedirectableUses(bailOnUnrecognized: Bool)
    -> (casts: [UncheckedRefCastInst], beginBorrows: [BeginBorrowInst])?
  {
    var casts: [UncheckedRefCastInst] = []
    var beginBorrows: [BeginBorrowInst] = []
    for use in uses.ignoreDebugUses {
      if let bb = use.instruction as? BeginBorrowInst {
        guard isRedirectableBorrowScope(bb) else {
          if bailOnUnrecognized {
            return nil
          }
          continue
        }
        beginBorrows.append(bb)
      } else if let urc = use.instruction as? UncheckedRefCastInst,
        use == urc.operand,
        urc.type.isHeapObjectReferenceType
      {
        casts.append(urc)
      } else if bailOnUnrecognized {
        return nil
      }
    }
    return (casts, beginBorrows)
  }

  /// True if every non-debug, non-type-dependent use of `bb` other than its `end_borrow`s
  /// is an `unchecked_ref_cast` to a concrete class-like type.
  private func isRedirectableBorrowScope(_ bb: BeginBorrowInst) -> Bool {
    for bbUse in bb.uses.ignoreDebugUses {
      if bbUse.instruction is EndBorrowInst {
        continue
      }
      guard let urc = bbUse.instruction as? UncheckedRefCastInst, urc.type.isHeapObjectReferenceType
      else {
        return false
      }
    }
    return true
  }

  /// Rebuilds `bb`'s borrow scope over `newOperand` instead of its original operand, since a
  /// `begin_borrow`'s result type is fixed to its operand's type at construction.
  private func redirectBeginBorrow(
    _ bb: BeginBorrowInst, to newOperand: Value, _ context: SimplifyContext
  ) {
    let builder = Builder(before: bb, context)
    let newBeginBorrow = builder.createBeginBorrow(
      of: newOperand, isLexical: bb.isLexical, hasPointerEscape: bb.hasPointerEscape,
      isFromVarDecl: bb.isFromVarDecl)
    bb.uses.replaceAll(with: newBeginBorrow, context)
    context.erase(instruction: bb)
  }
}

private extension InitExistentialRefInst {
  /// True if this is an owned value in OSSA, which forwards an owned operand.
  var isOwnedInOSSA: Bool {
    forwardingOwnership == .owned && ownership == .owned
  }
}
