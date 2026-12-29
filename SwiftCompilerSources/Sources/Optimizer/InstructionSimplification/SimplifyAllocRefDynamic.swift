//===--- SimplifyAllocRefDynamic.swift ------------------------------------===//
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

import SIL

extension AllocRefDynamicInst : OnoneSimplifiable {
  func simplify(_ context: SimplifyContext) {
    /// Optimize alloc_ref_dynamic of a known type to alloc_ref:
    ///
    ///   %3 = metatype SubClass.Type
    ///   %4 = upcast %3 : SubClass.Type to BaseClass.Type
    ///   %6 = alloc_ref_dynamic [...] %4 : BaseClass.Type, $BaseClass
    ///   %8 = (... some use of ...) %6 : $BaseClass
    /// ->
    ///   %6 = alloc_ref [...] $SubClass
    ///   %7 = upcast %6 : $SubClass to $BaseClass
    ///   %8 = (... some use of ...) %7 : $BaseClass

    let upcast = metatypeOperand.value as? UpcastInst
    let metatype = upcast?.operand.value ?? metatypeOperand.value
    // Lowering dynamic Self would lose the runtime subclass.
    guard let metatypeInst = metatype as? MetatypeInst,
          !metatypeInst.type.canonicalType.instanceTypeOfMetatype.isDynamicSelf else {
      return
    }

    let type = metatypeInst.type.loweredInstanceTypeOfMetatype(in: parentFunction)
    let builder = Builder(before: self, context)
    let newAlloc = builder.createAllocRef(type, isObjC: self.isObjC, canAllocOnStack: self.canAllocOnStack, isBare: false, isNested: self.isStackAllocationNested,
      tailAllocatedTypes: self.tailAllocatedTypes, tailAllocatedCounts: Array(self.tailAllocatedCounts.values))
    
    let result: Value
    if upcast != nil {
      result = builder.createUpcast(from: newAlloc, to: self.type)
    } else {
      result = newAlloc
    }
    uses.replaceAll(with: result, context)
    context.erase(instruction: self)
  }
}
