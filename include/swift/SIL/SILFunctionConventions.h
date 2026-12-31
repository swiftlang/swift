//===- SILFunctionConventions.h - Defines SIL func. conventions -*- C++ -*-===//
//
// This source file is part of the Swift.org open source project
//
// Copyright (c) 2014 - 2017 Apple Inc. and the Swift project authors
// Licensed under Apache License v2.0 with Runtime Library Exception
//
// See https://swift.org/LICENSE.txt for license information
// See https://swift.org/CONTRIBUTORS.txt for the list of Swift project authors
//
//===----------------------------------------------------------------------===//
///
/// \file
///
/// This file defines the SILAddressConventions and SILFunctionConventions
/// classes.  These interfaces decide when SIL represents a lowered-type value
/// by value vs. by address, governed by a "lowered addresses" flag on
/// SILAddressConventions supplied per construction (typically a function's
/// lowering state; see SILAddressConventions::forFunction), not a module stage.
///
/// The primary purpose of this API is mapping the formal SIL parameter and
/// result conventions onto the SIL argument types. The "formal" conventions are
/// immutably associated with a SILFunctionType--a SIL function's type
/// information never changes. The SIL conventions determine how those formal
/// conventions will be represented in the body of SIL functions and at call
/// sites.
///
//===----------------------------------------------------------------------===//

#ifndef SWIFT_SIL_FUNCTIONCONVENTIONS_H
#define SWIFT_SIL_FUNCTIONCONVENTIONS_H

#include "swift/AST/Types.h"
#include "swift/Basic/AccessControls.h"
#include "swift/SIL/SILArgumentConvention.h"
#include "swift/SIL/SILType.h"
#include "llvm/Support/ErrorHandling.h"

namespace swift {

class SILFunction;
class SILBuilder;
class ApplyInst;
class BeginApplyInst;

template<bool _, template<typename...> class T, typename...Args>
struct delay_template_expansion {
  using type = T<Args...>;
};

/// A SILModule paired with a "lowered addresses" flag, used to map formal
/// SILParameterInfo / SILResultInfo conventions onto their SIL representation
/// (by-address vs. by-value). The flag is supplied per construction, not stored
/// as module-wide state.
///
/// "Lowered addresses" means address-only types are represented as raw
/// addresses (\c $*T); otherwise they are opaque SSA values (\c $T), the form
/// used in Raw SIL under `-enable-sil-opaque-values` until AddressLowering
/// rewrites a function. Outside opaque-values mode address-only types are
/// always addresses, so the flag is unconditionally true.
///
/// Pick a factory according to two axes: do you have a function, and where in
/// the pipeline are you:
///   - forFunction(fn): you hold a function; key off its actual lowered state.
///     This is the common case.
///   - forFunctionOrRawSIL(fn, M): you hold a possibly-null function pointer;
///     falls back to the Raw-SIL representation when null.
///   - forRawSIL(M): no function, the module's Raw-stage representation (the
///     initial form, before any function-local lowering).
///   - forFullyLoweredModule(M): post-AddressLowering, canonical SIL, always
///     address form.
class SILAddressConventions {
  friend SILParameterInfo;
  friend SILResultInfo;
  // forFunctionWithOverride is internal to instruction construction.
  friend class SILBuilder;
  friend class ApplyInst;
  friend class BeginApplyInst;

  static inline bool
  isTypeIndirectForIndirectParamConvention(CanType paramTy,
                                           bool loweredAddresses);

  static bool isIndirectSILParam(SILParameterInfo param, bool loweredAddresses);

  static bool isIndirectSILYield(SILYieldInfo yield, bool loweredAddresses);

  static bool isIndirectSILResult(SILResultInfo result, bool loweredAddresses);

  static bool isAddressResult(SILResultInfo result,
                              bool loweredAddresses);

  static bool isGuaranteedResult(SILResultInfo result,
                                 bool loweredAddresses);

  static SILType getSILParamInterfaceType(SILParameterInfo yield,
                                          bool loweredAddresses);

  static SILType getSILYieldInterfaceType(SILYieldInfo yield,
                                          bool loweredAddresses);

  static SILType getSILResultInterfaceType(SILResultInfo param,
                                           bool loweredAddresses);

  /// Conventions with an explicitly-supplied lowered-addresses flag. Internal
  /// helper: public callers should choose a situation-named factory instead.
  static SILAddressConventions
  withLoweredAddresses(SILModule &M, bool loweredAddresses) {
    return SILAddressConventions(M, loweredAddresses);
  }

  /// Conventions for emitting into \p fn, honoring an explicit override:
  /// lowered if \p overrideConv is present and lowered, or \p fn is already
  /// lowered. Used when building call instructions, where AddressLowering may
  /// force address form before \p fn's bit is set. \p fn may be null. Internal
  /// to instruction construction (befriended above), not a general selector.
  static SILAddressConventions
  forFunctionWithOverride(SILModule &M,
                          std::optional<SILAddressConventions> overrideConv,
                          const SILFunction *fn);

public:
  static bool isThrownIndirectlyInSIL(SILType type, const SILFunction &F);

  static bool isReturnedIndirectlyInSIL(SILType type, const SILFunction &F);

  /// Unconditionally address (-lowered) form, regardless of build mode. For
  /// IRGen and AddressLowering, which run at/after lowering and require the
  /// final address representation. The fully-lowered pipeline endpoint.
  static SILAddressConventions forFullyLoweredModule(SILModule &M) {
    return SILAddressConventions(M, true);
  }

  /// Conventions for the Raw-stage SIL representation of address-only types:
  /// opaque SSA values under -enable-sil-opaque-values, raw addresses
  /// otherwise.
  static SILAddressConventions forRawSIL(SILModule &M);

  /// Conventions for \p fn's lowered-addresses state.
  static SILAddressConventions forFunction(const SILFunction &fn);

  /// Conventions for a possibly-null function pointer: \p fn's
  /// lowered-addresses state when non-null, otherwise the Raw-SIL
  /// representation of \p M.
  /// For sites that hold a nullable function pointer.
  static SILAddressConventions forFunctionOrRawSIL(const SILFunction *fn,
                                                   SILModule &M);

private:
  SILModule *M;
  bool loweredAddresses;
  
  SILAddressConventions(SILModule &M, bool loweredAddresses)
    : M(&M), loweredAddresses(loweredAddresses)
  {}
  
public:
  SILFunctionConventions getFunctionConventions(CanSILFunctionType funcTy);
  
  SILModule &getModule() const { return *M; }

  /// Is the current convention to represent address-only types in their final,
  /// lowered form of a raw address?
  ///
  /// Otherwise, address-only types are instead represented opaquely as SSA
  /// values, until the mandatory SIL pass AddressLowering has run.
  ///
  /// See the -enable-sil-opaque-values flag.
  ///
  /// \returns true iff address-only types are represented as raw addresses
  bool useLoweredAddresses() const { return loweredAddresses; }

  bool isTypeIndirectForIndirectParamConvention(CanType paramTy) {
    return isTypeIndirectForIndirectParamConvention(paramTy, loweredAddresses);
  }

  bool isSILIndirect(SILParameterInfo param) const {
    return isIndirectSILParam(param, loweredAddresses);
  }

  bool isSILIndirect(SILYieldInfo yield) const {
    return isIndirectSILYield(yield, loweredAddresses);
  }

  bool isSILIndirect(SILResultInfo result) const {
    return isIndirectSILResult(result, loweredAddresses);
  }

  bool isAddressResult(SILResultInfo result) const {
    return isAddressResult(result, loweredAddresses);
  }

  bool isGuaranteedResult(SILResultInfo result) const {
    return isGuaranteedResult(result, loweredAddresses);
  }

  SILType getSILType(SILParameterInfo param, CanSILFunctionType funcTy,
                     TypeExpansionContext context) const {
    auto interfaceTy = getSILParamInterfaceType(param, loweredAddresses);
    // TODO: Always require a function type
    if (funcTy)
      return funcTy->substInterfaceType(*M, interfaceTy, context);
    return interfaceTy;
  }

  SILType getSILType(SILYieldInfo yield, CanSILFunctionType funcTy,
                     TypeExpansionContext context) const {
    auto interfaceTy = getSILYieldInterfaceType(yield, loweredAddresses);
    // TODO: Always require a function type
    if (funcTy)
      return funcTy->substInterfaceType(*M, interfaceTy, context);
    return interfaceTy;
  }

  SILType getSILType(SILResultInfo result, CanSILFunctionType funcTy,
                     TypeExpansionContext context) const {
    auto interfaceTy = getSILResultInterfaceType(result, loweredAddresses);
    // TODO: Always require a function type
    if (funcTy)
      return funcTy->substInterfaceType(*M, interfaceTy, context);
    return interfaceTy;
  }
};

/// Transient wrapper for SIL-level argument conventions. This abstraction helps
/// handle the transition from canonical SIL conventions to lowered SIL
/// conventions.
class SILFunctionConventions {
public:
  SILAddressConventions silConv;
  CanSILFunctionType funcTy;

  SILFunctionConventions(CanSILFunctionType funcTy,
                         SILAddressConventions silConv)
      : silConv(silConv), funcTy(funcTy) {}

  //===--------------------------------------------------------------------===//
  // SILAddressConventions API for convenience.
  //===--------------------------------------------------------------------===//

  bool useLoweredAddresses() const { return silConv.useLoweredAddresses(); }

  bool isSILIndirect(SILParameterInfo param) const {
    return silConv.isSILIndirect(param);
  }

  bool isSILIndirect(SILYieldInfo yield) const {
    return silConv.isSILIndirect(yield);
  }

  bool isSILIndirect(SILResultInfo result) const {
    return silConv.isSILIndirect(result);
  }

  bool isAddressResult(SILResultInfo result) const {
    return silConv.isAddressResult(result);
  }

  SILType getSILType(SILParameterInfo param,
                     TypeExpansionContext context) const {
    return silConv.getSILType(param, funcTy, context);
  }

  SILType getSILType(SILYieldInfo yield, TypeExpansionContext context) const {
    return silConv.getSILType(yield, funcTy, context);
  }

  SILType getSILType(SILResultInfo result, TypeExpansionContext context) const {
    return silConv.getSILType(result, funcTy, context);
  }

  //===--------------------------------------------------------------------===//
  // SIL results.
  //===--------------------------------------------------------------------===//

  /// Get the normal result type of an apply that calls this function.
  /// This does not include indirect SIL results.
  SILType getSILResultType(TypeExpansionContext context) {
    if (silConv.useLoweredAddresses())
      return funcTy->getDirectFormalResultsType(silConv.getModule(), context,
                                                /*loweredAddresses=*/true);

    // getAllResultsSubstType always returns an object-category SILType, but
    // there are some result types that are addresses prior to AddressLowering.
    if (funcTy->getNumResults() == 1 &&
        silConv.isAddressResult(funcTy->getSingleResult())) {
      return SILType::getPrimitiveAddressType(
          funcTy->getSingleDirectFormalResult().getReturnValueType(
              silConv.getModule(), funcTy, context));
    }

    // FIXME: Only pack results are indirect here. Drop this once packs are
    // opaque values.
    if (getNumIndirectSILResults() == 0)
      return funcTy->getAllResultsSubstType(silConv.getModule(), context);
    if (getNumDirectSILResults() == 1)
      return getSILType(*getDirectSILResults().begin(), context)
          .getObjectType();

    SmallVector<TupleTypeElt, 4> elts;
    for (auto result : getDirectSILResults())
      elts.push_back(getSILType(result, context).getASTType());
    return SILType::getPrimitiveObjectType(
        CanType(TupleType::get(elts, funcTy->getASTContext())));
  }

  /// Get the SIL type for the single result which may be direct or indirect.
  SILType getSingleSILResultType(TypeExpansionContext context) {
    return getSILType(funcTy->getSingleResult(), context);
  }

  /// Get the error result type.
  SILType getSILErrorType(TypeExpansionContext context) {
    return getSILType(funcTy->getErrorResult(), context);
  }

  bool isTypedError() const;

  /// Returns an array of result info.
  /// Provides convenient access to the underlying SILFunctionType.
  ArrayRef<SILResultInfo> getResults() const {
    return funcTy->getResults();
  }

  /// Get the number of SIL results passed as address-typed arguments.
  unsigned getNumIndirectSILResults() const {
    // TODO: Return packs directly in lowered-address mode
    return silConv.useLoweredAddresses() ? funcTy->getNumIndirectFormalResults()
                                    : funcTy->getNumPackResults();
  }

  /// Get the number of SIL error results passed as address-typed arguments.
  unsigned getNumIndirectSILErrorResults() const {
    if (!silConv.useLoweredAddresses())
      return 0;
    if (auto errorResultInfo = funcTy->getOptionalErrorResult()) {
      return errorResultInfo->getConvention() == ResultConvention::Indirect ? 1 : 0;
    }

    return 0;
  }

  std::optional<SILResultInfo> getIndirectErrorResult() const {
    if (!silConv.useLoweredAddresses())
      return std::nullopt;
    auto info = funcTy->getOptionalErrorResult();
    if (!info)
      return std::nullopt;
    if (info->getConvention() != ResultConvention::Indirect)
      return std::nullopt;
    return info;
  }

  SILType getIndirectErrorResultType(TypeExpansionContext context) const {
    auto result = getIndirectErrorResult();
    if (!result)
      return SILType();
    return getSILType(*result, context);
  }

  bool isArgumentIndexOfIndirectErrorResult(unsigned idx) {
    if (auto errorIdx = getArgumentIndexOfIndirectErrorResult())
      return idx == *errorIdx;

    return false;
  }

  std::optional<unsigned> getArgumentIndexOfIndirectErrorResult() {
    unsigned hasIndirectErrorResult = getNumIndirectSILErrorResults();
    if (!hasIndirectErrorResult)
      return std::nullopt;

    assert(hasIndirectErrorResult == 1);
    // Error index is the first one after the indirect return results, if any.
    return getNumIndirectSILResults();
  }

  unsigned getNumAutoDiffSemanticResults() const {
    return funcTy->getNumAutoDiffSemanticResults();
  }

  unsigned getNumAutoDiffSemanticResultParameters() const {
    return funcTy->getNumAutoDiffSemanticResultsParameters();
  }

  /// Are any SIL results passed as address-typed arguments?
  bool hasIndirectSILResults() const { return getNumIndirectSILResults() != 0; }
  bool hasIndirectSILErrorResults() const { return getNumIndirectSILErrorResults() != 0; }

  struct IndirectSILResultFilter {
    bool loweredAddresses;
    IndirectSILResultFilter(bool loweredAddresses)
        : loweredAddresses(loweredAddresses) {}
    bool operator()(SILResultInfo result) const {
      return (loweredAddresses ? result.isFormalIndirect() : result.isPack());
    }
  };
  using IndirectSILResultIter =
      llvm::filter_iterator<const SILResultInfo *, IndirectSILResultFilter>;
  using IndirectSILResultRange = iterator_range<IndirectSILResultIter>;

  /// Return a range of indirect result information for results passed as
  /// address-typed SIL arguments.
  IndirectSILResultRange getIndirectSILResults() const {
    return llvm::make_filter_range(
        funcTy->getResults(),
        IndirectSILResultFilter(silConv.useLoweredAddresses()));
  }

  bool hasGuaranteedResult() const {
    if (funcTy->getNumResults() != 1) {
      return false;
    }
    return silConv.isGuaranteedResult(funcTy->getSingleResult());
  }

  bool hasAddressResult() const {
    if (funcTy->getNumResults() != 1) {
      return false;
    }
    return silConv.isAddressResult(funcTy->getSingleResult());
  }

  // Prior to AddressLowering, this will return false, as "GuaranteedAddress"
  // is not actually an address.
  bool hasGuaranteedAddressResult() const {
    if (funcTy->getNumResults() != 1) {
      return false;
    }
    auto resultInfo = funcTy->getSingleResult();
    return silConv.isAddressResult(resultInfo) &&
           resultInfo.getConvention() == ResultConvention::GuaranteedAddress;
  }

  bool hasInoutResult() const {
    if (funcTy->getNumResults() != 1) {
      return false;
    }
    auto resultConvention = funcTy->getSingleResult().getConvention();
    return resultConvention == ResultConvention::Inout;
  }

  struct SILResultTypeFunc;

  // Gratuitous template parameter is to delay instantiating `mapped_iterator`
  // on the incomplete type SILResultTypeFunc.
  template<bool _ = false>
  using IndirectSILResultTypeIter = typename delay_template_expansion<_, 
      llvm::mapped_iterator, IndirectSILResultIter, SILResultTypeFunc>::type;
  template<bool _ = false>
  using IndirectSILResultTypeRange = iterator_range<IndirectSILResultTypeIter<_>>;

  /// Return a range of SILTypes for each result passed as an address-typed SIL
  /// argument.
  template <bool _ = false>
  IndirectSILResultTypeRange<_>
  getIndirectSILResultTypes(TypeExpansionContext context) const;

  /// Get the number of SIL results directly returned by SIL value.
  unsigned getNumDirectSILResults() const {
    return silConv.useLoweredAddresses() ? funcTy->getNumDirectFormalResults()
                                    : funcTy->getNumResults() - funcTy->getNumPackResults();
  }

  /// Like getNumDirectSILResults but @out tuples, which are not flattened in
  /// the return type, are recursively flattened in the count, except results of a
  /// borrow or mutate accessors which are never flattened, so they
  /// count as one.
  template <bool _ = false>
  unsigned getNumExpandedDirectSILResults(TypeExpansionContext context) const;

  struct DirectSILResultFilter {
    bool loweredAddresses;
    DirectSILResultFilter(bool loweredAddresses)
        : loweredAddresses(loweredAddresses) {}
    bool operator()(SILResultInfo result) const {
      return (loweredAddresses ? !result.isFormalIndirect() : !result.isPack());
    }
  };
  using DirectSILResultIter =
      llvm::filter_iterator<const SILResultInfo *, DirectSILResultFilter>;
  using DirectSILResultRange = iterator_range<DirectSILResultIter>;

  /// Return a range of direct result information for results directly returned
  /// by SIL value.
  DirectSILResultRange getDirectSILResults() const {
    return llvm::make_filter_range(
        funcTy->getResults(), DirectSILResultFilter(silConv.useLoweredAddresses()));
  }

  template<bool _ = false>
  using DirectSILResultTypeIter = typename delay_template_expansion<_, 
      llvm::mapped_iterator, DirectSILResultIter, SILResultTypeFunc>::type;
  template<bool _ = false>
  using DirectSILResultTypeRange = iterator_range<DirectSILResultTypeIter<_>>;

  /// Return a range of SILTypes for each result directly returned
  /// by SIL value.
  template <bool _ = false>
  DirectSILResultTypeRange<_>
  getDirectSILResultTypes(TypeExpansionContext context) const;

  //===--------------------------------------------------------------------===//
  // SIL parameters types.
  //===--------------------------------------------------------------------===//

  /// Returns the number of function parameters, not including any formally
  /// indirect results. Provides convenient access to the underlying
  /// SILFunctionType.
  unsigned getNumParameters() const { return funcTy->getNumParameters(); }

  /// Returns an array of parameter info, not including indirect
  /// results. Provides convenient access to the underlying SILFunctionType.
  ArrayRef<SILParameterInfo> getParameters() const {
    return funcTy->getParameters();
  }

  struct SILParameterTypeFunc;
  
  // Gratuitous template parameter is to delay instantiating `mapped_iterator`
  // on the incomplete type SILParameterTypeFunc.
  template<bool _ = false>
  using SILParameterTypeIter = typename
    delay_template_expansion<_, llvm::mapped_iterator,
                          const SILParameterInfo *, SILParameterTypeFunc>::type;
  
  template<bool _ = false>
  using SILParameterTypeRange = iterator_range<SILParameterTypeIter<_>>;

  /// Return a range of SILTypes for each function parameter, not including
  /// indirect results.
  template <bool _ = false>
  SILParameterTypeRange<_>
  getParameterSILTypes(TypeExpansionContext context) const;

  //===--------------------------------------------------------------------===//
  // SIL yield types.
  //===--------------------------------------------------------------------===//

  unsigned getNumYields() const { return funcTy->getNumYields(); }

  ArrayRef<SILYieldInfo> getYields() const {
    return funcTy->getYields();
  }

  template<bool _ = false>
  using SILYieldTypeIter = typename
    delay_template_expansion<_, llvm::mapped_iterator,
                              const SILYieldInfo *, SILParameterTypeFunc>::type;
  template<bool _ = false>
  using SILYieldTypeRange = iterator_range<SILYieldTypeIter<_>>;

  template<bool _ = false>
  SILYieldTypeRange<_> getYieldSILTypes(TypeExpansionContext context) const;

  SILYieldInfo getYieldInfoForOperandIndex(unsigned opIndex) const {
    return getYields()[opIndex];
  }

  //===--------------------------------------------------------------------===//
  // SILArgument API, including indirect results and parameters.
  //
  // The argument indices below relate to full applies in which the caller and
  // callee indices match. Partial apply indices are shifted on the caller
  // side. See ApplySite::getSubstCalleeArgIndexOfFirstAppliedArg().
  //===--------------------------------------------------------------------===//

  unsigned getSILArgIndexOfFirstIndirectResult() const { return 0; }

  unsigned getSILArgIndexOfFirstParam() const {
    return getNumIndirectSILResults() + getNumIndirectSILErrorResults();
  }

  /// Returns the index of self.
  unsigned getSILArgIndexOfSelf() const {
    return getSILArgIndexOfFirstParam() + getNumParameters() - 1;
  }

  /// Get the index into formal indirect results corresponding to the given SIL
  /// indirect result argument index.
  unsigned getIndirectFormalResultIndexForSILArg(unsigned argIdx) const {
    assert(argIdx <= getNumIndirectSILResults());
    unsigned curArgIdx = 0;
    unsigned formalIdx = 0;
    for (auto formalResult : funcTy->getIndirectFormalResults()) {
      if (isSILIndirect(formalResult)) {
        if (curArgIdx == argIdx)
          return formalIdx;
        ++curArgIdx;
      }
      ++formalIdx;
    }
    llvm_unreachable("missing indirect formal result for SIL argument.");
  }

  /// Get the total number of arguments for a full apply in SIL of
  /// this function type. This is also the total number of SILArguments
  /// in the entry block.
  unsigned getNumSILArguments() const {
    return getNumIndirectSILResults() + getNumIndirectSILErrorResults() +
      funcTy->getNumParameters();
  }

  SILParameterInfo getParamInfoForSILArg(unsigned index) const {
    assert(index >= (getNumIndirectSILResults() + getNumIndirectSILErrorResults())
           && index <= getNumSILArguments());
    return funcTy->getParameters()[index - getNumIndirectSILResults()
                                         - getNumIndirectSILErrorResults()];
  }

  /// Return the SIL argument convention of apply/entry argument at
  /// the given argument index.
  SWIFT_UNAVAILABLE_IN_SILGEN_MSG("Use methods such as `isSILIndirect` or query the ParameterInfo instead.")
  SILArgumentConvention getSILArgumentConvention(unsigned index) const;

  /// Return the SIL type of the apply/entry argument at the given index.
  SILType getSILArgumentType(unsigned index,
                             TypeExpansionContext context) const;

  /// Returns true if this function does not return to the caller.
  bool isNoReturn(TypeExpansionContext context) const;
};

struct SILFunctionConventions::SILResultTypeFunc {
  SILFunctionConventions silConv;
  TypeExpansionContext context;
  SILResultTypeFunc(const SILFunctionConventions &silConv,
                    TypeExpansionContext context)
    : silConv(silConv), context(context) {}

  SILType operator()(SILResultInfo result) const {
    return silConv.getSILType(result, context);
  }
};

template <bool _>
SILFunctionConventions::IndirectSILResultTypeRange<_>
SILFunctionConventions::getIndirectSILResultTypes(
    TypeExpansionContext context) const {
  return llvm::map_range(getIndirectSILResults(),
                         SILResultTypeFunc(*this, context));
}

template <bool _>
SILFunctionConventions::DirectSILResultTypeRange<_>
SILFunctionConventions::getDirectSILResultTypes(
    TypeExpansionContext context) const {
  return llvm::map_range(getDirectSILResults(),
                         SILResultTypeFunc(*this, context));
}

template <bool _>
unsigned SILFunctionConventions::getNumExpandedDirectSILResults(
    TypeExpansionContext context) const {
  if (silConv.useLoweredAddresses())
    return funcTy->getNumDirectFormalResults();
  // A borrow or mutate accessor's single result is kept whole, not flattened.
  if (hasAddressResult() || hasGuaranteedResult())
    return getNumDirectSILResults();
  unsigned retval = 0;
  // Worklist of elements to flatten or count.
  SmallVector<SILType, 4> flattenedElements;
  // Seed the worklist with the direct results.
  for (auto result : getDirectSILResultTypes(context)) {
    flattenedElements.push_back(result);
  }
  // Pop elements from the worklist and either increment the count or, if the
  // type is a tuple, add its elements to the worklist.
  while (!flattenedElements.empty()) {
    auto ty = flattenedElements.pop_back_val();
    auto tupleType = ty.getASTType()->getAs<TupleType>();
    // A tuple containing a pack expansion is a single opaque value; count it
    // as one element.
    if (tupleType && !tupleType->containsPackExpansionType()) {
      for (auto index :
           llvm::reverse(indices(tupleType->getElementTypes()))) {
        flattenedElements.push_back(ty.getTupleElementType(index));
      }
    } else {
      retval += 1;
    }
  }
  return retval;
}

struct SILFunctionConventions::SILParameterTypeFunc {
  SILFunctionConventions silConv;
  TypeExpansionContext context;
  SILParameterTypeFunc(const SILFunctionConventions &silConv,
                       TypeExpansionContext context)
      : silConv(silConv), context(context) {}

  SILType operator()(SILParameterInfo param) const {
    return silConv.getSILType(param, context);
  }
};

template <bool _>
SILFunctionConventions::SILParameterTypeRange<_>
SILFunctionConventions::getParameterSILTypes(
    TypeExpansionContext context) const {
  return llvm::map_range(funcTy->getParameters(),
                         SILParameterTypeFunc(*this, context));
}

template <bool _>
SILFunctionConventions::SILYieldTypeRange<_>
SILFunctionConventions::getYieldSILTypes(TypeExpansionContext context) const {
  return llvm::map_range(funcTy->getYields(),
                         SILParameterTypeFunc(*this, context));
}

inline SILType
SILFunctionConventions::getSILArgumentType(unsigned index,
                                           TypeExpansionContext context) const {
  assert(index <= getNumSILArguments());
  auto numIndirectSILResults = getNumIndirectSILResults();
  if (index < numIndirectSILResults) {
    return *std::next(getIndirectSILResultTypes(context).begin(), index);
  }

  auto numIndirectSILErrorResults = getNumIndirectSILErrorResults();
  if (numIndirectSILErrorResults &&
      (index < (numIndirectSILResults + numIndirectSILErrorResults))) {
    return getSILType(funcTy->getErrorResult(), context);
  }

  return getSILType(
      funcTy->getParameters()[index - numIndirectSILResults -
                              numIndirectSILErrorResults], context);
}

inline bool
SILFunctionConventions::isNoReturn(TypeExpansionContext context) const {
  return funcTy->isNoReturnFunction(silConv.getModule(), context);
}

inline SILFunctionConventions
SILAddressConventions::getFunctionConventions(CanSILFunctionType funcTy) {
  return SILFunctionConventions(funcTy, *this);
}

inline bool SILAddressConventions::isTypeIndirectForIndirectParamConvention(
    CanType paramTy, bool loweredAddresses) {
  return (loweredAddresses || paramTy->hasAnyPack());
}

inline bool SILAddressConventions::isIndirectSILParam(SILParameterInfo param,
                                                     bool loweredAddresses) {
  switch (param.getConvention()) {
  case ParameterConvention::Direct_Unowned:
  case ParameterConvention::Direct_Guaranteed:
  case ParameterConvention::Direct_Owned:
    return false;

  case ParameterConvention::Pack_Inout:
  case ParameterConvention::Pack_Owned:
  case ParameterConvention::Pack_Guaranteed:
    return true;

  case ParameterConvention::Indirect_In:
  case ParameterConvention::Indirect_In_Guaranteed:
  case ParameterConvention::Indirect_In_CXX:
    return isTypeIndirectForIndirectParamConvention(param.getInterfaceType(),
                                                    loweredAddresses);
  case ParameterConvention::Indirect_Inout:
  case ParameterConvention::Indirect_InoutAliasable:
    return true;
  }
  llvm_unreachable("covered switch isn't covered?!");
}

inline bool SILAddressConventions::isIndirectSILYield(SILYieldInfo yield,
                                                     bool loweredAddresses) {
  return isIndirectSILParam(yield, loweredAddresses);
}

inline bool SILAddressConventions::isIndirectSILResult(SILResultInfo result,
                                                      bool loweredAddresses) {
  switch (result.getConvention()) {
  case ResultConvention::Indirect:
    // Without lowered addresses, an indirect result is a direct value.
    return loweredAddresses;
  case ResultConvention::Pack:
    return true;
  case ResultConvention::Owned:
  case ResultConvention::Unowned:
  case ResultConvention::UnownedInnerPointer:
  case ResultConvention::Autoreleased:
  case ResultConvention::GuaranteedAddress:
  case ResultConvention::Guaranteed:
  case ResultConvention::Inout:
    return false;
  }

  llvm_unreachable("Unhandled ResultConvention in switch.");
}

inline bool SILAddressConventions::isAddressResult(SILResultInfo result,
                                                    bool loweredAddresses) {
  switch (result.getConvention()) {
  case ResultConvention::Inout:
    return true;
  case ResultConvention::GuaranteedAddress:
    return loweredAddresses;
  case ResultConvention::Guaranteed:
  case ResultConvention::Indirect:
  case ResultConvention::Pack:
  case ResultConvention::Owned:
  case ResultConvention::Unowned:
  case ResultConvention::UnownedInnerPointer:
  case ResultConvention::Autoreleased:
    return false;
  }

  llvm_unreachable("Unhandled ResultConvention in switch.");
}

inline bool SILAddressConventions::isGuaranteedResult(SILResultInfo result,
                                                       bool loweredAddresses) {
  switch (result.getConvention()) {
  case ResultConvention::Guaranteed:
    return true;
  case ResultConvention::GuaranteedAddress:
    return !loweredAddresses;
  case ResultConvention::Inout:
  case ResultConvention::Indirect:
  case ResultConvention::Pack:
  case ResultConvention::Owned:
  case ResultConvention::Unowned:
  case ResultConvention::UnownedInnerPointer:
  case ResultConvention::Autoreleased:
    return false;
  }

  llvm_unreachable("Unhandled ResultConvention in switch.");
}

inline SILType SILAddressConventions::getSILParamInterfaceType(
                                                     SILParameterInfo param,
                                                     bool loweredAddresses) {
  return SILAddressConventions::isIndirectSILParam(param,loweredAddresses)
             ? SILType::getPrimitiveAddressType(param.getInterfaceType())
             : SILType::getPrimitiveObjectType(param.getInterfaceType());
}

inline SILType SILAddressConventions::getSILYieldInterfaceType(
                                                     SILYieldInfo yield,
                                                     bool loweredAddresses) {
  return getSILParamInterfaceType(yield, loweredAddresses);
}

inline SILType
SILAddressConventions::getSILResultInterfaceType(SILResultInfo result,
                                                bool loweredAddresses) {
  if (SILAddressConventions::isIndirectSILResult(result, loweredAddresses) ||
      SILAddressConventions::isAddressResult(result, loweredAddresses)) {
    return SILType::getPrimitiveAddressType(result.getInterfaceType());
  }
  return SILType::getPrimitiveObjectType(result.getInterfaceType());
}

inline SILType
SILParameterInfo::getSILStorageInterfaceType() const {
  return SILAddressConventions::getSILParamInterfaceType(*this, true);
}

inline SILType
SILResultInfo::getSILStorageInterfaceType() const {
  return SILAddressConventions::getSILResultInterfaceType(*this, true);
}

inline SILType
SILParameterInfo::getSILStorageType(SILModule &M,
                                    const SILFunctionType *funcTy,
                                    TypeExpansionContext context) const {
  return funcTy->substInterfaceType(M, getSILStorageInterfaceType(),
                                    context);
}

inline SILType
SILResultInfo::getSILStorageType(SILModule &M, const SILFunctionType *funcTy,
                                 TypeExpansionContext context) const {
  return funcTy->substInterfaceType(M, getSILStorageInterfaceType(),
                                    context);
}

} // end swift namespace

#endif
