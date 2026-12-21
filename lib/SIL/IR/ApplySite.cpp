//===--- ApplySite.cpp - Wrapper around apply instructions ----------------===//
//
// This source file is part of the Swift.org open source project
//
// Copyright (c) 2014 - 2020 Apple Inc. and the Swift project authors
// Licensed under Apache License v2.0 with Runtime Library Exception
//
// See https://swift.org/LICENSE.txt for license information
// See https://swift.org/CONTRIBUTORS.txt for the list of Swift project authors
//
//===----------------------------------------------------------------------===//

#include "swift/SIL/ApplySite.h"
#include "swift/SIL/SILBuilder.h"


using namespace swift;

void ApplySite::insertAfterInvocation(function_ref<void(SILBuilder &)> func) const {
  SILBuilderWithScope::insertAfter(getInstruction(), func);
}

void ApplySite::insertAfterApplication(
    function_ref<void(SILBuilder &)> func) const {
  switch (getKind()) {
  case ApplySiteKind::ApplyInst:
  case ApplySiteKind::TryApplyInst:
  case ApplySiteKind::PartialApplyInst:
    return insertAfterInvocation(func);
  case ApplySiteKind::BeginApplyInst:
  case ApplySiteKind::TryBeginApplyInst:
    SmallVector<EndApplyInst *, 2> endApplies;
    SmallVector<AbortApplyInst *, 2> abortApplies;
    SmallVector<EndBorrowInst *, 2> endBorrows;
    CoroutineApplySite(getInstruction())
        .getCoroutineEndPoints(endApplies, abortApplies, &endBorrows);
    // On the error edge, the coroutine has already finished.
    if (auto *tbai = dyn_cast<TryBeginApplyInst>(getInstruction())) {
      SILBuilderWithScope builder(tbai->getErrorBB()->begin());
      func(builder);
    }
    for (auto *eai : endApplies) {
      SILBuilderWithScope builder(std::next(eai->getIterator()));
      func(builder);
    }
    for (auto *aai : abortApplies) {
      SILBuilderWithScope builder(std::next(aai->getIterator()));
      func(builder);
    }
    for (auto *ebi : endBorrows) {
      SILBuilderWithScope builder(std::next(ebi->getIterator()));
      func(builder);
    }
    return;
  }
  llvm_unreachable("covered switch isn't covered");
}

CoroutineApplySite CoroutineApplySite::forToken(SILValue value) {
  if (auto *result = isaResultOf<BeginApplyInst>(value)) {
    if (result->isBeginApplyToken()) {
      return result->getParent<BeginApplyInst>();
    }
    return CoroutineApplySite();
  }
  if (auto *arg = SILArgument::isTerminatorResult(value)) {
    if (auto *tbai =
            dyn_cast_or_null<TryBeginApplyInst>(arg->getTerminatorForResult())) {
      if (tbai->getTokenArgument() == arg) {
        return tbai;
      }
    }
  }
  return CoroutineApplySite();
}

CoroutineApplySite CoroutineApplySite::forYieldedValue(SILValue value) {
  if (auto *result = isaResultOf<BeginApplyInst>(value)) {
    auto *bai = result->getParent<BeginApplyInst>();
    if (result->getIndex() < bai->getYieldedValues().size()) {
      return bai;
    }
    return CoroutineApplySite();
  }
  if (auto *arg = SILArgument::isTerminatorResult(value)) {
    if (auto *tbai =
            dyn_cast_or_null<TryBeginApplyInst>(arg->getTerminatorForResult())) {
      if (arg->getParent() == tbai->getNormalBB() &&
          arg->getIndex() < tbai->getNumYields()) {
        return tbai;
      }
    }
  }
  return CoroutineApplySite();
}

bool ApplySite::isAddressable(const Operand &operand) const {
  unsigned calleeArgIndex = getSubstCalleeArgIndex(operand);
  assert(calleeArgIndex >= getSubstCalleeConv().getSILArgIndexOfFirstParam());
  unsigned paramIdx =
    calleeArgIndex - getSubstCalleeConv().getSILArgIndexOfFirstParam();

  CanSILFunctionType calleeType = getSubstCalleeType();
  return calleeType->isAddressable(paramIdx, getFunction());
}
