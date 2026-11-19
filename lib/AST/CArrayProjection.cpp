//===--- CArrayProjection.cpp - C array projections -----------------------===//
//
// This source file is part of the Swift.org open source project
//
// Copyright (c) 2026 Apple Inc. and the Swift project authors
// Licensed under Apache License v2.0 with Runtime Library Exception
//
// See https://swift.org/LICENSE.txt for license information
// See https://swift.org/CONTRIBUTORS.txt for the list of Swift project authors
//
//===----------------------------------------------------------------------===//
//
// This file implements helpers for working with declarations that may be C
// array projections.
//
//===----------------------------------------------------------------------===//

#include "swift/AST/CArrayProjection.h"
#include "swift/Basic/LLVM.h"
#include "llvm/Support/ErrorHandling.h"

using namespace swift;

StringRef swift::getCArrayProjectionSpelling(CArrayProjection value) {
  switch (value) {
  case CArrayProjection::Modern: return "modern";
  case CArrayProjection::Legacy: return "legacy";
  case CArrayProjection::HiddenStorage: return "hiddenStorage";
  }
  llvm_unreachable("unknown CArrayProjection");
}
