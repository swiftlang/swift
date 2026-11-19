//===--- CArrayProjection.h - C array projections ---------------*- C++ -*-===//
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
// This file declares CArrayProjection, which describes the different forms in
// which an imported C array can be represented, and helpers for working with
// declarations that may be C array projections.
//
//===----------------------------------------------------------------------===//

#ifndef SWIFT_AST_CARRAYPROJECTION_H
#define SWIFT_AST_CARRAYPROJECTION_H

#include "llvm/ADT/StringRef.h"
#include <cstdint>

namespace swift {

/// Which of the C array projections the declaration in question belongs to.
///
/// This type is sometimes used to indicate which counterpart projections ought
/// to be imported; in that context, \c Modern is a sentinel indicating that
/// no C arrays are involved and no special behavior is needed. The order of
/// the cases is significant for this type of logic.
enum class CArrayProjection : uint8_t {
  /// The modern projection, using an \c InlineArray . To avoid introducing
  /// dependencies on \c InlineArray 's type metadata, a modern projection of a
  /// \c VarDecl is always computed, never stored.
  Modern = 0,
  /// The legacy projection, using a homogeneous tuple.
  Legacy = 1,
  /// The hidden storage projection, using \c Builtin.FixedArray . Hidden
  /// storage is used when a stored C array property has no legacy projection.
  HiddenStorage = 2
};

llvm::StringRef getCArrayProjectionSpelling(CArrayProjection value);

} // end namespace swift

#endif // SWIFT_AST_CARRAYPROJECTION_H
