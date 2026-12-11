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

#include "llvm/ADT/SmallVector.h"
#include "llvm/ADT/StringRef.h"
#include "llvm/Support/Casting.h"
#include <cstdint>
#include <optional>

namespace swift {

class AbstractStorageDecl;
class Decl;
class ValueDecl;
class VarDecl;

// MARK: - Projection taxonomy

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

/// Returns the C array projection that \p decl is, or \c std::nullopt if it
/// isn't one (i.e. doesn't have any C arrays) or \p decl is null. Use this to
/// test whether a declaration has any projection or to treat the absence of a
/// projection distinctly from any specific projection.
std::optional<CArrayProjection> getFormalCArrayProjection(const Decl *decl);

/// Returns the C array projection that \p decl is, treating a declaration
/// without any C arrays as \c CArrayProjection::Modern . Often used for map
/// keys and comparisons to the current mode.
CArrayProjection getEffectiveCArrayProjection(const Decl *decl);

// MARK: - Looking up other projections

namespace detail {
/// Non-template implementations of the helpers below; use those instead.
Decl *getCounterpartCArrayProjectionImpl(const Decl *decl);
Decl *getCArrayProjectionImpl(Decl *decl, CArrayProjection projection);
Decl *getCArrayProjectionMatchingImpl(Decl *decl, const Decl *reference);
} // end namespace detail

/// The other C array projection of \p decl, or null if \p decl has none (or
/// has no projections at all). To tell a declaration with no projections apart
/// from one with a modern projection only, check whether
/// \c getFormalCArrayProjection() returns \c nullopt ; to get only a legacy or
/// only a hidden storage projection, use \c getDeclForCArrayProjection() .
template <typename DeclTy>
DeclTy *getDeclForCounterpartCArrayProjection(const DeclTy *decl) {
  return llvm::dyn_cast_or_null<DeclTy>(
      detail::getCounterpartCArrayProjectionImpl(decl));
}

/// Switch to the C array projection of \p decl that is \p projection.
///
/// \returns \p decl if it has no C array projections or is already the
///          requested one; otherwise its counterpart if that is the requested
///          projection, or null if the requested projection doesn't exist.
template <typename DeclTy>
DeclTy *getDeclForCArrayProjection(DeclTy *decl, CArrayProjection projection) {
  return llvm::dyn_cast_or_null<DeclTy>(
      detail::getCArrayProjectionImpl(decl, projection));
}

/// Switch to the C array projection of \p decl that is the same as the
/// projection of \p reference.
///
/// \returns \p decl if \p reference has no C array projections; otherwise the
///          same thing as \c getDeclForCArrayProjection() .
template <typename DeclTy>
DeclTy *getDeclForCArrayProjectionMatching(DeclTy *decl,
                                           const ValueDecl *reference) {
  return llvm::dyn_cast_or_null<DeclTy>(
      detail::getCArrayProjectionMatchingImpl(decl, reference));
}

/// Returns \p decl and its C array counterpart (if any), in that order; empty
/// if \p decl is null.
template <typename DeclTy>
llvm::SmallVector<DeclTy *, 2> getDeclsForAllCArrayProjections(DeclTy *decl) {
  auto counterpart = getDeclForCounterpartCArrayProjection(decl);

  if (!decl)
    return {};
  else if (!counterpart)
    return { decl };
  else
    return { decl, counterpart };
}

/// If \p storage is a computed C array property that forwards to a stored
/// property holding its other representation, find that stored property.
VarDecl *findStoredCArrayCounterpart(AbstractStorageDecl *storage);

// MARK: - Checking projection visibility

/// True if \p decl is a C array projection that isn't visible in the current
/// mode (e.g. it's a legacy projection and the modern projection is visible).
bool isHiddenCArrayProjection(const Decl *decl);

/// Whether \p decl is a modern C array projection that has no legacy
/// projection: either it has no counterpart at all, or its only counterpart is
/// hidden storage. (A null \p decl is not.) For example, this is the case for a
/// newtype of a C array that can't be represented in the legacy projection, or
/// a modern accessor of a stored property that has no legacy projection.
bool isModernOnlyCArrayProjection(const Decl *decl);

} // end namespace swift

#endif // SWIFT_AST_CARRAYPROJECTION_H
