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
#include "swift/AST/ASTContext.h"
#include "swift/AST/Attr.h"
#include "swift/AST/ClangModuleLoader.h"
#include "swift/AST/Decl.h"
#include "swift/Basic/Assertions.h"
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

std::optional<CArrayProjection>
swift::getFormalCArrayProjection(const Decl *decl) {
  if (!decl)
    return std::nullopt;
  if (auto *attr = decl->getAttrs().getAttribute<CArrayProjectionAttr>())
    return attr->getProjection();
  return std::nullopt;
}

CArrayProjection swift::getEffectiveCArrayProjection(const Decl *decl) {
  return getFormalCArrayProjection(decl).value_or(CArrayProjection::Modern);
}

Decl *swift::detail::getCounterpartCArrayProjectionImpl(const Decl *decl) {
  if (!decl)
    return nullptr;
  auto *attr = decl->getAttrs().getAttribute<CArrayProjectionAttr>();
  return attr ? attr->getCounterpart() : nullptr;
}

Decl *swift::detail::getCArrayProjectionImpl(Decl *decl,
                                             CArrayProjection projection) {
  if (!decl)
    return nullptr;
  auto *attr = decl->getAttrs().getAttribute<CArrayProjectionAttr>();
  if (!attr || attr->getProjection() == projection)
    return decl;

  auto *counterpart = attr->getCounterpart();
  if (!counterpart)
    return nullptr;
  auto *counterpartAttr =
      counterpart->getAttrs().getAttribute<CArrayProjectionAttr>();
  return counterpartAttr && counterpartAttr->getProjection() == projection
             ? counterpart : nullptr;
}

Decl *swift::detail::getCArrayProjectionMatchingImpl(Decl *decl,
                                                     const Decl *reference) {
  auto *attr = reference->getAttrs().getAttribute<CArrayProjectionAttr>();
  return attr ? getCArrayProjectionImpl(decl, attr->getProjection())
              : decl;
}

VarDecl *swift::findStoredCArrayCounterpart(AbstractStorageDecl *storage) {
  auto *var = dyn_cast<VarDecl>(storage);
  if (!var || var->hasStorage())
    return nullptr;

  auto *counterpart = getDeclForCounterpartCArrayProjection(var);
  if (!counterpart || !counterpart->hasStorage())
    return nullptr;

  ASSERT(counterpart->isStatic() == var->isStatic() &&
           counterpart->getDeclContext() == var->getDeclContext() &&
           "counterparts not accessible via same base");

  return counterpart;
}

bool swift::isHiddenCArrayProjection(const Decl *decl) {
  auto *attr = decl->getAttrs().getAttribute<CArrayProjectionAttr>();
  if (!attr)
    return false;

  auto *clangLoader = decl->getASTContext().getClangModuleLoader();
  return clangLoader->getVisibleCArrayProjection() != attr->getProjection();
}

bool swift::isModernOnlyCArrayProjection(const Decl *decl) {
  if (!decl)
    return false;
  auto *attr = decl->getAttrs().getAttribute<CArrayProjectionAttr>();
  if (!attr || attr->getProjection() != CArrayProjection::Modern)
    return false;
  auto *counterpart = attr->getCounterpart();
  return !counterpart ||
         getFormalCArrayProjection(counterpart) ==
             CArrayProjection::HiddenStorage;
}
