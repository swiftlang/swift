//===--- ScopeRestrictions.cpp - Scopes referenced from types -------------===//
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

#include "swift/AST/ScopeRestrictions.h"
#include "swift/AST/ASTContext.h"
#include "swift/AST/Attr.h"
#include "swift/AST/Decl.h"
#include "swift/AST/Module.h"
#include "swift/AST/TypeWalker.h"
#include "swift/AST/Types.h"
#include "llvm/ADT/SmallVectorExtras.h"
#include "llvm/Support/raw_ostream.h"

using namespace swift;

void ScopeRef::print(llvm::raw_ostream &os) const {
  switch (getKind()) {
  case Kind::Error:
    os << "<<error scope>>";
    return;
  case Kind::Immortal:
    os << "immortal";
    return;
  case Kind::Param:
    os << "^" << getDepth().Value << "." << getIndex();
    return;
  case Kind::Body:
    os << "^" << getDepth().Value << ".body";
    return;
  case Kind::Local:
    os << "local " << getLocalIndex();
    return;
  case Kind::UnresolvedVariable:
    os << "scopevar " << getUnresolvedVariableIndex();
    return;
  }
  llvm_unreachable("unhandled kind");
}

void ScopeRef::dump() const {
  print(llvm::errs());
  llvm::errs() << "\n";
}

ScopeParamListRepr::ScopeParamListRepr(ArrayRef<Located<ScopeName>> params)
    : NumParams(params.size()) {
  llvm::uninitialized_copy(params, getTrailingObjects());
}

ScopeParamListRepr *
ScopeParamListRepr::create(const ASTContext &ctx,
                           ArrayRef<Located<ScopeName>> params) {
  ASSERT(!params.empty());
  void *mem = ctx.Allocate(totalSizeToAlloc<Located<ScopeName>>(params.size()),
                           alignof(ScopeParamListRepr));
  return new (mem) ScopeParamListRepr(params);
}

bool swift::scopeRestrictionsEnabled(const DeclContext *dc) {
  // TODO: when we serialize this feature, we should check if the feature was
  // used instead of assuming this only applies to main module.
  return dc->getASTContext().LangOpts.hasFeature(Feature::ScopeRestrictions) &&
         dc->getParentModule()->isMainModule();
}

unsigned swift::getNumScopeParams(const NominalTypeDecl *decl) {
  if (!scopeRestrictionsEnabled(decl))
    return 0;
  if (!isa<StructDecl>(decl) && !isa<EnumDecl>(decl))
    return 0;
  // FIXME: Support scope parameters on generic types. Code that rebuilds a
  // nominal type with new generic arguments drops its scopes (e.g.
  // `stripConcurrency`, `TypeOfReference`, `SILTypeSubstitution`).
  if (decl->isGenericContext())
    return 0;
  // A conditionally non-escapable type is restricted by the scopes of its
  // generic arguments instead.
  if (decl->canBeEscapable() != TypeDecl::CanBeInvertible::Never)
    return 0;
  // TODO: Give a type one scope parameter per independently scoped stored
  // property.
  return 1;
}

bool swift::hasScopeUnsaturatedType(Type ty) {
  // Type walks don't look through typealiases.
  return ty->getCanonicalType().findIf([](Type ty) {
    auto *nominal = dyn_cast<NominalType>(ty.getPointer());
    return nominal && !nominal->hasScopeArgs() &&
           getNumScopeParams(nominal->getDecl()) != 0;
  });
}

Type swift::eraseScopes(Type ty) {
  return ty.transformRec([](TypeBase *t) -> std::optional<Type> {
    if (auto *fnTy = dyn_cast<AnyFunctionType>(t)) {
      auto params = fnTy->getParams();
      if (fnTy->getScopeSignature().empty() &&
          llvm::all_of(params,
                       std::mem_fn(&AnyFunctionType::Param::hasBodyAccess)))
        return std::nullopt;
      auto erased = llvm::map_to_vector<4>(
          params, &AnyFunctionType::Param::withBodyAccess);
      std::optional<AnyFunctionType::ExtInfo> info;
      if (fnTy->hasExtInfo())
        info = fnTy->getExtInfo().withScopeSignature(ScopeSignature());
      Type withoutScopeParams;
      if (auto *genericFnTy = dyn_cast<GenericFunctionType>(fnTy))
        withoutScopeParams = GenericFunctionType::get(
            genericFnTy->getGenericSignature(), erased, fnTy->getYields(),
            fnTy->getResult(), info);
      else
        withoutScopeParams = FunctionType::get(erased, fnTy->getYields(),
                                               fnTy->getResult(), info);
      // Erase the scopes within its parameters and result too.
      return eraseScopes(withoutScopeParams);
    }
    auto *nominal = dyn_cast<NominalType>(t);
    if (!nominal || !nominal->hasScopeArgs())
      return std::nullopt;
    return Type(nominal->withoutScopeArgs());
  });
}
