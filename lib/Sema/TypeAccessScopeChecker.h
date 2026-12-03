//===--- TypeAccessScopeChecker.h - Computes access for Types ---*- C++ -*-===//
//
// This source file is part of the Swift.org open source project
//
// Copyright (c) 2014 - 2019 Apple Inc. and the Swift project authors
// Licensed under Apache License v2.0 with Runtime Library Exception
//
// See https://swift.org/LICENSE.txt for license information
// See https://swift.org/CONTRIBUTORS.txt for the list of Swift project authors
//
//===----------------------------------------------------------------------===//

#ifndef SWIFT_SEMA_TYPEACCESSSCOPECHECKER_H
#define SWIFT_SEMA_TYPEACCESSSCOPECHECKER_H

#include "TypeCheckAccess.h"
#include "swift/AST/Decl.h"
#include "swift/AST/DeclContext.h"
#include "swift/AST/SourceFile.h"
#include "swift/AST/Type.h"
#include "swift/AST/TypeDeclFinder.h"
#include "swift/AST/TypeRepr.h"

namespace swift {
class SourceFile;

/// Computes the access scope where a Type or TypeRepr is available, which is
/// the intersection of all the scopes where the declarations referenced in the
/// Type or TypeRepr are available.
class TypeAccessScopeChecker {
  const SourceFile *File;
  bool TreatUsableFromInlineAsPublic;
  bool IgnoreImportAccessLevel;
  bool IgnoreDowngradedImportAccess;

  std::optional<AccessScope> Scope = AccessScope::getPublic();

  TypeAccessScopeChecker(const DeclContext *useDC,
                         bool treatUsableFromInlineAsPublic,
                         bool ignoreImportAccessLevel,
                         bool ignoreDowngradedImportAccess)
      : File(useDC->getParentSourceFile()),
        TreatUsableFromInlineAsPublic(treatUsableFromInlineAsPublic),
        IgnoreImportAccessLevel(ignoreImportAccessLevel),
        IgnoreDowngradedImportAccess(ignoreDowngradedImportAccess) {}

  bool visitDecl(const ValueDecl *VD) {
    if (isa<GenericTypeParamDecl>(VD))
      return true;

    bool ignoreImportAccessLevel =
        IgnoreImportAccessLevel ||
        (IgnoreDowngradedImportAccess && File &&
         shouldDowngradeImportAccessDiagnostic(VD, File));
    auto AS = VD->getFormalAccessScope(File, TreatUsableFromInlineAsPublic,
                                       ignoreImportAccessLevel);
    Scope = Scope->intersectWith(AS);
    return Scope.has_value();
  }

public:
  static std::optional<AccessScope>
  getAccessScope(TypeRepr *TR, const DeclContext *useDC,
                 bool treatUsableFromInlineAsPublic = false,
                 bool ignoreImportAccessLevel = false,
                 bool ignoreDowngradedImportAccess = false) {
    TypeAccessScopeChecker checker(useDC, treatUsableFromInlineAsPublic,
                                   ignoreImportAccessLevel,
                                   ignoreDowngradedImportAccess);
    TR->walk(DeclRefTypeReprFinder([&](const DeclRefTypeRepr *typeRepr) {
      return checker.visitDecl(typeRepr->getBoundDecl());
    }));
    return checker.Scope;
  }

  static std::optional<AccessScope>
  getAccessScope(Type T, const DeclContext *useDC,
                 bool treatUsableFromInlineAsPublic = false,
                 bool ignoreImportAccessLevel = false,
                 bool ignoreDowngradedImportAccess = false) {
    TypeAccessScopeChecker checker(useDC, treatUsableFromInlineAsPublic,
                                   ignoreImportAccessLevel,
                                   ignoreDowngradedImportAccess);
    T.walk(SimpleTypeDeclFinder([&](const ValueDecl *VD) {
      if (checker.visitDecl(VD))
        return TypeWalker::Action::Continue;
      return TypeWalker::Action::Stop;
    }));

    return checker.Scope;
  }
};

} // end namespace swift

#endif
