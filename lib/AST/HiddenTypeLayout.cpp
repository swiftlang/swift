//===--- HiddenTypeLayout.cpp - Abstract member layout analysis -----------===//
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

#include "swift/AST/HiddenTypeLayout.h"
#include "swift/AST/Decl.h"
#include "swift/AST/FileUnit.h"
#include "swift/AST/Module.h"
#include "swift/AST/Types.h"
#include "llvm/ADT/SmallPtrSet.h"
#include <functional>

using namespace swift;

static bool referencesHiddenType(Type type, const DeclContext *useDC,
                                 const ModuleDecl *module) {
  auto isHiddenReference = [&](Type component) {
    if (component->is<HiddenType>())
      return true;

    const TypeDecl *decl;
    if (auto *alias = dyn_cast<TypeAliasType>(component.getPointer()))
      decl = alias->getDecl();
    else
      decl = component->getAnyNominal();
    if (!decl)
      return false;

    if (module->isImportedImplementationOnly(decl->getModuleContext(),
                                             /*assumeImported=*/false))
      return true;

    if (!decl->hasClangNode())
      return false;
    auto import = decl->getImportAccessFrom(useDC);
    return import && import->accessLevel < AccessLevel::Public &&
           import->module.importedModule->isClangBridgingHeaderImportModule();
  };

  // Check both alias references and their underlying types. This walks the
  // type expression, not the stored members of its nominal declarations.
  // TODO: Account for hidden dependencies carried only by conformances.
  return type.findIf(isHiddenReference) ||
         Type(type->getCanonicalType()).findIf(isHiddenReference);
}

void swift::forEachRequiredAbstractMemberTypeLayout(
    ModuleDecl *module, ArrayRef<const FileUnit *> files,
    llvm::function_ref<void(
        const AbstractMemberTypeLayoutRequirement &)> callback) {
  llvm::SmallPtrSet<const TypeBase *, 16> visitedTypes;
  llvm::SmallPtrSet<VarDecl *, 16> scheduledProperties;

  std::function<void(Type, NominalTypeDecl *)> visitLayout =
      [&](Type type, NominalTypeDecl *root) {
        if (!visitedTypes.insert(type->getCanonicalType().getPointer()).second)
          return;

        if (auto *tuple = type->getAs<TupleType>()) {
          for (auto element : tuple->getElements())
            visitLayout(element.getType(), root);
          return;
        }

        auto *nominal = type->getAnyNominal();
        if (!isa_and_nonnull<StructDecl, EnumDecl>(nominal))
          return;
        if (nominal->getModuleContext() != module &&
            nominal->isResilient(module, ResilienceExpansion::Minimal))
          return;

        auto substitutions = type->getContextSubstitutionMap();
        if (auto *structure = dyn_cast<StructDecl>(nominal)) {
          for (auto *property : structure->getStoredProperties()) {
            auto fieldType = property->getInterfaceType();
            // The fallback is for the declaration as serialized, not one
            // specialization. Substitutions guide the layout walk below.
            if (referencesHiddenType(fieldType, property->getDeclContext(),
                                     module)) {
              if (property->getModuleContext() == module &&
                  !property->isExposedToClients() &&
                  scheduledProperties.insert(property).second)
                callback({root, property});
              continue;
            }
            visitLayout(fieldType.subst(substitutions), root);
          }
          return;
        }

        // Follow inline payload storage to find structs, but do not attach a
        // fallback to enum cases. Indirect cases store a box, not the payload.
        auto *enumeration = cast<EnumDecl>(nominal);
        if (enumeration->isIndirect())
          return;
        for (auto *element : enumeration->getAllElements()) {
          if (element->isIndirect())
            continue;
          if (auto payload = element->getPayloadInterfaceType())
            if (!referencesHiddenType(payload, element->getDeclContext(),
                                      module))
              visitLayout(payload.subst(substitutions), root);
        }
      };

  std::function<void(Decl *)> processDecl = [&](Decl *decl) {
    if (isa<StructDecl, EnumDecl>(decl)) {
      auto *nominal = cast<NominalTypeDecl>(decl);
      auto access = nominal->getFormalAccessScope(
          /*useDC=*/nullptr, /*treatUsableFromInlineAsPublic=*/true);
      if (access.isPublicOrPackage())
        visitLayout(nominal->getDeclaredInterfaceType(), nominal);
    }

    if (auto *iterable = dyn_cast<IterableDeclContext>(decl)) {
      for (auto *member : iterable->getAllMembers())
        processDecl(member);
    }
  };

  for (auto *file : files) {
    SmallVector<Decl *, 32> fileDecls;
    file->getTopLevelDeclsWithAuxiliaryDecls(fileDecls);
    for (auto *decl : fileDecls)
      processDecl(decl);
  }
}
