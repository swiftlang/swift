//===--- ClangLookup.cpp - Lookup in entities imported from Clang ---------===//
//
// This source file is part of the Swift.org open source project
//
// Copyright (c) 2014 - 2018 Apple Inc. and the Swift project authors
// Licensed under Apache License v2.0 with Runtime Library Exception
//
// See https://swift.org/LICENSE.txt for license information
// See https://swift.org/CONTRIBUTORS.txt for the list of Swift project authors
//
//===----------------------------------------------------------------------===//
//
// This file contains facilities for name lookup in entites imported from Clang
//
//===----------------------------------------------------------------------===//

#include "ClangSynthesizedDecls.h"
#include "ImporterImpl.h"
#include "SwiftDeclSynthesizer.h"
#include "SwiftLookupTable.h"
#include "swift/AST/ASTContext.h"
#include "swift/AST/Builtins.h"
#include "swift/AST/ClangModuleLoader.h"
#include "swift/AST/ConcreteDeclRef.h"
#include "swift/AST/Decl.h"
#include "swift/AST/DiagnosticEngine.h"
#include "swift/AST/Evaluator.h"
#include "swift/AST/ImportCache.h"
#include "swift/AST/LifetimeDependence.h"
#include "swift/AST/Module.h"
#include "swift/AST/ModuleNameLookup.h"
#include "swift/AST/NameLookup.h"
#include "swift/AST/NameLookupRequests.h"
#include "swift/AST/PrettyStackTrace.h"
#include "swift/AST/SourceFile.h"
#include "swift/AST/Type.h"
#include "swift/AST/TypeCheckRequests.h"
#include "swift/AST/Types.h"
#include "swift/Basic/LLVM.h"
#include "swift/Basic/Statistic.h"
#include "swift/ClangImporter/ClangImporter.h"
#include "swift/ClangImporter/ClangImporterRequests.h"
#include "swift/ClangImporter/ClangModule.h"
#include "swift/Subsystems.h"
#include "clang/AST/ASTContext.h"
#include "clang/AST/Attr.h"
#include "clang/AST/CXXInheritance.h"
#include "clang/AST/Decl.h"
#include "clang/AST/DeclBase.h"
#include "clang/AST/DeclCXX.h"
#include "clang/AST/DeclTemplate.h"
#include "clang/AST/DeclarationName.h"
#include "clang/AST/ExprCXX.h"
#include "clang/AST/Mangle.h"
#include "clang/AST/Type.h"
#include "clang/Basic/Specifiers.h"
#include "clang/Index/IndexingAction.h"
#include "clang/Sema/DynamicAllocationArgumentsCXX.h"
#include "clang/Sema/Lookup.h"
#include "clang/Sema/Sema.h"
#include "clang/Serialization/ASTReader.h"
#include "clang/Serialization/ASTWriter.h"
#include "llvm/ADT/MapVector.h"
#include "llvm/ADT/STLExtras.h"
#include "llvm/ADT/SetVector.h"
#include "llvm/ADT/SmallVector.h"
#include "llvm/ADT/StringSwitch.h"
#include "llvm/ADT/iterator_range.h"
#include <string>
#include <utility>

using namespace swift;

namespace {
/// Collects name lookup results into the given tiny vector, for use in the
/// various ClangImporter lookup routines.
///
/// Validates that the name we looked up matches the resulting imported name.
class CollectLookupResults {
  /// Match by base name, since that is what MemberLookupTable is keyed on for
  /// laziness (i.e., see type of MemberLookupTable::isLazilyComplete).
  DeclBaseName name;
  TinyPtrVector<ValueDecl *> &result;
  ClangImporter::Implementation &impl;

public:
  CollectLookupResults(DeclBaseName name, TinyPtrVector<ValueDecl *> &result,
                       ClangImporter::Implementation &impl)
      : name(name), result(result), impl(impl) {}

  /// Adds \p imported and its other C array projection (if any), along with
  /// the alternates and macro-expanded auxiliary decls of each.
  void add(ValueDecl *imported) {
    for (auto *projection : getDeclsForAllCArrayProjections(imported)) {
      addExactly(projection);

      // A Clang declaration can be imported under more than one name; the
      // '__<name>Unsafe' migration stub of an unsafe C++ method is one such
      // alternate, and only the alternate carries the name being looked up
      // here.
      //
      // Only consider alternates declared alongside 'imported'. Other kinds of
      // alternate are re-parented elsewhere -- an anonymous enum constant, for
      // instance, is imported both at module scope and as a member of the
      // enclosing struct.
      for (auto *alternate : impl.getAlternateDecls(projection)) {
        if (alternate->getBaseName() == name &&
            alternate->getDeclContext() == imported->getDeclContext())
          addExactly(alternate);
      }
    }
  }

  /// Adds just \p imported, along with its macro-expanded auxiliary decls, but
  /// not its alternates or other C array projection. Use this when the caller
  /// is already visiting every projection it wants reported.
  void addExactly(ValueDecl *imported) {
    if (imported->getBaseName() == name)
      result.push_back(imported);

    // Expand any macros introduced by the Clang importer.
    imported->visitAuxiliaryDecls([&](Decl *decl) {
      auto valueDecl = dyn_cast<ValueDecl>(decl);
      if (!valueDecl)
        return;

      // Bail out if the auxiliary decl was not produced by a macro.
      auto module = decl->getDeclContext()->getParentModule();
      auto *sf = module->getSourceFileContainingLocation(decl->getLoc());
      if (!sf || sf->Kind != SourceFileKind::MacroExpansion)
        return;

      // Only produce results that match the requested name.
      if (valueDecl->getBaseName() != name)
        return;

      result.push_back(valueDecl);
    });
  }
};
} // anonymous namespace

static SmallVector<const clang::NamedDecl *, 4>
directRecordMemberLookup(ClangImporter &Importer,
                         const clang::RecordDecl *whereDecl, DeclName name,
                         UnifiedStatsReporter *stats) {
  SmallVector<const clang::NamedDecl *, 4> result;

  // Class template instances (and member classes instantiated with them)
  // aren't in the lookup table. Import all member names to figure out which
  // imported names we're looking for.
  auto *cxxWhereDecl = dyn_cast<clang::CXXRecordDecl>(whereDecl);
  if (isa<clang::ClassTemplateSpecializationDecl>(whereDecl) ||
      (cxxWhereDecl && cxxWhereDecl->getInstantiatedFromMemberClass())) {
    // TODO: we could make this faster if we can cache class templates in the
    //       lookup table as well.

    auto considerMember = [&](const clang::NamedDecl *namedDecl) {
      if (stats)
        ++stats->getFrontendCounters()
              .ClangRecordMemberLookupTemplateMembersScanned;

      auto memberName = Importer.importName(namedDecl);
      if (!memberName)
        return;

      // Use the base names here because *sometimes* our input name won't have
      // any arguments.
      if (name.getBaseName() == memberName.getBaseName())
        result.push_back(namedDecl);
    };

    for (auto *member : whereDecl->decls()) {
      auto *ND = dyn_cast<clang::NamedDecl>(member);
      if (!ND)
        continue;

      considerMember(ND);

      // Unscoped enums have their enumerators in the enclosing record.
      if (auto *ED = dyn_cast<clang::EnumDecl>(ND); ED && !ED->isScoped())
        for (auto *ECD : ED->enumerators())
          considerMember(ECD);
    }

    return result;
  }

  auto *clangModule =
      importer::getClangOwningModule(whereDecl, whereDecl->getASTContext());

  auto *lookupTable = Importer.findLookupTable(clangModule);

  auto foundDecls = lookupTable->lookup(SerializedSwiftName(name.getBaseName()),
                                        EffectiveClangContext());

  // lookup() just gives us all decls in the module of the given name.
  // Make sure that `whereDecl` is the parent of all the members we found.
  auto *whereCanonical = whereDecl->getCanonicalDecl();

  // The same Clang decl can appear under multiple contexts, so dedup.
  llvm::SmallPtrSet<const clang::NamedDecl *, 4> seen;
  for (auto entry : foundDecls) {
    auto *found = dyn_cast<clang::NamedDecl *>(entry);
    if (!found)
      continue; // What we found wasn't a NamedDecl
    if (!seen.insert(found).second)
      continue; // Already saw this Clang decl via a different context entry

    if (stats)
      ++stats->getFrontendCounters().ClangRecordMemberLookupCandidates;

    auto *foundCtx = found->getNonTransparentDeclContext();
    if (auto *foundCtxDecl = dyn_cast<clang::RecordDecl>(foundCtx)) {
      // Context of found decl is also a decl; compare canonical decl of each
      if (foundCtxDecl->getCanonicalDecl() == whereCanonical) {
        if (stats)
          ++stats->getFrontendCounters().ClangRecordMemberLookupMatched;
        result.push_back(found);
      }
    }
  }

  return result;
}

TinyPtrVector<ValueDecl *> CXXNamespaceMemberLookup::evaluate(
    Evaluator &evaluator, CXXNamespaceMemberLookupDescriptor desc) const {
  DeclName name = desc.name;
  auto &ctx = desc.namespaceDecl->getASTContext();

  auto *theNamespace =
      cast<clang::NamespaceDecl>(desc.namespaceDecl->getClangDecl())
          ->getCanonicalDecl();

  TinyPtrVector<ValueDecl *> result;

  auto &Importer = *static_cast<ClangImporter *>(ctx.getClangModuleLoader());

  // Namespace members are recorded in the lookup table of the module that owns
  // the enclosing namespace redeclaration. The bridging header table holds
  // members of namespaces declared in the bridging header, and entries added
  // while importing (e.g. operators of class template instantiations).
  llvm::SmallSetVector<SwiftLookupTable *, 4> lookupTables;
  lookupTables.insert(Importer.findLookupTable(nullptr));
  for (auto *redecl : theNamespace->redecls()) {
    if (auto *owningModule = redecl->getOwningModule())
      if (auto *table = Importer.findLookupTable(owningModule))
        lookupTables.insert(table);
  }

  CollectLookupResults collector(name.getBaseName(), result, Importer.Impl);
  llvm::SmallPtrSet<clang::Decl *, 8> seenDecls;
  for (auto *lookupTable : lookupTables) {
    auto foundDecls =
        lookupTable->lookup(SerializedSwiftName(name.getBaseName()),
                            EffectiveClangContext());
    for (SwiftLookupTable::SingleEntry foundEntry : foundDecls) {
      auto *foundDecl = dyn_cast<clang::NamedDecl *>(foundEntry);
      if (!foundDecl)
        continue; // What we found wasn't a NamedDecl
      // Different tables may record different redeclarations of one entity.
      if (!seenDecls.insert(foundDecl->getCanonicalDecl()).second)
        continue;

      if (auto *stats = ctx.Stats)
        ++stats->getFrontendCounters().ClangNamespaceMemberLookupCandidates;

      auto *foundCtx = foundDecl->getNonTransparentDeclContext();

      bool wasFound = false;
      while (auto *foundNamespace = dyn_cast<clang::NamespaceDecl>(foundCtx)) {
        // Compare theNamespace with the namespace enclosing the found decl,
        // as well as any outer namespaces if it is inline.
        if (foundNamespace->getCanonicalDecl() == theNamespace) {
          wasFound = true;
          break;
        }

        if (!foundNamespace->isInline())
          break;

        foundCtx = foundNamespace->getParent();
      }

      if (!wasFound)
        continue;

      if (auto *stats = ctx.Stats)
        ++stats->getFrontendCounters().ClangNamespaceMemberLookupMatched;

      if (auto *importedDecl = Importer.importDeclDirectly(foundDecl))
        collector.add(cast<ValueDecl>(importedDecl));
    }
  }
  return result;
}

void importer::forEachCXXNamespaceMember(
    EnumDecl *namespaceEnum, llvm::function_ref<void(ValueDecl *)> emit,
    bool includeSpecializations, bool includeOtherModules) {
  auto *namespaceDecl =
      cast<clang::NamespaceDecl>(namespaceEnum->getClangDecl());
  auto &ctx = namespaceEnum->getASTContext();
  auto *importer = static_cast<ClangImporter *>(ctx.getClangModuleLoader());

  // Keep track of which names we've seen and which decls we've imported.
  // When we lookup a member by name, we import all of them at once.
  llvm::SmallDenseSet<DeclName, 16> seenNames;
  llvm::SmallPtrSet<Decl *, 16> seenImports;

  auto importMember = [&](const clang::NamedDecl *nd) {
    DeclName importedName = importer->importName(nd);
    if (!importedName || !seenNames.insert(importedName).second)
      return;

    auto importedMembers = evaluateOrDefault(
        ctx.evaluator,
        CXXNamespaceMemberLookup({namespaceEnum, importedName}),
        {});

    for (auto *imported : importedMembers) {
      if (seenImports.insert(imported).second)
        emit(imported);
    }
  };

  // If this is non-null, we will only import members from that module
  const clang::Module *owningModule = nullptr;
  if (!includeOtherModules && namespaceDecl->getOwningModule())
    owningModule = namespaceDecl->getOwningModule()->getTopLevelModule();

  auto importSpecializations = [&](const clang::ClassTemplateDecl *tmpl) {
    if (!includeSpecializations)
      return;

    // Add all specializations to a worklist so we don't accidentally mutate
    // the list of decls we're iterating over.
    llvm::SmallPtrSet<const clang::ClassTemplateSpecializationDecl *, 16>
        specWorklist;
    specWorklist.insert_range(tmpl->specializations());

    for (auto *spec : specWorklist) {
      auto *imported = importer->importDeclDirectly(spec);
      if (imported && seenImports.insert(imported).second)
        emit(cast<ValueDecl>(imported));
    }
  };

  auto Redecls =
      llvm::SmallVector<clang::NamespaceDecl *, 32>(namespaceDecl->redecls());
  llvm::stable_sort(Redecls, [&](auto *LHS, auto *RHS) {
    // Sort according to module name, if any (a namespace redeclaration will not
    // have an owning Clang module if it is declared in a bridging header).
    if (!LHS->getOwningModule() || !RHS->getOwningModule())
      return (bool)LHS->getOwningModule() < (bool)RHS->getOwningModule();
    return LHS->getOwningModule()->Name < RHS->getOwningModule()->Name;
  });

  for (auto *redecl : Redecls) {
    // Skip namespace declarations that come from other top-level modules
    // if there's such a requirement (i.e., if owningModule is non-null)
    if (owningModule && redecl->getOwningModule() &&
        owningModule != redecl->getOwningModule()->getTopLevelModule())
      continue;

    for (auto *member : redecl->decls()) {
      if (auto *classTemplate = dyn_cast<clang::ClassTemplateDecl>(member)) {
        importSpecializations(classTemplate);
      }

      if (auto *nd = dyn_cast<clang::NamedDecl>(member)) {
        importMember(nd);
      }

      // Unscoped enums have their enumerators present in the parent namespace.
      if (auto *ed = dyn_cast<clang::EnumDecl>(member); ed && !ed->isScoped()) {
        for (const auto *ecd : ed->enumerators())
          importMember(ecd);
      }
    }
  }
}

void ClangImporter::Implementation::defineConstructorIfNeeded(
    const clang::CXXConstructorDecl *ctor) {
  if (ctor->isDeleted() || ctor->isInvalidDecl())
    return;
  auto *mutableCtor = const_cast<clang::CXXConstructorDecl *>(ctor);
  // Note: we check doesThisDeclarationHaveABody() here because that's what
  // DefineImplicitDefaultConstructor() checks.
  if (ctor->isDefaultConstructor() && ctor->isDefaulted() &&
      !ctor->doesThisDeclarationHaveABody()) {
    getClangSema().DefineImplicitDefaultConstructor(ctor->getLocation(),
                                                    mutableCtor);
  } else if (ctor->isInheritingConstructor() && !ctor->isDefined()) {
    getClangSema().DefineInheritingConstructor(
        ctor->getInheritedConstructor().getShadowDecl()->getLocation(),
        mutableCtor);
  }
}

void ClangImporter::Implementation::declareImplicitConstructors(
    const clang::CXXRecordDecl *record) {
  // LLDB can import C++ records without C++ interop (e.g., from DWARF), where
  // declaring their members can crash Clang's Sema.
  if (!SwiftContext.LangOpts.EnableCXXInterop)
    return;

  record = record->getDefinition();
  if (!record)
    return;

  bool needsDefaultCtor = record->needsImplicitDefaultConstructor(),
       hasInheritedCtors = record->hasInheritedConstructor();
  if (!needsDefaultCtor && !hasInheritedCtors)
    return;

  if (!importer::canDeclareSpecialMembers(record))
    return;

  if (needsDefaultCtor) {
    getClangSema().DeclareImplicitDefaultConstructor(
        const_cast<clang::CXXRecordDecl *>(record));
  }

  if (hasInheritedCtors) {
    llvm::SmallVector<clang::ConstructorUsingShadowDecl *, 4> shadows;
    for (auto *member : record->decls()) {
      auto *shadow = dyn_cast<clang::ConstructorUsingShadowDecl>(member);
      if (!shadow)
        continue;
      auto *tgt = dyn_cast<clang::CXXConstructorDecl>(shadow->getTargetDecl());
      if (tgt && !tgt->isDeleted() && !tgt->isCopyConstructor() &&
          !tgt->isMoveConstructor()) {
        shadows.push_back(shadow);
      }
    }

    for (auto *shadow : shadows) {
      // Declares the inherited constructor, or returns the existing one.
      (void)getClangSema().findInheritingConstructor(
          shadow->getLocation(),
          cast<clang::CXXConstructorDecl>(shadow->getTargetDecl()), shadow);
    }
  }
}

/// Look up the C++ constructors and static member functions of
/// \a cxxRecordDecl, a value type, that are imported as its initializers,
/// adding them to \a collector.
static void lookupCXXConstructors(ClangImporter::Implementation &Impl,
                                  const clang::CXXRecordDecl *cxxRecordDecl,
                                  bool skipIfNonPublic,
                                  CollectLookupResults &collector) {
  Impl.declareImplicitConstructors(cxxRecordDecl);

  for (const auto *member : cxxRecordDecl->decls()) {
    if (isa<clang::FriendDecl>(member))
      // SWIFT_NAME("init(...)") on a friend function is not supported
      continue;

    const auto *asWritten = member;
    if (const auto *ftd = dyn_cast<clang::FunctionTemplateDecl>(member))
      // Look through member function template at the underlying function decl
      asWritten = ftd->getTemplatedDecl();

    // Only a member function can be imported as an initializer: either a C++
    // constructor or a static member function renamed to 'init(...)'
    const auto *method = dyn_cast<clang::CXXMethodDecl>(asWritten);
    if (!method)
      continue;

    if (auto *ctor = dyn_cast<clang::CXXConstructorDecl>(method)) {
      if (ctor->isCopyOrMoveConstructor())
        // Copy and move constructors are reflected in the value witness table
        // rather than imported as initializers
        continue;
    } else if (!method->isStatic()) {
      continue;
    }

    // Check that this member really is imported as an initializer
    auto importedName = Impl.importFullName(method, Impl.CurrentVersion);
    if (!importedName.getDeclName().getBaseName().isConstructor())
      continue;

    auto nonPublic = method->getAccess() == clang::AS_private ||
                     method->getAccess() == clang::AS_protected;
    if (skipIfNonPublic && nonPublic)
      continue;

    if (method->isInvalidDecl())
      continue;

    if (auto *imported = cast_or_null<ValueDecl>(Impl.importDecl(
            cast<clang::NamedDecl>(member), Impl.CurrentVersion)))
      collector.add(imported);
  }
}

/// Look up the static member functions of \a cxxRecordDecl, a foreign reference
/// type, that are imported as its initializers, adding them to \a collector.
///
/// An FRT's C++ constructors are not imported as initializers directly (though
/// its initializers are static factories synthesized from them).
static void
lookupUserProvidedFRTFactories(ClangImporter::Implementation &Impl,
                               const clang::CXXRecordDecl *cxxRecordDecl,
                               bool skipIfNonPublic,
                               CollectLookupResults &collector) {
  for (const auto *member : cxxRecordDecl->decls()) {
    if (isa<clang::FriendDecl>(member))
      // SWIFT_NAME("init(...)") on a friend function is not supported
      continue;

    const auto *asWritten = member;
    // Look through member function template at the underlying function decl
    if (const auto *ftd = dyn_cast<clang::FunctionTemplateDecl>(member))
      asWritten = ftd->getTemplatedDecl();

    const auto *method = dyn_cast<clang::CXXMethodDecl>(asWritten);
    if (!method || !method->isStatic())
      continue;

    auto nonPublic = method->getAccess() == clang::AS_private ||
                     method->getAccess() == clang::AS_protected;
    if (skipIfNonPublic && nonPublic)
      continue;

    if (method->isInvalidDecl())
      continue;

    // Check that this member really is imported as an initializer
    auto importedName = Impl.importFullName(method, Impl.CurrentVersion);
    if (!importedName.getDeclName().getBaseName().isConstructor())
      continue;

    if (auto *imported = cast_or_null<ValueDecl>(Impl.importDecl(
            cast<clang::NamedDecl>(member), Impl.CurrentVersion)))
      collector.add(imported);
  }
}

/// Look up the initializers of \a recordDecl, i.e., the members that are
/// imported under the base name 'init', including constructors of value types
/// and static factory functions of foreign reference types.
///
/// Note that this lookup does not need to look at \a recordDecl's bases because
/// constructors are not implicitly inherited. Inherited static factories
/// functions are not supported.
static TinyPtrVector<ValueDecl *>
lookupClangConstructors(ClangImporter::Implementation &Impl,
                        NominalTypeDecl *recordDecl, bool skipIfNonPublic) {
  TinyPtrVector<ValueDecl *> result;
  CollectLookupResults collector(DeclBaseName::createConstructor(), result,
                                 Impl);

  if (auto *cxxRecordDecl =
          dyn_cast<clang::CXXRecordDecl>(recordDecl->getClangDecl())) {
    if (auto *definition = cxxRecordDecl->getDefinition()) {
      if (isa<ClassDecl>(recordDecl))
        lookupUserProvidedFRTFactories(Impl, definition, skipIfNonPublic,
                                       collector);
      else
        lookupCXXConstructors(Impl, definition, skipIfNonPublic, collector);
    }
  }

  if (auto *classDecl = dyn_cast<ClassDecl>(recordDecl)) {
    for (auto *factory : Impl.lookupAndImportFRTFactories(classDecl))
      collector.add(factory);
  } else if (auto *structDecl = dyn_cast<StructDecl>(recordDecl)) {
    if (auto *closureInit = Impl.lookupAndImportClosureInit(structDecl))
      collector.add(closureInit);
    for (auto *init : Impl.lookupAndImportUnionFieldInits(structDecl))
      collector.add(init);
    if (auto *zeroInit = Impl.lookupAndImportZeroInit(structDecl))
      collector.add(zeroInit);
    if (auto *memberwiseInit = Impl.lookupAndImportMemberwiseInit(structDecl))
      collector.add(memberwiseInit);
  }

  return result;
}

/// Whether \a ctor can be the basis of a synthesized static factory.
static bool isFRTFactoryCandidate(const clang::CXXConstructorDecl *ctor) {
  return !ctor->isDeleted() && ctor->getAccess() != clang::AS_private &&
         ctor->getAccess() != clang::AS_protected &&
         !ctor->isCopyOrMoveConstructor() && !ctor->isVariadic();
}

/// The constructors of \a record to synthesize static factories from, or none
/// if it should not get any: it must not provide its own factories, and must
/// have a usable operator new to allocate with.
static SmallVector<clang::CXXConstructorDecl *, 4>
getFRTFactoryCandidates(ClangImporter::Implementation &Impl,
                        const clang::CXXRecordDecl *record) {
  if (!record->isCompleteDefinition() || record->isAbstract())
    return {};

  Impl.declareImplicitConstructors(record);

  SmallVector<clang::CXXConstructorDecl *, 4> candidates;
  for (auto *ctor : record->ctors())
    if (isFRTFactoryCandidate(ctor))
      candidates.push_back(ctor);
  if (candidates.empty())
    return {};

  // A user-provided static factory is a static member function (or member
  // function template) that is imported as an initializer.
  bool hasUserProvidedStaticFactory =
      llvm::any_of(record->decls(), [&](const clang::Decl *member) {
        const auto *method =
            dyn_cast_or_null<clang::CXXMethodDecl>(member->getAsFunction());
        return method && method->isStatic() &&
               Impl.importFullName(method, Impl.CurrentVersion)
                   .getDeclName()
                   .getBaseName()
                   .isConstructor();
      });
  if (hasUserProvidedStaticFactory)
    return {};

  clang::Sema &S = Impl.getClangSema();

  if (clang::Sema::SFINAETrap trap(S);
      !S.hasReachableDefinition(const_cast<clang::CXXRecordDecl *>(record)))
    return {};

  clang::ImplicitAllocationParameters IAP(clang::AlignedAllocationMode::No);
  clang::Sema::SFINAETrap trap(S);
  auto foundAllocation = S.FindAllocationFunctions(
      record->getLocation(), clang::SourceRange(),
      clang::AllocationFunctionScope::Both,
      clang::AllocationFunctionScope::Both,
      record->getASTContext().getCanonicalTagType(record), /*IsArray=*/false,
      IAP, clang::MultiExprArg(), /*Diagnose=*/false);
  if (trap.hasErrorOccurred() || !foundAllocation)
    return {};

  clang::FunctionDecl *operatorNew = foundAllocation->OperatorNew;
  if (!operatorNew || operatorNew->isDeleted() ||
      operatorNew->getAccess() == clang::AS_private ||
      operatorNew->getAccess() == clang::AS_protected)
    return {};

  return candidates;
}

/// Create the declaration of a static factory of \a record that returns a new
/// object constructed with \a ctor, without its body. \a index distinguishes
/// the names of the factories synthesized for \a record.
static clang::CXXMethodDecl *
createFRTFactoryDecl(ClangImporter::Implementation &Impl,
                     const clang::CXXRecordDecl *record,
                     clang::CXXConstructorDecl *ctor, unsigned index,
                     clang::QualType returnType) {
  clang::ASTContext &clangCtx = record->getASTContext();
  clang::IdentifierTable &clangIdents = clangCtx.Idents;
  clang::SourceLocation recordLoc = record->getLocation();
  unsigned numParams = ctor->getNumParams();

  std::string funcName = "__returns_" + record->getNameAsString();
  if (numParams > 0)
    funcName += "_" + std::to_string(numParams) + "_params";
  funcName += "_" + std::to_string(index);

  clang::QualType funcTy = clangCtx.getFunctionType(
      returnType,
      ctor->getType()->castAs<clang::FunctionProtoType>()->getParamTypes(),
      clang::FunctionProtoType::ExtProtoInfo());

  auto beginLoc = ctor->getBeginLoc(), endLoc = ctor->getEndLoc(),
       nameLoc = ctor->getNameInfo().getLoc();
  if (beginLoc.isInvalid() || endLoc.isInvalid() || nameLoc.isInvalid())
    beginLoc = endLoc = nameLoc = recordLoc;

  auto *factory = clang::CXXMethodDecl::Create(
      clangCtx, const_cast<clang::CXXRecordDecl *>(record), beginLoc,
      clang::DeclarationNameInfo(&clangIdents.get(funcName), nameLoc), funcTy,
      clangCtx.getTrivialTypeSourceInfo(funcTy), clang::SC_Static,
      /*UsesFPIntrin=*/false, /*isInline=*/true,
      clang::ConstexprSpecKind::Unspecified, endLoc);
  factory->setAccess(clang::AS_public);

  // Mirror the constructor's parameters, and spell them in the Swift name.
  llvm::SmallVector<clang::ParmVarDecl *, 4> params;
  std::string swiftName = "init(";
  for (unsigned i = 0; i < numParams; ++i) {
    auto *ctorParam = ctor->getParamDecl(i);
    clang::QualType paramTy = ctorParam->getType();

    auto *paramIdent = ctorParam->getIdentifier();
    if (!paramIdent)
      paramIdent = &clangIdents.get("__unnamed_param_" + std::to_string(i));

    auto paramBeginLoc = ctorParam->getBeginLoc(),
         paramEndLoc = ctorParam->getEndLoc();
    if (paramBeginLoc.isInvalid() || paramEndLoc.isInvalid())
      paramBeginLoc = paramEndLoc = recordLoc;

    clang::Expr *defaultArg = nullptr;
    if (ctorParam->hasDefaultArg() && Impl.isDefaultArgSafeToImport(ctorParam))
      defaultArg = ctorParam->getDefaultArg();

    auto *param = clang::ParmVarDecl::Create(
        clangCtx, factory, paramBeginLoc, paramEndLoc, paramIdent, paramTy,
        clangCtx.getTrivialTypeSourceInfo(paramTy), clang::SC_None, defaultArg);
    param->setScopeInfo(/*scopeDepth=*/0, /*parameterIndex=*/i);
    if (importer::hasUnsafeAPIAttr(ctorParam))
      param->addAttr(clang::SwiftAttrAttr::Create(clangCtx, "import_unsafe"));
    param->setIsUsed();
    params.push_back(param);

    swiftName += paramTy->isRValueReferenceType() ? "consuming:" : "_:";
  }
  swiftName += ")";
  factory->setParams(params);

  auto ownership = importer::ReturnOwnershipInfo(ctor);
  if (ownership.hasReturnsRetained)
    factory->addAttr(
        clang::SwiftAttrAttr::Create(clangCtx, "returns_retained"));
  if (ownership.hasReturnsUnretained)
    factory->addAttr(
        clang::SwiftAttrAttr::Create(clangCtx, "returns_unretained"));
  for (auto *attr : ctor->attrs())
    if (isa<clang::AvailabilityAttr, clang::DeprecatedAttr,
            clang::UnavailableAttr>(attr))
      factory->addAttr(attr->clone(clangCtx));

  factory->addAttr(clang::SwiftNameAttr::Create(clangCtx, swiftName));
  factory->addAttr(clang::NoDebugAttr::CreateImplicit(clangCtx));
  factory->setImplicit();
  factory->setImplicitlyInline();
  return factory;
}

/// Give \a factory a body that returns 'new Record(args...)', forwarding the
/// factory's parameters to \a ctor. Returns false if that fails.
static bool buildFRTFactoryBody(ClangImporter::Implementation &Impl,
                                clang::CXXMethodDecl *factory,
                                clang::CXXConstructorDecl *ctor) {
  if (ctor->isInvalidDecl())
    return false;

  clang::ASTContext &clangCtx = factory->getASTContext();
  clang::Sema &S = Impl.getClangSema();
  const clang::CXXRecordDecl *record = factory->getParent();
  clang::QualType recordTy = clangCtx.getCanonicalTagType(record);

  auto ctorArgs = importer::buildClangForwardingArgs(
      clangCtx, S, factory->parameters(), factory->getLocation(), Impl);
  llvm::SmallVector<clang::Expr *, 4> ctorArgsToAdd;
  if (S.CompleteConstructorCall(ctor, recordTy, ctorArgs, ctor->getLocation(),
                                ctorArgsToAdd))
    return false;

  // Clang defines ctor here if needed, so pass a valid location for diagnostics
  clang::ExprResult ctorExpr = S.BuildCXXConstructExpr(
      ctor->getLocation(), recordTy, ctor, /*Elidable=*/false, ctorArgsToAdd,
      /*HadMultipleCandidates=*/false,
      /*IsListInitialization=*/false, /*IsStdInitListInitialization=*/false,
      /*RequiresZeroInit=*/false, clang::CXXConstructionKind::Complete,
      clang::SourceRange());
  if (ctorExpr.isInvalid())
    return false;

  // BuildCXXNew() needs some valid location (here, the record's) to determine
  // the CXXNewInitializationStyle.
  clang::ExprResult newExpr = S.BuildCXXNew(
      clang::SourceRange(), /*UseGlobal=*/false, clang::SourceLocation(), {},
      clang::SourceLocation(), clang::SourceRange(), recordTy,
      clangCtx.getTrivialTypeSourceInfo(recordTy), std::nullopt,
      record->getLocation(), ctorExpr.get());
  if (newExpr.isInvalid())
    return false;

  clang::Stmt *returnStmt =
      importer::createClangReturnStmt(clangCtx, newExpr.get());
  factory->setBody(clang::CompoundStmt::Create(
      clangCtx, {returnStmt}, clang::FPOptionsOverride(),
      clang::SourceLocation(), clang::SourceLocation()));
  return true;
}

/// Synthesize static factories for a C++ foreign reference type, one for each
/// eligible constructor.
static SmallVector<clang::CXXMethodDecl *, 4>
synthesizeFRTFactories(ClangImporter::Implementation &Impl,
                       const clang::CXXRecordDecl *record) {
  SmallVector<clang::CXXMethodDecl *, 4> clangFactories;
  auto candidates = getFRTFactoryCandidates(Impl, record);
  if (candidates.empty())
    return clangFactories;

  clang::ASTContext &clangCtx = record->getASTContext();
  clang::Sema &clangSema = Impl.getClangSema();

  // The factories return a _Nonnull pointer to the new object.
  clang::QualType returnTy =
      clangCtx.getPointerType(clangCtx.getCanonicalTagType(record));
  bool nullabilityCannotBeAdded =
      clangSema.CheckImplicitNullabilityTypeSpecifier(
          returnTy, clang::NullabilityKind::NonNull, record->getLocation(),
          /*isParam=*/false, /*OverrideExisting=*/true);
  ASSERT(!nullabilityCannotBeAdded &&
         "failed to add _Nonnull to the return type of static factories");

  unsigned index = 0;
  for (auto *ctor : candidates) {
    // Skip this constructor if synthesizing its factory hits a SFINAE error.
    clang::Sema::SFINAETrap trap(clangSema);
    auto *factory = createFRTFactoryDecl(Impl, record, ctor, ++index, returnTy);
    if (buildFRTFactoryBody(Impl, factory, ctor) && !trap.hasErrorOccurred()) {
      Impl.foreignReferenceFactoryToOriginalConstructor[factory] = ctor;
      clangFactories.push_back(factory);
    }
  }
  return clangFactories;
}

ClangImporter::Implementation::ClangRecordInfo &
ClangImporter::Implementation::getRecordInfo(const clang::RecordDecl *record) {
  auto *&info =
      ImportedRecords[cast<clang::RecordDecl>(record->getCanonicalDecl())];
  if (!info)
    info = SwiftContext.Allocate<ClangRecordInfo>();
  return *info;
}

void ClangImporter::Implementation::resetRecordInfo(
    const clang::RecordDecl *record) {
  // Reset the info in place rather than erasing it: the ASTContext never frees
  // individual allocations, so erasing would only strand this info and
  // allocate another one if the record is looked up again.
  auto it =
      ImportedRecords.find(cast<clang::RecordDecl>(record->getCanonicalDecl()));
  if (it != ImportedRecords.end())
    *it->second = ClangRecordInfo();
}

llvm::ArrayRef<ValueDecl *>
ClangImporter::Implementation::lookupAndImportFRTFactories(ClassDecl *Record) {
  // C foreign reference types don't have any constructors or operator new to
  // synthesize factories from.
  const auto *CXXRecord =
      dyn_cast<clang::CXXRecordDecl>(Record->getClangDecl());
  if (!CXXRecord)
    return {};

  auto &info = getRecordInfo(Record);
  ASSERT(info.nominal == Record && "FRT factories cached for another type");
  if (info.synthesizedInits.isLoaded())
    return info.synthesizedInits.getElements();

  // From this point onward, if we return early, future calls to this function
  // will return no factories.
  info.synthesizedInits.setEmpty();

  CXXRecord = CXXRecord->getDefinition();
  if (!CXXRecord)
    return {};

  llvm::SmallVector<ValueDecl *, 4> factories;
  for (const auto *clangFactory : synthesizeFRTFactories(*this, CXXRecord)) {
    auto *factory =
        cast_or_null<ValueDecl>(importDecl(clangFactory, CurrentVersion));
    if (!factory)
      continue;
    Record->addMember(factory);
    factories.push_back(factory);
  }

  return info.synthesizedInits.setElements(SwiftContext, factories);
}

ConstructorDecl *
ClangImporter::Implementation::lookupAndImportClosureInit(StructDecl *Struct) {
  const auto *CXXRecord =
      dyn_cast<clang::CXXRecordDecl>(Struct->getClangDecl());
  if (!CXXRecord || !needsClosureConstructor(CXXRecord))
    return nullptr;

  auto &info = getRecordInfo(Struct);
  if (info.closureInit.isLoaded())
    return info.closureInit.get();

  // From this point onward, if we return early, future calls to this function
  // will return null.
  info.closureInit.set(nullptr);

  auto *ctor = SwiftDeclSynthesizer(*this).makeClosureConstructor(Struct);
  if (!ctor)
    return nullptr;

  Struct->addMember(ctor);
  info.closureInit.set(ctor);
  return ctor;
}

/// Mark \a fd, which returns a non-escapable value, as unsafe, and cache an
/// immortal lifetime dependence for its result. This also prevents the
/// implicit single-parameter lifetime-dependence inference from running for it.
static void markReturnsUnsafeNonescapable(ASTContext &ctx,
                                          AbstractFunctionDecl *fd) {
  fd->addAttribute(new (ctx) UnsafeAttr(/*Implicit=*/true));
  SmallVector<LifetimeDependenceInfo, 1> lifetimeDependencies;
  lifetimeDependencies.push_back(LifetimeDependenceInfo::getImmortal(
      fd->getLifetimeDependenceResultIndex(), LifetimeFlags().withAnnotated()));
  ctx.evaluator.cacheOutput(LifetimeDependenceInfoRequest{fd},
                            ctx.AllocateCopy(lifetimeDependencies));
}

/// The properties imported from the fields of \a Struct's Clang record, in
/// declaration order.
static SmallVector<VarDecl *, 4>
getFieldProperties(ClangImporter::Implementation &Impl, StructDecl *Struct) {
  SmallVector<VarDecl *, 4> properties;
  auto *record = cast<clang::RecordDecl>(Struct->getClangDecl());
  for (const auto *field : record->fields()) {
    if (field->isUnnamedBitField())
      continue;
    if (auto *property =
            cast_or_null<VarDecl>(Impl.importDecl(field, Impl.CurrentVersion)))
      properties.push_back(property);
  }
  return properties;
}

llvm::ArrayRef<ValueDecl *>
ClangImporter::Implementation::lookupAndImportUnionFieldInits(
    StructDecl *Struct) {
  if (!cast<clang::RecordDecl>(Struct->getClangDecl())->isUnion())
    return {};

  auto &info = getRecordInfo(Struct);
  ASSERT(info.nominal == Struct && "union field inits cached for another type");
  if (info.synthesizedInits.isLoaded())
    return info.synthesizedInits.getElements();

  // From this point onward, if we return early, future calls to this function
  // will return no initializers.
  info.synthesizedInits.setEmpty();

  bool isNonEscapable = Struct->getAttrs().hasAttribute<NonEscapableAttr>();
  SwiftDeclSynthesizer synth{*this};

  SmallVector<ValueDecl *, 4> inits;
  for (auto *field : getFieldProperties(*this, Struct)) {
    if (cast<clang::FieldDecl>(field->getClangDecl())->isBitField())
      continue;

    bool hasCArrays = getFormalCArrayProjection(field).has_value();
    auto *ctor = forEachCArrayProjection(
        hasCArrays, [&](CArrayProjection proj) -> ConstructorDecl * {
          auto *projected = getDeclForCArrayProjection(field, proj);
          if (!projected || proj == CArrayProjection::HiddenStorage)
            return nullptr;

          auto *ctor = synth.createValueConstructor(
              Struct, projected,
              {ValueConstructorFlags::WantParamNames,
               ValueConstructorFlags::WantBody},
              getMaxAccessLevel(proj, hasCArrays));

          if (isNonEscapable)
            markReturnsUnsafeNonescapable(SwiftContext, ctor);

          Struct->addMember(ctor);
          return ctor;
        });

    applyAvailabilityFloor(ctor);
    inits.push_back(ctor);
  }

  return info.synthesizedInits.setElements(SwiftContext, inits);
}

ConstructorDecl *
ClangImporter::Implementation::lookupAndImportZeroInit(StructDecl *Struct) {
  auto *record = cast<clang::RecordDecl>(Struct->getClangDecl());
  auto &info = getRecordInfo(record);
  if (info.zeroInit.isLoaded())
    return info.zeroInit.get();

  // From this point onward, if we return early, future calls to this function
  // will return null.
  info.zeroInit.set(nullptr);

  auto *cxxRecord = dyn_cast<clang::CXXRecordDecl>(record);

  bool needsEmptyInitializer = true;
  if (cxxRecord && SwiftContext.LangOpts.EnableCXXInterop) {
    // Clang has declared a default constructor (possibly a constructor
    // template) iff it has one that it does not still need to declare.
    declareImplicitConstructors(cxxRecord);
    bool hasDeclaredDefaultCtor = cxxRecord->hasDefaultConstructor() &&
                                  !cxxRecord->needsImplicitDefaultConstructor();
    needsEmptyInitializer = cxxRecord->isCompleteDefinition() &&
                            !cxxRecord->isAbstract() && !hasDeclaredDefaultCtor;
  }

  // TODO: builtin "zeroInitializer" does not work with non-escapable
  // types yet. Don't generate an initializer.
  if (!info.hasZeroInitializableStorage || !needsEmptyInitializer ||
      Struct->getAttrs().hasAttribute<NonEscapableAttr>())
    return nullptr;

  // Add default constructor for the struct if compiling in C mode.
  // If we're compiling for C++:
  // 1. If a default constructor is declared, don't synthesize one.
  // 2. If a default constructor is deleted, don't try to synthesize one.
  // 3. If there is no default constructor, synthesize a C-like default
  //    constructor that zero-initializes the backing memory of the
  //    struct. This is important to maintain source compatibility when a
  //    client enables C++ interop in an existing project that uses C
  //    interop and might rely on the fact that C structs have a default
  //    constructor available in Swift.
  ConstructorDecl *defaultCtor =
      SwiftDeclSynthesizer(*this).createDefaultConstructor(Struct);
  if (cxxRecord) {
    auto attr = AvailableAttr::createUniversallyDeprecated(
        SwiftContext,
        "This zero-initializes the backing memory of the struct, which "
        "is unsafe for some C++ structs. Consider adding an explicit "
        "default initializer for this C++ struct.",
        "");
    defaultCtor->addAttribute(attr);
    defaultCtor->addAttribute(new (SwiftContext) UnsafeAttr(/*implicit=*/true));
  }

  Struct->addMember(defaultCtor);
  info.zeroInit.set(defaultCtor);
  return defaultCtor;
}

ConstructorDecl *ClangImporter::Implementation::lookupAndImportMemberwiseInit(
    StructDecl *Struct) {
  auto *record = cast<clang::RecordDecl>(Struct->getClangDecl());
  auto &info = getRecordInfo(record);
  if (info.memberwiseInit.isLoaded())
    return info.memberwiseInit.get();

  // From this point onward, if we return early, future calls to this function
  // will return null.
  info.memberwiseInit.set(nullptr);

  auto *cxxRecord = dyn_cast<clang::CXXRecordDecl>(record);

  bool forceMemberwiseInitializer = false;
  if (cxxRecord && cxxRecord->isInStdNamespace() &&
      cxxRecord->getIdentifier() && cxxRecord->getName() == "pair") {
    forceMemberwiseInitializer = true;
  }

  // The std::function closure initializer needs this wrapper's memberwise init
  if (cxxRecord && isSwiftFunctionWrapper(cxxRecord))
    forceMemberwiseInitializer = true;

  // We can assume that it is possible to correctly construct the object by
  // simply initializing its member variables to arbitrary supplied values
  // only when the same is possible in C++. While we could check for that
  // exactly, checking whether the C++ class is an aggregate
  // (C++ [dcl.init.aggr]) has the same effect.
  bool isAggregate = record->isCompleteDefinition() &&
                     (!cxxRecord || cxxRecord->isAggregate());
  bool canInitMembers = info.hasMemberwiseInitializer && isAggregate;
  if (!canInitMembers && !forceMemberwiseInitializer)
    return nullptr;

  auto members = getFieldProperties(*this, Struct);
  if (members.empty() && !forceMemberwiseInitializer)
    return nullptr;

  SmallVector<VarDecl *, 4> legacyMembers;
  bool needsLegacyMemberwiseCtor = false;
  bool hasModernOnlyMember = false;
  for (auto *member : members) {
    // Indirect fields don't affect the signature of a memberwise init.
    bool isIndirectField = isa<clang::IndirectFieldDecl>(member->getClangDecl());

    if (!getFormalCArrayProjection(member)) {
      legacyMembers.push_back(member);
    } else if (isModernOnlyCArrayProjection(member)) {
      // No legacy projection, so we can't make a parameter for this member.
      // We'll have to zero-initialize it instead.
      if (!isIndirectField)
        hasModernOnlyMember = true;
    } else {
      auto *legacyMember =
          getDeclForCArrayProjection(member, CArrayProjection::Legacy);
      ASSERT(legacyMember && "member with C arrays has no legacy "
                             "projection but isn't modern-only");
      legacyMembers.push_back(legacyMember);
      if (!isIndirectField)
        needsLegacyMemberwiseCtor = true;
    }
  }

  // The default zero initializer suppresses the implicit value
  // constructor that would normally be formed, so we have to add that
  // explicitly as well.
  //
  // If we can completely represent the struct in SIL, leave the body
  // implicit, otherwise synthesize one to call property setters.
  bool isNonEscapable = Struct->getAttrs().hasAttribute<NonEscapableAttr>();
  bool hasInlineArrayMember = needsLegacyMemberwiseCtor || hasModernOnlyMember;
  SwiftDeclSynthesizer synth{*this};
  auto *valueCtor = forEachCArrayProjection(
      hasInlineArrayMember, [&](CArrayProjection proj) -> ConstructorDecl * {
        if (proj != CArrayProjection::Modern && !needsLegacyMemberwiseCtor)
          return nullptr;

        ValueConstructorOptions valueCtorOptions =
            ValueConstructorFlags::WantParamNames;

        if (Struct->hasUnreferenceableStorage())
          valueCtorOptions |= ValueConstructorFlags::WantBody;

        if (proj != CArrayProjection::Modern && hasModernOnlyMember)
          valueCtorOptions |= {ValueConstructorFlags::WantBody,
                               ValueConstructorFlags::WantZeroInitPrologue};

        auto *valueCtor = synth.createValueConstructor(
            Struct, proj == CArrayProjection::Modern ? members : legacyMembers,
            valueCtorOptions, getMaxAccessLevel(proj, hasInlineArrayMember));

        if (!valueCtorOptions.contains(ValueConstructorFlags::WantBody))
          valueCtor->setIsMemberwiseInitializer(MemberwiseInitKind::Regular);

        if (isNonEscapable)
          markReturnsUnsafeNonescapable(SwiftContext, valueCtor);

        Struct->addMember(valueCtor);
        return valueCtor;
      });

  applyAvailabilityFloor(valueCtor);
  info.memberwiseInit.set(valueCtor);
  return valueCtor;
}

TinyPtrVector<ValueDecl *> ClangRecordMemberLookup::evaluate(
    Evaluator &evaluator, ClangRecordMemberLookupDescriptor desc) const {
  NominalTypeDecl *recordDecl = desc.recordDecl;
  NominalTypeDecl *inheritingDecl = desc.inheritingDecl;
  DeclName name = desc.name;
  ClangInheritanceInfo inheritance = desc.inheritance;

  auto &ctx = recordDecl->getASTContext();
  auto &Importer = *static_cast<ClangImporter *>(ctx.getClangModuleLoader());
  auto *clangRecordDecl = cast<clang::RecordDecl>(recordDecl->getClangDecl());

  // Whether to skip non-public members. Feature::ImportNonPublicCxxMembers says
  // to import all non-public members by default; if that is disabled, we only
  // import non-public members annotated with SWIFT_PRIVATE_FILEID (since those
  // are the only classes that need non-public members.)
  auto *cxxRecordDecl =
      dyn_cast<clang::CXXRecordDecl>(inheritingDecl->getClangDecl());
  auto skipIfNonPublic =
      !ctx.LangOpts.hasFeature(Feature::ImportNonPublicCxxMembers) &&
      cxxRecordDecl && importer::getPrivateFileIDAttrs(cxxRecordDecl).empty();

  if (name.getBaseName().isConstructor()) {
    ASSERT(!inheritance && "constructor lookup should not be inherited");
    return lookupClangConstructors(Importer.Impl, recordDecl, skipIfNonPublic);
  }

  auto directResults =
      directRecordMemberLookup(Importer, clangRecordDecl, name, ctx.Stats);

  // It's possible that there are entries in the lookup table that end up
  // getting mangled as unsafe, but were not added to the look up table as
  // such. This can happen when, e.g., their unsafety depends on the
  // definition of a template class that was not yet instantiated when the
  // lookup table was being populated, but will get instantiated when that
  // decl is imported.
  //
  // If we are looking up "__{{name}}Unsafe", also look up "{{name}}" in
  // case we find members like this.
  if (cxxRecordDecl && !name.isSpecial()) {
    auto id = name.getBaseIdentifier().str();
    if (id.starts_with("__") && id.ends_with("Unsafe") && id != "__Unsafe") {
      auto unUnsafeId = id.drop_front(2).drop_back(6);
      DeclName unUnsafeName(ctx.getIdentifier(unUnsafeId));
      auto moreResults = directRecordMemberLookup(Importer, clangRecordDecl,
                                                  unUnsafeName, ctx.Stats);
      directResults.append(moreResults.begin(), moreResults.end());
    }
  }

  // The set of declarations we found.
  TinyPtrVector<ValueDecl *> result;
  CollectLookupResults collector(name.getBaseName(), result, Importer.Impl);

  // Find the results that are actually a member of "recordDecl".
  for (const clang::NamedDecl *found : directResults) {
    // We should not import 'found' if the following are all true:
    //
    // -  Feature::ImportNonPublicCxxMembers is not enabled
    // -  'found' is not a member of a SWIFT_PRIVATE_FILEID-annotated class
    // -  'found' is a non-public member.
    // -  'found' is not a non-inherited FieldDecl; we must import private
    //    fields because they may affect implicit conformances that iterate
    //    through all of a struct's fields, e.g., Sendable (#76892).
    //
    // Note that we can skip inherited FieldDecls because implicit conformances
    // handle those separately.
    //
    // The first two conditions are captured by skipIfNonPublic. The next two
    // are conveyed by the following:
    auto nonPublic = found->getAccess() == clang::AS_private ||
                     found->getAccess() == clang::AS_protected;
    auto noninheritedField = !inheritance && isa<clang::FieldDecl>(found);
    if (skipIfNonPublic && nonPublic && !noninheritedField)
      continue;

    // Don't import constructors on foreign reference types.
    if (isa<clang::CXXConstructorDecl>(found) && isa<ClassDecl>(recordDecl))
      continue;

    auto *imported =
        cast_or_null<ValueDecl>(Importer.importDeclDirectly(found));
    if (!imported)
      continue;

    // If this member is found due to inheritance, clone it from the base class
    // by synthesizing getters and setters.
    if (inheritance) {
      auto clonedImported =
          Importer.importBaseMemberDecl(imported, inheritingDecl, inheritance);
      if (!clonedImported)
        continue;

      // Alternate declarations are recorded against the base class's
      // declaration, so they have to be cloned separately.
      for (auto *importedProjection :
               getDeclsForAllCArrayProjections(imported)) {
        auto clonedImportedProjection =
            getDeclForCArrayProjectionMatching(clonedImported,
                                               importedProjection);
        if (!clonedImportedProjection)
          continue;

        for (auto *alternate :
                Importer.Impl.getAlternateDecls(importedProjection)) {
          if (alternate->getBaseName() != name.getBaseName() ||
              alternate->getDeclContext() != imported->getDeclContext())
            continue;
          if (auto *clonedAlternate = Importer.importBaseMemberDecl(
                  alternate, inheritingDecl, inheritance))
            Importer.Impl.addAlternateDecl(clonedImportedProjection,
                                           clonedAlternate);
        }
      }

      collector.add(clonedImported);
    } else {
      collector.add(imported);
    }
  }

  if (inheritance) {
    // For inherited members, add members that are synthesized eagerly, such as
    // operators. This is not necessary for non-inherited members because those
    // should already be in the lookup table.

    // If the derived class already has its own directly-synthesized
    // property with the looked-up name, don't clone a same-named
    // synthesized property from the base on top of it, which would leave
    // the derived class with two copies.
    bool derivedHasOwnSynthesizedVar = false;
    for (auto m : inheritingDecl->getCurrentMembersWithoutLoading()) {
      auto ownVD = dyn_cast<VarDecl>(m);
      if (ownVD && ownVD->hasName() && ownVD->getBaseName() == name &&
          !ownVD->hasClangNode() &&
          !Importer.getOriginalForClonedMember(ownVD)) {
        derivedHasOwnSynthesizedVar = true;
        break;
      }
    }

    for (auto member :
         cast<NominalTypeDecl>(recordDecl)->getCurrentMembersWithoutLoading()) {
      auto namedMember = dyn_cast<ValueDecl>(member);
      if (!namedMember || !namedMember->hasName() ||
          namedMember->getBaseName() != name ||
          Importer.isMemberSynthesizedPerType(namedMember) ||
          Importer.getOriginalForClonedMember(namedMember))
        continue;

      if (derivedHasOwnSynthesizedVar && isa<VarDecl>(namedMember))
        continue;

      auto *imported = Importer.importBaseMemberDecl(
          namedMember, inheritingDecl, inheritance);
      if (!imported)
        continue;

      // `namedMember` may be either C array projection of a member, so don't
      // report the other one again.
      collector.addExactly(imported);
    }
  }

  // If this is a C++ record, look through any base classes.
  const clang::CXXRecordDecl *cxxRecord;
  if ((cxxRecord =
           dyn_cast<clang::CXXRecordDecl>(recordDecl->getClangDecl())) &&
      cxxRecord->isCompleteDefinition()) {
    // Capture the arity of already found members in the
    // current record, to avoid adding ambiguous members
    // from base classes.
    llvm::SmallSet<DeclName, 4> foundMethodNames;
    for (const auto *valueDecl : result)
      foundMethodNames.insert(valueDecl->getName());

    // If this FRT class has a single FRT superclass, skip looking up members
    // from that base: they are reachable via the Swift superclass chain
    // instead.
    const clang::RecordDecl *superclassClangDecl = nullptr;
    if (!inheritance) {
      auto derivedInfo = evaluateOrDefault(
          ctx.evaluator, ForeignReferenceTypeInfoRequest({cxxRecord}), {});
      if (auto primaryBase = derivedInfo.getPrimarySuperclass())
        superclassClangDecl = primaryBase;
    }

    for (auto base : cxxRecord->bases()) {
      if (skipIfNonPublic && base.getAccessSpecifier() != clang::AS_public)
        continue;

      clang::QualType baseType = base.getType();
      if (auto spectType =
              dyn_cast<clang::TemplateSpecializationType>(baseType))
        baseType = spectType->desugar();
      if (!isa<clang::RecordType>(baseType.getCanonicalType()))
        continue;

      auto *baseRecord = baseType->getAs<clang::RecordType>()->getDecl();

      if (superclassClangDecl && baseRecord->getCanonicalDecl() ==
                                     superclassClangDecl->getCanonicalDecl())
        continue;

      if (importer::isSymbolicCircularBase(cxxRecord, baseRecord))
        // Skip circular bases to avoid unbounded recursion
        continue;

      if (auto import = Importer.importDeclDirectly(baseRecord)) {
        // If we are looking up the base class, go no further. We will have
        // already found it during the other lookup.
        if (cast<ValueDecl>(import)->getName() == name)
          continue;

        auto baseInheritance = ClangInheritanceInfo(inheritance, base);

        // Add Clang members that are imported lazily.
        auto baseResults = evaluateOrDefault(
            ctx.evaluator,
            ClangRecordMemberLookup({cast<NominalTypeDecl>(import), name,
                                     inheritingDecl, baseInheritance}),
            {});

        for (auto foundInBase : baseResults) {
          // Do not add duplicate entry with the same DeclName,
          // as that would cause an ambiguous lookup.
          if (foundMethodNames.count(foundInBase->getName()))
            continue;

          collector.addExactly(foundInBase);
        }
      }
    }
  }

  if (!inheritance && !name.isSpecial()) {
    // Note: a computed property does not shadow members of the same name,
    // declared or inherited, so using the name may be ambiguous.
    if (auto *property = Importer.Impl.lookupAndImportComputedProperty(
            inheritingDecl, name.getBaseIdentifier()))
      collector.add(property);
  }

  if (result.empty() && !inheritance) {
    if (name.isSimpleName("pointee")) {
      if (auto *pointee = Importer.Impl.lookupAndImportPointee(inheritingDecl)){
        llvm::append_range(result, getDeclsForAllCArrayProjections(pointee));
      }
    } else if (name.getBaseName() == "successor" &&
               name.getArgumentNames().empty()) {
      if (auto *succ = Importer.Impl.lookupAndImportSuccessor(inheritingDecl))
        result.push_back(succ);
    } else if (name.getBaseName() == "__convertToBool" &&
               name.getArgumentNames().empty()) {
      if (auto *opBool =
              Importer.Impl.lookupAndImportOperatorBool(inheritingDecl))
        result.push_back(opBool);
    } else if (name.getBaseName().isSubscript()) {
      for (auto *sub : Importer.Impl.lookupAndImportSubscripts(inheritingDecl))
        result.push_back(sub);
    } else if (name.isSimpleName("asReference")) {
      if (auto *asReference =
              Importer.Impl.lookupAndImportAsReference(inheritingDecl))
        result.push_back(asReference);
    }
  }

  return result;
}

TinyPtrVector<ValueDecl *>
importer::lookupDirectWithoutExtensions(NominalTypeDecl *decl, DeclName name) {
  ASTContext &ctx = decl->getASTContext();
  auto *importer = static_cast<ClangImporter *>(ctx.getClangModuleLoader());

  TinyPtrVector<ValueDecl *> result;

  if (name.getBaseName().isOperator()) {
    auto underlyingId = getOperatorName(ctx, name.getBaseIdentifier());
    TinyPtrVector<ValueDecl *> underlyingFuncs = evaluateOrDefault(
        ctx.evaluator, ClangRecordMemberLookup({decl, underlyingId}), {});
    for (auto it : underlyingFuncs) {
      if (auto synthesizedFunc =
              importer->getCXXSynthesizedOperatorFunc(cast<FuncDecl>(it)))
        result.push_back(synthesizedFunc);
    }
  } else {
    // See if there is a Clang decl with the given name.
    result = evaluateOrDefault(ctx.evaluator,
                               ClangRecordMemberLookup({decl, name}), {});
  }

  // Check if there are any synthesized Swift members that match the name.
  for (auto member : decl->getCurrentMembersWithoutLoading()) {
    if (auto namedMember = dyn_cast<ValueDecl>(member)) {
      if (namedMember->hasName() && namedMember->getName().matchesRef(name) &&
          // Make sure we don't add duplicate entries, as that would wrongly
          // imply that lookup is ambiguous.
          !llvm::is_contained(result, namedMember)) {
        result.push_back(namedMember);
      }
    }
  }

  // ClangRecordMemberLookup matches by base name only.
  if (name.isCompoundName())
    llvm::erase_if(result, [&](ValueDecl *found) {
      return !found->getName().matchesRef(name);
    });

  return result;
}

namespace {
/// Essentially a pair<CXXMethodDecl *, AccessSpecifier>, from qualified lookup.
///
/// The method is the result of the qualified lookup. The access is AS_none if
/// the method is not inherited, otherwise it denotes the effective access of
/// the method from the derived class where the qualified lookup originated.
struct CXXOverload {
  const clang::CXXMethodDecl *method = nullptr;
  clang::AccessSpecifier access = clang::AS_none;

  CXXOverload() = default;
  CXXOverload(const clang::CXXMethodDecl *m, clang::AccessSpecifier a)
      : method{m}, access{a} {}

  friend bool operator==(const CXXOverload &LHS, const CXXOverload &RHS) {
    return LHS.method == RHS.method && LHS.access == RHS.access;
  }

  operator bool() const { return static_cast<bool>(method); }

  /// If no overload has been picked yet, or candidate is const and the current
  /// pick isn't, take the candidate.
  void pickPreferringConst(CXXOverload candidate) {
    if (!candidate)
      return;
    if (!*this || (!this->method->isConst() && candidate.method->isConst()))
      *this = candidate;
  }
};

/// The argument types of a C++ method overload.
///
/// Note that this does not constitute the full signature of a C++ overload:
/// overloads with the same argument types but different constness (of 'this')
/// are still considered distinct overloads.
///
/// When looking up and importing certain members like operator[] -> subscript
/// or operator() -> callAsFunction that can have multiple overloads in Swift,
/// it is helpful to group overloads of the same argument types, so that if
/// there are both const and non-const overloads, we can decide which to use as
/// the getter and which to use as the setter (which is not decided by the
/// constnes of 'this', but by the constness of the return type). We define
/// CXXOverloadArgTypes to the key of a map, so that given a bunch of overloads,
/// we can sort them into these groups of the same argument types.
struct CXXOverloadArgTypes : llvm::SmallVector<clang::QualType, 4> {
  using ::CXXOverloadArgTypes::SmallVector::SmallVector;
  CXXOverloadArgTypes(CXXOverload overload) : SmallVector{} {
    for (auto p : overload.method->parameters())
      push_back(p->getType().getCanonicalType());
  }
};
} // namespace

template <>
struct llvm::DenseMapInfo<CXXOverloadArgTypes> {
  using Sig = CXXOverloadArgTypes;
  static inline Sig getEmptyKey() { return {{}}; }
  static inline Sig getTombstoneKey() { return {{}, {}}; }
  static unsigned getHashValue(const Sig &Val) {
    return static_cast<size_t>(llvm::hash_combine_range(llvm::map_range(
        Val, [](clang::QualType ty) { return ty.getAsOpaquePtr(); })));
  }
  static bool isEqual(const Sig &LHS, const Sig &RHS) { return LHS == RHS; }
};

namespace {
/// Perform a qualified lookup for \a name in \a Record, suppressing diagnostics
/// and returning std::nullopt if the lookup was unsuccessful.
static std::optional<clang::LookupResult>
lookupCXXMember(clang::Sema &Sema, clang::DeclarationName name,
                const clang::CXXRecordDecl *Record) {
  auto R = clang::LookupResult(Sema, name, clang::SourceLocation(),
                               clang::Sema::LookupMemberName);
  R.suppressDiagnostics();
  // NOTE: this will not find free-standing operator decl, i.e. not a member
  Sema.LookupQualifiedName(R, const_cast<clang::CXXRecordDecl *>(Record));

  switch (R.getResultKind()) {
  case clang::LookupResultKind::Found:
  case clang::LookupResultKind::FoundOverloaded:
    return R;
  default:
    return std::nullopt; // Lookup didn't yield any results
  }
}

/// Convenience wrapper around clang::LookupResult::iterator that yields
/// std::pair<NamedDecl *, AccessSpecifier> rather than just NamedDecl *.
struct ResultIterator
    : llvm::iterator_adaptor_base<
          ResultIterator, clang::LookupResult::iterator,
          clang::LookupResult::iterator::iterator_category,
          std::pair<const clang::NamedDecl *, clang::AccessSpecifier>> {
  explicit ResultIterator(const clang::LookupResult::iterator &it) { I = it; }
  value_type operator*() const {
    return std::make_pair(I.getDecl(), I.getAccess());
  }
};

/// Creates an iterable range of MethodOverloads for the results found
/// in \a R, originating from a qualified lookup in \a Origin.
///
/// This helper for the lookupAndImport* functions encapsulates downcasting the
/// decls to clang::CXXMethodDecl *s and "looking through" using decls. It also
/// ensures the access is set to clang::AS_none if the method is not inherited.
static auto filterMethodOverloads(clang::LookupResult &R,
                                  const clang::CXXRecordDecl *Origin,
                                  bool withTemplates) {
  return llvm::make_filter_range(
      llvm::map_range(
          llvm::make_range(ResultIterator{R.begin()}, ResultIterator{R.end()}),
          [=](std::pair<const clang::NamedDecl *, clang::AccessSpecifier> da) {
            auto [nd, access] = da;

            if (auto *usd = dyn_cast<clang::UsingShadowDecl>(nd))
              nd = usd->getTargetDecl();

            if (auto *ftd = dyn_cast<clang::FunctionTemplateDecl>(nd);
                ftd && withTemplates)
              nd = ftd->getTemplatedDecl();

            if (nd->getDeclContext() == Origin)
              access = clang::AS_none; // not inherited

            auto *md = dyn_cast<clang::CXXMethodDecl>(nd);
            return CXXOverload{md, access};
          }),
      [](CXXOverload o) { return o.method != nullptr; });
}

} // namespace

/// Imports a C++ \a method to a Swift \a struct as a non-inherited member when
/// \a access is AS_none, or an inherited member with effective \a access
/// otherwise.
///
/// Helper for the lookupAndImport* functions.
static FuncDecl *importUnderlyingFunction(ClangImporter::Implementation &Impl,
                                          CXXOverload overload,
                                          NominalTypeDecl *Struct) {
  Decl *imported;
  if (auto *ftd = overload.method->getDescribedFunctionTemplate())
    imported = Impl.importDecl(ftd, Impl.CurrentVersion);
  else
    imported = Impl.importDecl(overload.method, Impl.CurrentVersion);
  auto *func = dyn_cast_or_null<FuncDecl>(imported);
  if (!func)
    return nullptr;
  if (auto inheritance = ClangInheritanceInfo(overload.access))
    func = dyn_cast_or_null<FuncDecl>(
        Impl.importBaseMemberDecl(func, Struct, inheritance));
  if (!func)
    return nullptr;
  return func;
}

std::tuple<VarDecl *, FuncDecl *, FuncDecl *>
ClangImporter::Implementation::lookupAndImportPointeeAndOperatorStar(
    NominalTypeDecl *Struct) {
  const auto *CXXRecord =
      dyn_cast<clang::CXXRecordDecl>(Struct->getClangDecl());

  if (!CXXRecord)
    return {};

  auto &info = getRecordInfo(Struct);
  if (info.pointee.isLoaded())
    return {info.pointee.get(), info.operatorStar, info.mutatingOperatorStar};

  // From this point onward, if we encounter some error and return, future calls
  // to this function will pick up the nullptr we cache here. Note that this may
  // silently suppress unintentional cycles.
  info.pointee.set(nullptr);

  auto &Ctx = getClangASTContext();
  auto &Sema = getClangSema();

  auto name = Ctx.DeclarationNames.getCXXOperatorName(
      clang::OverloadedOperatorKind::OO_Star);
  auto R = lookupCXXMember(Sema, name, CXXRecord);
  if (!R.has_value())
    return {};

  CXXOverload CXXGetter, CXXSetter;

  auto overloads =
      filterMethodOverloads(R.value(), CXXRecord, /*withTemplates=*/false);

  for (const auto &overload : overloads) {
    if (overload.method->isStatic() || overload.method->isVolatile() ||
        overload.method->getMinRequiredArguments() != 0 ||
        overload.method->getRefQualifier() == clang::RQ_RValue)
      continue;

    // A setter is anything that returns a mutable reference; anything else is
    // a getter.
    auto retTy = overload.method->getReturnType();
    bool isSetter =
        retTy->isReferenceType() && !retTy->getPointeeType().isConstQualified();

    if (isSetter)
      CXXSetter.pickPreferringConst(overload);

    // NOTE: a setter can also be used as a getter, so we don't check !isSetter
    CXXGetter.pickPreferringConst(overload);
  }

  if (!CXXGetter && !CXXSetter)
    return {};

  FuncDecl *getter = nullptr, *setter = nullptr;

  if (CXXSetter) {
    setter = importUnderlyingFunction(*this, CXXSetter, Struct);
    if (!setter)
      return {};
  }

  if (CXXGetter == CXXSetter) {
    getter = setter;
  } else if (CXXGetter) {
    getter = importUnderlyingFunction(*this, CXXGetter, Struct);
    if (!getter)
      return {};
  }

  SwiftDeclSynthesizer synth{*this};
  auto *pointee = forEachCArrayProjection(
      getFormalCArrayProjection(getter ? getter : setter).has_value(),
      [&](CArrayProjection projection) -> VarDecl * {
        auto *projectedGetter = getDeclForCArrayProjection(getter, projection),
             *projectedSetter = getDeclForCArrayProjection(setter, projection);
        if ((getter && !projectedGetter) || (setter && !projectedSetter))
          return nullptr;

        if (projectedSetter)
          markUnavailable(projectedSetter, "use .pointee property");
        if (projectedGetter && projectedGetter != projectedSetter)
          markUnavailable(projectedGetter, "use .pointee property");

        auto *projectedPointee = synth.makeDereferencedPointeeProperty(
            projectedGetter, projectedSetter);
        if (projectedPointee)
          Struct->addMember(projectedPointee);
        return projectedPointee;
      });
  if (!pointee)
    return {};

  auto *clangOperator = CXXGetter ? CXXGetter.method : CXXSetter.method;
  importAttributes(clangOperator, pointee);
  if (auto *legacyPointee = getDeclForCounterpartCArrayProjection(pointee))
    importAttributes(clangOperator, legacyPointee);

  auto pointeeAndOpStar =
      std::make_tuple(pointee, getter ? getter : setter, setter);
  info.pointee.set(pointee);
  info.operatorStar = getter ? getter : setter;
  info.mutatingOperatorStar = setter;
  return pointeeAndOpStar;
}

VarDecl *
ClangImporter::Implementation::lookupAndImportPointee(NominalTypeDecl *Struct) {
  return std::get<0>(lookupAndImportPointeeAndOperatorStar(Struct));
}

FuncDecl *ClangImporter::Implementation::lookupAndImportSuccessor(
    NominalTypeDecl *Struct) {
  const auto *CXXRecord =
      dyn_cast<clang::CXXRecordDecl>(Struct->getClangDecl());

  if (!CXXRecord || !isa<StructDecl>(Struct))
    // Do not synthesize successor() if this is not a C++ record, or if it is
    // a foreign reference type (successor() needs to copy values of this type),
    // which would be a ClassDecl rather than a StructDecl.
    return nullptr;

  auto &info = getRecordInfo(Struct);
  if (info.successor.isLoaded())
    return info.successor.get();

  // From this point onward, if we encounter some error and return, future calls
  // to this function will pick up the nullptr we cache here. Note that this may
  // silently suppress unintentional cycles.
  info.successor.set(nullptr);

  auto &Ctx = getClangASTContext();
  auto &Sema = getClangSema();

  auto name = Ctx.DeclarationNames.getCXXOperatorName(
      clang::OverloadedOperatorKind::OO_PlusPlus);
  auto R = lookupCXXMember(Sema, name, CXXRecord);
  if (!R.has_value())
    return nullptr;

  auto overloads =
      filterMethodOverloads(R.value(), CXXRecord, /*withTemplates=*/false);

  CXXOverload CXXMethod;

  for (const auto &overload : overloads) {
    if (overload.method->isStatic() || overload.method->isVolatile() ||
        overload.method->getRefQualifier() == clang::RQ_RValue ||
        overload.method->getMinRequiredArguments() != 0)
      continue;

    // FIXME: we currently only support non-const overloads of operator++,
    // so skip const overloads for now. Synthesizing a nonmutating .successor()
    // from a const overload should be possible but currently causes a crash.

    if (overload.method->isConst())
      continue;

    CXXMethod = overload;
  }

  if (!CXXMethod)
    return nullptr;

  auto *incr = importUnderlyingFunction(*this, CXXMethod, Struct);
  if (!incr)
    return nullptr;
  markUnavailable(incr, "use .successor()");

  SwiftDeclSynthesizer synth{*this};
  auto *succ = synth.makeSuccessorFunc(incr);
  if (!succ)
    return nullptr;

  importAttributes(CXXMethod.method, succ);

  Struct->addMember(succ);
  info.successor.set(succ);
  return succ;
}

llvm::ArrayRef<SubscriptDecl *>
ClangImporter::Implementation::lookupAndImportSubscripts(
    NominalTypeDecl *Struct, bool noSynthesize) {
  const auto *CXXRecord =
      dyn_cast<clang::CXXRecordDecl>(Struct->getClangDecl());

  if (!CXXRecord)
    return {};

  auto &info = getRecordInfo(Struct);
  if (info.subscripts.isLoaded()) {
    ASSERT((!noSynthesize || info.subscripts.getElements().empty()) &&
           "should not have cached synthesized subscripts");
    return info.subscripts.getElements();
  }

  // From this point onward, if we encounter some error and return, future calls
  // to this function will return no subscripts. Note that this may silently
  // suppress unintentional cycles.
  info.subscripts.setEmpty();
  if (noSynthesize)
    return {};

  auto &Ctx = getClangASTContext();
  auto &Sema = getClangSema();

  auto name = Ctx.DeclarationNames.getCXXOperatorName(
      clang::OverloadedOperatorKind::OO_Subscript);
  auto R = lookupCXXMember(Sema, name, CXXRecord);
  if (!R.has_value())
    return {};

  // If this FRT class has a single FRT superclass, inherited overloads whose
  // declaring class is that superclass (or a Clang base of it) are reachable
  // via the Swift superclass chain and should not be synthesized here again.
  const clang::CXXRecordDecl *superclassClangDecl = nullptr;
  auto frtInfo = evaluateOrDefault(
      SwiftContext.evaluator, ForeignReferenceTypeInfoRequest({CXXRecord}), {});
  superclassClangDecl = frtInfo.getPrimarySuperclass();

  llvm::SmallMapVector<CXXOverloadArgTypes,
                       std::pair<CXXOverload, CXXOverload>, 1>
      CXXSubscripts;

  auto overloads =
      filterMethodOverloads(R.value(), CXXRecord, /*withTemplates=*/true);
  for (const auto &overload : overloads) {
    if (overload.method->isVolatile() ||
        overload.method->getRefQualifier() == clang::RQ_RValue)
      continue;

    if (superclassClangDecl) {
      auto methodParent = overload.method->getParent();
      if (methodParent != CXXRecord &&
          (methodParent == superclassClangDecl ||
           superclassClangDecl->isDerivedFrom(methodParent)))
        continue;
    }

    auto retTy = overload.method->getReturnType();
    auto isSetter = (retTy->isAnyPointerType() || retTy->isReferenceType()) &&
                    !retTy->getPointeeType().isConstQualified();
    auto &[CXXGetter, CXXSetter] = CXXSubscripts[{overload}];
    if (isSetter)
      CXXSetter.pickPreferringConst(overload);
    else
      CXXGetter.pickPreferringConst(overload);
  }

  llvm::SmallVector<SubscriptDecl *, 1> result;
  for (auto &[_, pair] : CXXSubscripts) {
    auto CXXGetter = pair.first, CXXSetter = pair.second;
    ASSERT((CXXGetter || CXXSetter) &&
           "subscript should have at least getter or setter");

    if (CXXGetter && CXXSetter) {
      // The getter and setter have the same argument types, and neither of them
      // are volatile or r-value ref qualified (since we skip those overloads),
      // so they must differ by their const-ness (either const + non-const, or
      // const l-value ref + non-const l-value ref).
      //
      // If this subtle invariant is somehow broken, just skip importing this
      // getter/setter pair (asserting this invariant risks making ClangImporter
      // more fragile than necessary).
      if (!(CXXGetter.method->isConst() ^ CXXSetter.method->isConst()))
        continue;

      auto stripToUnderlying = [](clang::QualType ty) {
        if (ty->isPointerType())
          return ty->getPointeeType().getUnqualifiedType().getCanonicalType();
        else
          return ty.getNonReferenceType().getUnqualifiedType().getCanonicalType();
      };
      auto getRetTy = stripToUnderlying(CXXGetter.method->getReturnType()),
           setRetTy = stripToUnderlying(CXXSetter.method->getReturnType());
      if (getRetTy != setRetTy) {
        // Getter and setter return types differ; pick the const-overloaded one
        if (!CXXGetter.method->isConst())
          CXXGetter = {};
        if (!CXXSetter.method->isConst())
          CXXSetter = {};
      }
    }

    auto importSubscriptOverload = [&](CXXOverload overload) -> FuncDecl * {
      if (!overload)
        return nullptr;

      auto *swiftFunc = importUnderlyingFunction(*this, overload, Struct);
      if (!swiftFunc)
        return nullptr;
      markUnavailable(swiftFunc, "use subscript");

      auto name = swiftFunc->getBaseName();
      ASSERT(!name.isSpecial() &&
             "operator[] should not be imported with special name");
      ASSERT(name.getIdentifier().str().starts_with("__operatorSubscript") &&
             "operator[] should be imported as __operatorSubscript");

      for (auto *parameter : *(swiftFunc->getParameters())) {
        if (parameter->isInOut() || !parameter->getTypeInContext())
          // Subscripts with inout parameters are not allowed in Swift.
          return nullptr;
      }

      return swiftFunc;
    };

    FuncDecl *getter = importSubscriptOverload(CXXGetter),
             *setter = importSubscriptOverload(CXXSetter);

    if (!getter && !setter)
      // Didn't end up with a usable getter or setter, so nothing to synthesize
      continue;

    SwiftDeclSynthesizer synth{*this};

    // Builds a subscript from the given accessors and adds it to the type.
    auto addSubscript = [&](FuncDecl *getter,
                            FuncDecl *setter) -> SubscriptDecl * {
      // Mark subscript setter as mutating in Swift even if C++ operator is
      // const.
      if (setter && !setter->getDeclContext()->isModuleScopeContext() &&
          !Struct->getDeclaredType()->isForeignReferenceType())
        setter->setSelfAccessKind(SelfAccessKind::Mutating);

      auto *subscript = synth.makeSubscript(getter, setter);
      if (!subscript)
        return nullptr;

      Struct->addMember(subscript);
      result.push_back(subscript);
      return subscript;
    };

    /// Import attributes from the Clang operator[] decl(s) onto the
    /// synthesized accessor thunks (importAttributes is a no-op on
    /// SubscriptDecl itself).
    auto importSubscriptAttributes = [&](SubscriptDecl *subscript) {
      if (auto *getterAccessor = subscript->getAccessor(AccessorKind::Get);
          getterAccessor && CXXGetter)
        importAttributes(CXXGetter.method, getterAccessor);
      if (auto *setterAccessor = subscript->getAccessor(AccessorKind::Set);
          setterAccessor && CXXSetter)
        importAttributes(CXXSetter.method, setterAccessor);
    };

    auto *subscript = addSubscript(getter, setter);
    if (!subscript)
      continue;

    // If the underlying functions use C arrays, they have a legacy projection
    // as well, and so does a subscript built from them.
    SubscriptDecl *legacySubscript = nullptr;
    if (getFormalCArrayProjection(getter) ||
        getFormalCArrayProjection(setter)) {
      FuncDecl *legacyGetter = getDeclForCounterpartCArrayProjection(getter),
               *legacySetter = getDeclForCounterpartCArrayProjection(setter);
      bool hasLegacy = (!getter || legacyGetter) && (!setter || legacySetter);

      if (hasLegacy) {
        for (auto *fn : {legacyGetter, legacySetter}) {
          if (fn)
            markUnavailable(fn, "use subscript");
        }
        legacySubscript = addSubscript(legacyGetter, legacySetter);
      }
      synth.registerCArrayProjections(subscript, legacySubscript);

      applyAvailabilityFloor(subscript);
    }

    importSubscriptAttributes(subscript);
    if (legacySubscript)
      importSubscriptAttributes(legacySubscript);
  }

  return info.subscripts.setElements(SwiftContext, result);
}

FuncDecl *ClangImporter::Implementation::lookupAndImportOperatorBool(
    NominalTypeDecl *Struct) {
  auto *CXXRecord = const_cast<clang::CXXRecordDecl *>(
      dyn_cast<clang::CXXRecordDecl>(Struct->getClangDecl()));

  if (!CXXRecord)
    return nullptr;

  auto &info = getRecordInfo(Struct);
  if (info.operatorBool.isLoaded())
    return info.operatorBool.get();

  // From this point onward, if we encounter some error and return, future calls
  // to this function will pick up the nullptr we cache here. Note that this may
  // silently suppress unintentional cycles.
  info.operatorBool.set(nullptr);

  auto &Ctx = getClangASTContext();
  auto &Sema = getClangSema();

  if (!Sema.hasReachableDefinition(CXXRecord))
    // Importing this operator requires reachable receiver object class
    return nullptr;

  // Look for operator bool() const
  clang::CXXConversionDecl *OpBool = nullptr;

  auto Conversions = CXXRecord->getVisibleConversionFunctions();
  for (auto it = Conversions.begin(); it != Conversions.end(); ++it) {
    auto *CD =
        dyn_cast<clang::CXXConversionDecl>(it.getDecl()->getUnderlyingDecl());
    if (!CD || CD->isDeleted() || it.getAccess() != clang::AS_public)
      // N.B. we need to check it.getAccess() and not CD->getAccess() because
      // the former gives the effective access via the derived class CXXRecord,
      // while the latter only gives the access of the decl as it is declared in
      // the base class.
      continue;

    if (CD->getConversionType()->isBooleanType() && CD->isConst() &&
        !CD->isVolatile() && CD->getRefQualifier() != clang::RQ_RValue &&
        Sema.isReachable(CD)) {
      if (OpBool && OpBool->getCanonicalDecl() != CD->getCanonicalDecl())
        return nullptr; // Ambiguous: multiple distinct operator bool() const
      OpBool = CD;
    }
  }

  if (!OpBool)
    return nullptr; // Did not find suitable operator bool() const

  // N.B. At this point it is still possible to have an ambiguous OpBool due to
  // non-virtual diamond inheritance. That scenario will be handled by Clang,
  // when we attempt to construct an ambiguous call with BuildCXXNamedCast(),
  // producing an invalid expr and causing us to bail out of this function.

  auto Loc = CXXRecord->getLocation();

  // Synthesize method:
  //
  //   bool __convertToBool() const { return static_cast<bool>(*this); }
  //

  clang::QualType MethodTy = OpBool->getType();
  clang::DeclarationName Name = &Ctx.Idents.get("__convertToBool");
  clang::DeclarationNameInfo NameInfo(Name, Loc);

  clang::CXXMethodDecl *Method = clang::CXXMethodDecl::Create(
      Ctx, CXXRecord, Loc, NameInfo, MethodTy,
      Ctx.getTrivialTypeSourceInfo(MethodTy, Loc),
      /*StorageClass=*/clang::SC_None,
      /*UsesFPIntrin=*/false,
      /*isInline=*/true, clang::ConstexprSpecKind::Unspecified,
      clang::SourceLocation());
  Method->setAccess(clang::AS_public);
  Method->setImplicit();

  {
    clang::Sema::SFINAETrap trap(Sema);
    clang::Sema::SynthesizedFunctionScope Scope(Sema, Method);

    auto This = Sema.ActOnCXXThis(Loc);
    if (This.isInvalid()) {
      Method->setInvalidDecl();
      return nullptr;
    }
    auto DerefThis =
        Sema.CreateBuiltinUnaryOp(Loc, clang::UO_Deref, This.get());
    if (DerefThis.isInvalid()) {
      Method->setInvalidDecl();
      return nullptr;
    }

    auto Cast = Sema.BuildCXXNamedCast(
        Loc, clang::tok::kw_static_cast,
        Ctx.getTrivialTypeSourceInfo(Ctx.BoolTy, Loc), DerefThis.get(),
        clang::SourceRange(Loc, Loc), clang::SourceRange(Loc, Loc));
    if (Cast.isInvalid()) {
      Method->setInvalidDecl();
      return nullptr;
    }

    auto Return = Sema.BuildReturnStmt(Loc, Cast.get());
    if (Return.isInvalid()) {
      Method->setInvalidDecl();
      return nullptr;
    }

    Method->setBody(clang::CompoundStmt::Create(
        Ctx, Return.get(), clang::FPOptionsOverride(), Loc, Loc));
    Method->markUsed(Ctx);
  }
  CXXRecord->addDecl(Method);

  auto *func =
      importUnderlyingFunction(*this, {Method, clang::AS_none}, Struct);
  if (!func)
    return nullptr;
  auto *depr = AvailableAttr::createUniversallyDeprecated(SwiftContext,
                                                          "use Bool(fromCxx:)");
  func->addAttribute(depr);
  markMemberSynthesizedPerType(func);
  importAttributes(OpBool, func);

  info.operatorBool.set(func);
  return func;
}

namespace {
using CxxAccessor = ClangImporter::Implementation::ClangRecordInfo::CxxAccessor;

struct CXXMethodBridging {
  enum class Kind { unknown, getter, setter, subscript };

  enum class NameKind { unknown, snake, lower, camel, title };

  explicit CXXMethodBridging(const clang::CXXMethodDecl *method)
      : method(method) {}

  Kind classify() {
    if (!method->getDeclName().isIdentifier() || method->isStatic() ||
        method->isDeleted() || method->isVariadic() ||
        method->getRefQualifier() == clang::RQ_RValue ||
        method->hasAttr<clang::SwiftNameAttr>())
      return Kind::unknown;

    if (nameIsBlacklist())
      return Kind::unknown;

    // This should be handled as snake case. See: rdar://89453010
    // case. In the future we could
    //  import these too, though.
    auto nameKind = classifyNameKind();
    if (nameKind != NameKind::title && nameKind != NameKind::camel &&
        nameKind != NameKind::lower && nameKind != NameKind::snake)
      return Kind::unknown;

    if (getClangName().starts_with_insensitive("set")) {
      // Setters only have one parameter.
      if (method->getNumParams() != 1)
        return Kind::unknown;

      // Setters do not return anything.
      if (!method->getReturnType()->isVoidType())
        return Kind::unknown;

      // rdar://89453106 (We need to handle imported properties that return a
      // reference)
      if (method->getParamDecl(0)->getType()->isReferenceType())
        return Kind::unknown;

      return Kind::setter;
    }

    // Getters and subscripts cannot return void.
    if (method->getReturnType()->isVoidType())
      return Kind::unknown;

    if (getClangName().starts_with_insensitive("get")) {
      // Getters cannot take arguments.
      if (method->getNumParams() != 0)
        return Kind::unknown;

      // rdar://89453106 (We need to handle imported properties that return a
      // reference)
      if (method->getReturnType()->isReferenceType())
        return Kind::unknown;

      return Kind::getter;
    }

    // rdar://89453187 (Add subscripts clarification to CXXMethod Bridging to
    // clean up importDecl)
    return Kind::unknown;
  }

  NameKind classifyNameKind() {
    bool hasUpper = llvm::any_of(
        getClangName(), [](unsigned char ch) { return std::isupper(ch); });

    if (getClangName().empty())
      return NameKind::unknown;

    if (getClangName().contains('_'))
      return hasUpper ? NameKind::unknown : NameKind::snake;
    if (!hasUpper)
      return NameKind::lower;

    return islower(getClangName().front()) ? NameKind::camel : NameKind::title;
  }

  llvm::StringRef getClangName() {
    if (!method->getDeclName().isIdentifier())
      return "";

    return method->getName();
  }

  // This should be handled as snake case. See: rdar://89453010
  std::string importNameAsCamelCaseName() {
    std::string output;
    auto kind = classify();
    if (kind == Kind::getter || kind == Kind::setter) {
      output = getClangName().drop_front(3).str();
    } else {
      output = getClangName().str();
    }

    if (output.empty())
      return output;

    // No work to do.
    if (classifyNameKind() == NameKind::lower)
      return output;

    // The first character is always lowercase.
    output.front() = std::tolower(output.front());

    if (classifyNameKind() == NameKind::snake) {
      for (std::size_t i = 0; i < output.size(); i++) {
        size_t next = i + 1;
        if (output[i] == '_') {
          // If the first or last element is an underscore, remove it.
          if (i == 0 || next == output.size()) {
            output.erase(i, 1);
          } else if (next < output.size()) {
            // If the current element is an underscore, capitalize the element
            // next to it, and remove the extra element.
            output[i] = std::toupper(output[next]);
            output.erase(next, 1);
          }
        }
      }
      return output;
    }

    // We already lowercased the first element, so start at one. Look at the
    // current element and the next one. To handle cases like UTF8String, start
    // making all the uppercase characters lower, until we see an upper case
    // character followed by a lower case character (i.e., "St").
    for (size_t i = 1; i < output.size(); i++) {
      size_t next = i + 1;

      // If we see two upper case characters (or an upper case character and a
      // number) make the current character lower case.
      if (std::isupper(output[i]) &&
          (std::isupper(output[next]) || std::isdigit(output[next]))) {
        output[i] = std::tolower(output[i]);
        // If we found an upper case character followed by a lower case
        // character, we went far enough. We're done.
      } else if (std::isupper(output[i]) && std::islower(output[next])) {
        break;
        // If we got to the end of the string, we're done.
      } else if (std::isupper(output[i]) && next + 1 > output.size()) {
        output[i] = std::tolower(output[i]);
        break;
      }
    }

    return output;
  }

private:
  const clang::CXXMethodDecl *method = nullptr;

  bool nameIsBlacklist() {
    // Names that start with "get" or "set" but aren't getters or setters.
    return llvm::StringSwitch<bool>(getClangName())
        .CasesLower({"getter", "setter", "get", "set"}, true)
        .Default(false);
  }
};

static bool hasComputedPropertyAttr(const clang::CXXMethodDecl *md) {
  return importer::hasSwiftAttribute(md, {"import_computed_property"});
}

/// Append the opted-in C++ getters and setters declared in \a record itself to
/// \a accessors.
static void
appendDeclaredCxxAccessors(ClangImporter::Implementation &Impl,
                           const clang::CXXRecordDecl *record,
                           SmallVectorImpl<CxxAccessor> &accessors) {
  auto &info = Impl.getRecordInfo(record);
  if (info.declaresNoCxxAccessors)
    return;

  auto &ctx = Impl.SwiftContext;
  auto numAccessors = accessors.size();
  for (const auto *md : record->methods()) {
    if (!hasComputedPropertyAttr(md))
      continue;

    CXXMethodBridging bridging(md);
    auto kind = bridging.classify();
    if (kind != CXXMethodBridging::Kind::getter &&
        kind != CXXMethodBridging::Kind::setter)
      continue;

    // Some names, e.g., get_(), leave no property name.
    auto name = bridging.importNameAsCamelCaseName();
    if (name.empty())
      continue;

    accessors.push_back(
        {md, ctx.getIdentifier(name), kind == CXXMethodBridging::Kind::setter});
  }

  if (accessors.size() == numAccessors)
    info.declaresNoCxxAccessors = true;
}

/// The opted-in C++ getters and setters declared in \a record or inherited from
/// a base (except an FRT's Swift superclass).
static ArrayRef<CxxAccessor>
getCxxComputedPropertyAccessors(ClangImporter::Implementation &Impl,
                                const clang::CXXRecordDecl *record) {
  auto &info = Impl.getRecordInfo(record);
  if (info.cxxAccessorsComputed)
    return info.cxxAccessors;
  info.cxxAccessorsComputed = true;

  auto &ctx = Impl.SwiftContext;

  // An FRT inherits the members of its Swift superclass through the superclass
  // chain, so that base's accessors are not collected here.
  const clang::CXXRecordDecl *superclass =
      evaluateOrDefault(ctx.evaluator,
                        ForeignReferenceTypeInfoRequest({record}), {})
          .getPrimarySuperclass();

  // Walk the record and its reachable bases, in declaration order.
  SmallVector<CxxAccessor, 4> accessors;
  SmallPtrSet<const clang::RecordDecl *, 4> visited;
  SmallVector<const clang::CXXRecordDecl *, 4> worklist{record};
  while (!worklist.empty()) {
    const auto *cur = worklist.pop_back_val();
    if (!visited.insert(cur->getCanonicalDecl()).second)
      continue;

    appendDeclaredCxxAccessors(Impl, cur, accessors);

    for (auto base : llvm::reverse(cur->bases())) {
      auto *baseRecord = base.getType()->getAsCXXRecordDecl();
      if (baseRecord)
        baseRecord = baseRecord->getDefinition();
      if (!baseRecord || importer::isSymbolicCircularBase(cur, baseRecord) ||
          (superclass &&
           baseRecord->getCanonicalDecl() == superclass->getCanonicalDecl()))
        continue;
      worklist.push_back(baseRecord);
    }
  }

  if (!accessors.empty())
    info.cxxAccessors = ctx.AllocateCopy(accessors);
  return info.cxxAccessors;
}
} // namespace

VarDecl *ClangImporter::Implementation::lookupAndImportComputedProperty(
    NominalTypeDecl *Struct, Identifier name) {
  auto *record = dyn_cast<clang::CXXRecordDecl>(Struct->getClangDecl());
  if (record)
    record = record->getDefinition();
  if (!record)
    return nullptr;

  auto accessors = getCxxComputedPropertyAccessors(*this, record);
  SmallVector<CxxAccessor, 4> named;
  bool allDeclaredInRecord = true;
  for (auto accessor : accessors) {
    if (accessor.property != name)
      continue;
    named.push_back(accessor);
    if (accessor.method->getDeclContext() != record)
      allDeclaredInRecord = false;
  }
  if (named.empty())
    return nullptr;

  auto [it, inserted] =
      CxxComputedProperties.try_emplace({Struct, name}, nullptr);
  if (!inserted)
    return it->second;

  // From this point onward, if we return early, future calls to this function
  // will return null.

  SmallVector<CXXOverload, 2> cxxGetters, cxxSetters;
  auto addOverload = [&](CxxAccessor accessor, CXXOverload overload) {
    (accessor.isSetter ? cxxSetters : cxxGetters).push_back(overload);
  };

  // Accessors declared in the record itself can be used directly.
  if (allDeclaredInRecord) {
    for (auto accessor : named)
      addOverload(accessor, {accessor.method, clang::AS_none});
  } else {
    // Look up each spelling from the record, so that C++ name hiding and the
    // access of inherited accessors apply.
    SmallVector<clang::DeclarationName, 2> spellings;
    for (auto accessor : named) {
      if (!llvm::is_contained(spellings, accessor.method->getDeclName()))
        spellings.push_back(accessor.method->getDeclName());
    }

    for (auto spelling : spellings) {
      auto R = lookupCXXMember(getClangSema(), spelling, record);
      if (!R)
        continue;
      for (auto overload :
           filterMethodOverloads(*R, record, /*withTemplates=*/false)) {

        // Lookup may yield a different redeclaration than the one in the class
        // body, e.g., an out-of-line definition, so compare by canonical decl.
        auto *accessor = llvm::find_if(named, [&](CxxAccessor a) {
          return a.method->getCanonicalDecl() ==
                 overload.method->getCanonicalDecl();
        });
        if (accessor == named.end())
          continue;

        // An inherited member that is inaccessible from the record,
        // e.g., a private member of a base, is found with AS_none.
        if (overload.method->getDeclContext() != record &&
            overload.access == clang::AS_none)
          continue;

        addOverload(*accessor, overload);
      }
    }
  }

  if (cxxGetters.empty() && cxxSetters.empty())
    return nullptr;

  // A property without a getter is marked unavailable when it is synthesized.
  StringRef unavailableReason;
  if (cxxGetters.size() > 1)
    unavailableReason = "C++ type has multiple getters for this property";
  else if (cxxGetters.size() == 1 && cxxSetters.size() > 1)
    unavailableReason = "C++ type has multiple setters for this property";

  auto importAccessor = [&](CXXOverload overload) -> FuncDecl * {
    auto *func = importUnderlyingFunction(*this, overload, Struct);
    if (!func || func->getDeclContext() != Struct || func->isUnavailable())
      return nullptr;
    return func;
  };

  FuncDecl *getter = nullptr;
  if (!cxxGetters.empty()) {
    // If there are multiple getters, prefer the const one.
    CXXOverload cxxGetter;
    for (auto overload : cxxGetters)
      cxxGetter.pickPreferringConst(overload);
    getter = importAccessor(cxxGetter);
    if (!getter)
      return nullptr;
  }

  auto *setter =
      cxxSetters.empty() ? nullptr : importAccessor(cxxSetters.front());
  if (!getter && !setter)
    return nullptr;

  auto *property =
      SwiftDeclSynthesizer(*this).makeComputedPropertyFromCXXMethods(
          name, getter, setter);
  if (!unavailableReason.empty())
    markUnavailable(property, unavailableReason);
  markMemberSynthesizedPerType(property);
  Struct->addMember(property);
  CxxComputedProperties[{Struct, name}] = property;

  // Like an FRT's methods, its property overrides one of the same name from
  // its Swift superclass chain, so that lookup does not find both.
  if (auto *classDecl = dyn_cast<ClassDecl>(Struct)) {
    for (auto *cls = classDecl->getSuperclassDecl(); cls;
         cls = cls->getSuperclassDecl()) {
      // Synthesize the superclass's property, if any.
      (void)importer::lookupDirectWithoutExtensions(cls, name);
      auto *overridden = CxxComputedProperties.lookup({cls, name});
      if (!overridden)
        continue;

      // FIXME: name is ambiguous when the base property cannot be overridden
      // by this derived property; there could be a better diagnostic for this.

      // A property cannot override one of a different type.
      if (!property->getInterfaceType()->isEqual(
              overridden->getInterfaceType()))
        break;

      // A property cannot override one with a setter if it has none.
      auto *overriddenSetter = overridden->getAccessor(AccessorKind::Set);
      if (overriddenSetter && !setter)
        break;

      property->setOverriddenDecl(overridden);
      property->getAccessor(AccessorKind::Get)
          ->setOverriddenDecl(overridden->getAccessor(AccessorKind::Get));
      if (overriddenSetter) {
        property->getAccessor(AccessorKind::Set)
            ->setOverriddenDecl(overriddenSetter);
      }
      break;
    }
  }
  return property;
}

void ClangImporter::Implementation::lookupAndImportComputedProperties(
    NominalTypeDecl *Struct) {
  auto *record = dyn_cast<clang::CXXRecordDecl>(Struct->getClangDecl());
  if (record)
    record = record->getDefinition();
  if (!record)
    return;

  for (auto accessor : getCxxComputedPropertyAccessors(*this, record))
    (void)lookupAndImportComputedProperty(Struct, accessor.property);
}

const clang::CXXMethodDecl *
ClangImporter::lookupCXXAssignmentOperator(const clang::CXXRecordDecl *decl,
                                           bool isMove) {
  if (decl->isAnonymousStructOrUnion())
    return nullptr;

  auto &sema = Impl.getClangSema();
  auto *record = const_cast<clang::CXXRecordDecl *>(decl);

  clang::CXXMethodDecl *assignOp =
      isMove ? sema.LookupMovingAssignment(record, /*Quals=*/0,
                                           /*RValueThis=*/false,
                                           /*ThisQuals=*/0)
             : sema.LookupCopyingAssignment(record, clang::Qualifiers::Const,
                                            /*RValueThis=*/false,
                                            /*ThisQuals=*/0);

  if (!assignOp)
    return nullptr;

  if (!assignOp->isCopyAssignmentOperator() &&
      !assignOp->isMoveAssignmentOperator())
    return nullptr;

  if (assignOp->isDeleted())
    return nullptr;

  if (assignOp->getAccess() != clang::AS_public)
    return nullptr;

  return assignOp;
}
