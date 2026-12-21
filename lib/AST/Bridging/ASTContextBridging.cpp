//===--- Bridging/ASTContextBridging.cpp ----------------------------------===//
//
// This source file is part of the Swift.org open source project
//
// Copyright (c) 2022-2025 Apple Inc. and the Swift project authors
// Licensed under Apache License v2.0 with Runtime Library Exception
//
// See https://swift.org/LICENSE.txt for license information
// See https://swift.org/CONTRIBUTORS.txt for the list of Swift project authors
//
//===----------------------------------------------------------------------===//

#include "swift/AST/ASTBridging.h"

#include "swift/AST/ASTContext.h"
#include "swift/AST/ASTContextGlobalCache.h"
#include "swift/AST/AvailabilitySpec.h"
#include "swift/AST/SourceFile.h"
#include "swift/Bridging/BasicSwift.h"

using namespace swift;

//===----------------------------------------------------------------------===//
// MARK: ASTContext
//===----------------------------------------------------------------------===//

Identifier BridgedASTContext_getIdentifier(BridgedASTContext cContext,
                                           BridgedStringRef cStr) {
  return cContext.unbridged().getIdentifier(cStr.unbridged());
}

Identifier BridgedASTContext__getIdentifier(BridgedASTContext cContext,
                                            BridgedStringRef cStr) {
  return cContext.unbridged().getIdentifier(cStr.unbridged());
}

BridgedStringRef BridgedASTContext_aliasForAliasedRealModuleName(
    BridgedASTContext cContext, Identifier name) {
  auto &ctx = cContext.unbridged();
  using Option = ASTContext::ModuleAliasLookupOption;
  if (!ctx.getRealModuleName(name, Option::realNameFromAlias).empty())
    return BridgedStringRef();
  return ctx.getRealModuleName(name, Option::aliasFromRealName).str();
}

bool BridgedASTContext_allowsDollarIdentifierDecls(BridgedASTContext cContext,
                                                   SourceLoc loc,
                                                   BridgedDeclContext cDC) {
  auto &ctx = cContext.unbridged();
  if (ctx.LangOpts.EnableDollarIdentifiers)
    return true;
  if (auto *sf = cDC.unbridged()->getParentSourceFile())
    if (sf->Kind == SourceFileKind::Interface)
      return true;
  if (loc.isInvalid())
    return false;
  auto bufferID = ctx.SourceMgr.findBufferContainingLoc(loc);
  return ctx.SourceMgr.getGeneratedSourceInfo(bufferID) != nullptr;
}

Identifier BridgedASTContext_getDollarIdentifier(BridgedASTContext cContext,
                                                 size_t idx) {
  return cContext.unbridged().getDollarIdentifier(idx);
}

BridgedLangOptions BridgedASTContext_langOpts(BridgedASTContext cContext) {
  return cContext.unbridged().LangOpts;
}

bool BridgedLangOptions_isLanguageModeAtLeast(BridgedLangOptions cLangOpts,
                                              SwiftInt major, SwiftInt minor) {
  for (auto mode : LanguageMode::allSupportedModes()) {
    if (mode.version() == std::make_pair((unsigned)major, (unsigned)minor))
      return cLangOpts.unbridged().isLanguageModeAtLeast(mode);
  }
  llvm_unreachable("not a supported language mode");
}

unsigned BridgedASTContext::getMajorLanguageVersion() const {
  return unbridged().LangOpts.EffectiveLanguageVersion[0];
}

BridgedDiagnosticEngine BridgedASTContext::getDiags() const {
  return &unbridged().Diags;
}

bool BridgedASTContext_canImport(BridgedASTContext cContext,
                                 BridgedStringRef importPath,
                                 SourceLoc canImportLoc,
                                 BridgedCanImportVersion versionKind,
                                 const SwiftInt *_Nullable versionComponents,
                                 SwiftInt numVersionComponents) {
  // Map the version.
  llvm::VersionTuple version;
  switch (numVersionComponents) {
  case 0:
    break;
  case 1:
    version = llvm::VersionTuple(versionComponents[0]);
    break;
  case 2:
    version = llvm::VersionTuple(versionComponents[0], versionComponents[1]);
    break;
  case 3:
    version = llvm::VersionTuple(versionComponents[0], versionComponents[1],
                                 versionComponents[2]);
    break;
  case 4:
    version = llvm::VersionTuple(versionComponents[0], versionComponents[1],
                                 versionComponents[2], versionComponents[3]);
    break;
  default:
    version = llvm::VersionTuple(versionComponents[0], versionComponents[1],
                                 versionComponents[2], versionComponents[3],
                                 versionComponents[4]);
    break;
  }

  ImportPath::Module::Builder builder(cContext.unbridged(),
                                      importPath.unbridged(), /*separator=*/'.',
                                      canImportLoc);
  return cContext.unbridged().canImportModule(
      builder.get(), canImportLoc, version,
      versionKind == CanImportUnderlyingVersion);
}

bool BridgedASTContext_testCanImport(BridgedASTContext cContext,
                                     BridgedStringRef importPath,
                                     BridgedCanImportVersion versionKind,
                                     const SwiftInt *_Nullable versionComponents,
                                     SwiftInt numVersionComponents) {
  llvm::VersionTuple version;
  switch (numVersionComponents) {
  case 0:
    break;
  case 1:
    version = llvm::VersionTuple(versionComponents[0]);
    break;
  case 2:
    version = llvm::VersionTuple(versionComponents[0], versionComponents[1]);
    break;
  case 3:
    version = llvm::VersionTuple(versionComponents[0], versionComponents[1],
                                 versionComponents[2]);
    break;
  case 4:
    version = llvm::VersionTuple(versionComponents[0], versionComponents[1],
                                 versionComponents[2], versionComponents[3]);
    break;
  default:
    version = llvm::VersionTuple(versionComponents[0], versionComponents[1],
                                 versionComponents[2], versionComponents[3],
                                 versionComponents[4]);
    break;
  }

  ImportPath::Module::Builder builder(cContext.unbridged(),
                                      importPath.unbridged(), /*separator=*/'.',
                                      SourceLoc());
  return cContext.unbridged().testImportModule(
      builder.get(), version, versionKind == CanImportUnderlyingVersion);
}

BridgedAvailabilityMacroMap BridgedASTContext::getAvailabilityMacroMap() const {
  return &unbridged().getAvailabilityMacroMap();
}

void *BridgedASTContext_staticBuildConfiguration(BridgedASTContext cContext) {
  ASTContext &ctx = cContext.unbridged();
  auto &cache = ctx.getGlobalCache();
  if (!cache.StaticBuildConfiguration) {
    if (!cache.StaticBuildConfigurationCleanupRegistered) {
      ctx.addCleanup([&cache] {
        swift_Basic_freeStaticBuildConfiguration(
            cache.StaticBuildConfiguration);
      });
      cache.StaticBuildConfigurationCleanupRegistered = true;
    }
    cache.StaticBuildConfiguration =
        swift_Basic_createStaticBuildConfiguration(ctx.LangOpts);
  }

  return cache.StaticBuildConfiguration;
}

void ASTContext::invalidateStaticBuildConfiguration() {
  auto &cache = getGlobalCache();
  swift_Basic_freeStaticBuildConfiguration(cache.StaticBuildConfiguration);
  cache.StaticBuildConfiguration = nullptr;
}
