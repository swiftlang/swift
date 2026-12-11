//===-------- ModuleInterfaceLoader.h - Loads .swiftinterface files -------===//
//
// This source file is part of the Swift.org open source project
//
// Copyright (c) 2019 Apple Inc. and the Swift project authors
// Licensed under Apache License v2.0 with Runtime Library Exception
//
// See https://swift.org/LICENSE.txt for license information
// See https://swift.org/CONTRIBUTORS.txt for the list of Swift project authors
//
//===----------------------------------------------------------------------===//
///
/// \file This implements the logic for loading and building module
/// interfaces.
///
/// === Loading Module Interfaces ===
///
/// If there is a .swiftinterface file corresponding to a given module name
/// present in the frontend's search paths, then this module loader will look in
/// the following places for a module:
///
/// - First, look in the module cache (specified by -module-cache-path)
///   - We check here first because an existing .swiftmodule might be
///     out-of-date, necessitating a rebuild. If a cached module is out-of-date,
///     it's simply rebuilt.
/// - Next, look adjacent to the .swiftinterface. If we find a module that's
///   either loadable by this compiler, valid, and up-to-date, or totally
///   unreadable, then delegate to the serialized module loader to either load
///   or diagnose it.
/// - Finally, look in the prebuilt module cache (specified
///   by -prebuilt-module-cache-path)
///
/// If we can't find an appropriate module to load, we can always fall back and
/// recompile the .swiftinterface file.
///
/// === Dependency Checking ===
///
/// Cached modules keep track of their dependencies' last modification time and
/// file size. This means that checking if a module is up-to-date requires
/// `stat`ing the dependencies and comparing the results from the filesystem
/// with the results in the module.
///
/// Prebuilt modules, on the other hand, won't have a reliable modification
/// time, as their dependencies live in the SDK. Prebuilt modules will instead
/// keep track of the size and content hash of their dependencies.
/// In order to avoid constantly re-hashing the dependencies, however, we will
/// install a "forwarding module" in the regular cache.
/// This "forwarding module"
///  - Points to the prebuilt module on disk, and
///  - Lists modification times from the last time we verified the content
///
/// So, to recap, there are 4 kinds of modules:
/// ┌───────────────────────────────┐
/// │     ┌───┐           ┌───┐     │
/// │     │ I │           │ M │     │
/// │     └───┘           └───┘     │
/// │ .swiftinterface  .swiftmodule │
/// │     ┌───┐           ┌───┐     │
/// │     │ P │           │ F │     │
/// │     └───┘           └───┘     │
/// │   Prebuilt        Forwarding  │
/// │ .swiftmodule     .swiftmodule │
/// └───────────────────────────────┘
///
/// - Prebuilt modules have hash-based dependencies, cached modules have
///   mod-time-based dependencies
/// - Forwarding modules point to prebuilt modules and augment them with
///   modification times
///
/// === Example Cache ===
///
/// Here's an example of what's in a prebuilt cache or module cache.
///
/// Say there are 4 frameworks, each exposing a .swiftinterface file.
/// Then, we pre-build 2 of those frameworks and put them in the prebuilt cache.
/// Finally, we import all 4 of those frameworks while building a project.
///
/// For the 2 frameworks with modules in the prebuilt cache, we'll have
/// installed 2 forwarding modules. For the other 2 frameworks, we'll have
/// compiled the interfaces and put them in the module cache.
///
///                   ┌─────┐
///  ┌────────────────┤ SDK ├───────────────┐
///  │                └─────┘               │
///  │          ┌────────────────┐          │  ┌────────────────┐
///  │  ┌───────┤ Framework Dirs ├────────┐ │ ┌┤ Prebuilt Cache ├┐
///  │  │       └────────────────┘        │ │ │└────────────────┘│
///  │  │  ┌───┐   ┌───┐   ┌───┐   ┌───┐  │ │ │   ┌───┐  ┌───┐   │
///  │  │  │ I │   │ I │   │ I │   │ I │◀─┼─┼─┼───│ P │  │ P │◀═╗│
///  │  │  └───┘   └───┘   └───┘   └───┘  │ │ │   └───┘  └───┘  ║│
///  │  │    ▲       ▲       ▲            │ │ │     ▲      │    ║│
///  │  └────┼───────┼───────┼────────────┘ │ └─────╫──────┼────╫┘
///  │       │       │       └──────────────┼───────╫──────┘    ║
///  └───────┼───────┼──────────────────────┘       ║           ║
///          │       │   ┌───────────────┐          ║           ║
///          │  ┌────┼───┤ Module Cache  ├────────┐ ║           ║
///          │  │    │   └───────────────┘        │ ║           ║
///          │  │  ┌───┐   ┌───┐   ┌───┐   ┌───┐  │ ║           ║
///          │  │  │ M │   │ M │   │ F │   │ F │  │ ║           ║
///          │  │  └───┘   └───┘   └───┘   └───┘  │ ║           ║
///          │  │            │       ║       ╚════╪═╝           ║
///          │  └────────────┼───────╫────────────┘             ║
///          └───────────────┘       ╚══════════════════════════╝
///
//===----------------------------------------------------------------------===//

#ifndef SWIFT_FRONTEND_MODULEINTERFACELOADER_H
#define SWIFT_FRONTEND_MODULEINTERFACELOADER_H

#include "swift/Basic/LLVM.h"
#include "swift/Frontend/Frontend.h"
#include "swift/Frontend/ModuleInterfaceSupport.h"
#include "swift/Serialization/SerializedModuleLoader.h"
#include "llvm/Support/Error.h"
#include "llvm/Support/FormatVariadic.h"
#include "llvm/Support/MemoryBuffer.h"
#include "llvm/Support/StringSaver.h"

namespace llvm {
namespace cas {
class ObjectStore;
class ActionCache;
} // namespace cas
} // namespace llvm

namespace clang {
class CompilerInstance;
}

namespace unittest {
class ModuleInterfaceLoaderTest;
}

namespace swift {

class LangOptions;
class SearchPathOptions;
class CompilerInvocation;

/// A ModuleLoader that loads explicitly built Swift modules specified via
/// -swift-module-file or modules found in a provided
/// -explicit-swift-module-map-file JSON input.
class ExplicitSwiftModuleLoader : public SerializedModuleLoaderBase {
  explicit ExplicitSwiftModuleLoader(
      ASTContext &ctx, DependencyTracker *tracker, ModuleLoadingMode loadMode,
      bool IgnoreSwiftSourceInfoFile,
      std::unique_ptr<ExplicitSwiftModuleMap> ExplicitModuleMap,
      std::unique_ptr<ExplicitClangModuleMap> ExplicitClangModuleMap);

  bool findModule(ImportPath::Element moduleID,
                  SmallVectorImpl<char> *moduleInterfacePath,
                  SmallVectorImpl<char> *moduleInterfaceSourcePath,
                  std::unique_ptr<llvm::MemoryBuffer> *moduleBuffer,
                  std::unique_ptr<llvm::MemoryBuffer> *moduleDocBuffer,
                  std::unique_ptr<llvm::MemoryBuffer> *moduleSourceInfoBuffer,
                  std::string *cacheKey, bool isCanImportLookup,
                  bool isTestableDependencyLookup, bool &isFramework,
                  bool &isSystemModule, bool isSourceCanImport) override;

  std::error_code findModuleFilesInDirectory(
      ImportPath::Element ModuleID, const SerializedModuleBaseName &BaseName,
      SmallVectorImpl<char> *ModuleInterfacePath,
      SmallVectorImpl<char> *ModuleInterfaceSourcePath,
      std::unique_ptr<llvm::MemoryBuffer> *ModuleBuffer,
      std::unique_ptr<llvm::MemoryBuffer> *ModuleDocBuffer,
      std::unique_ptr<llvm::MemoryBuffer> *ModuleSourceInfoBuffer,
      bool isCanImportLookup, bool IsFramework,
      bool IsTestableDependencyLookup = false) override;

  bool canImportModule(ImportPath::Module named, SourceLoc loc,
                       ModuleVersionInfo *versionInfo,
                       bool isTestableDependencyLookup,
                       bool isSourceCanImport) override;

  bool isCached(StringRef DepPath) override { return false; };

  struct Implementation;
  Implementation &Impl;

public:
  static std::unique_ptr<ExplicitSwiftModuleLoader> create(
      ASTContext &ctx, DependencyTracker *tracker, ModuleLoadingMode loadMode,
      StringRef ExplicitSwiftModuleMapPath,
      const llvm::StringMap<std::string> &ExplicitSwiftModuleInputs,
      bool IgnoreSwiftSourceInfoFile,
      std::unique_ptr<ExplicitSwiftModuleMap> ExplicitModuleMap = nullptr,
      std::unique_ptr<ExplicitClangModuleMap> ExplicitClangModuleMap = nullptr);

  /// Append visible module names to \p names. Note that names are possibly
  /// duplicated, and not guaranteed to be ordered in any way.
  void collectVisibleTopLevelModuleNames(
      SmallVectorImpl<Identifier> &names) const override;
  ~ExplicitSwiftModuleLoader();
  ExplicitSwiftModuleMap *getExplicitSwiftModuleMap() override;
  ExplicitClangModuleMap *getExplicitClangModuleMap() override;
};

class ExplicitCASModuleLoader : public SerializedModuleLoaderBase {
  explicit ExplicitCASModuleLoader(
      ASTContext &ctx, llvm::cas::ObjectStore &CAS,
      llvm::cas::ActionCache &cache, DependencyTracker *tracker,
      ModuleLoadingMode loadMode, bool IgnoreSwiftSourceInfoFile,
      std::unique_ptr<ExplicitSwiftModuleMap> ExplicitModuleMap,
      std::unique_ptr<ExplicitClangModuleMap> ExplicitClangModuleMap);

  bool findModule(ImportPath::Element moduleID,
                  SmallVectorImpl<char> *moduleInterfacePath,
                  SmallVectorImpl<char> *moduleInterfaceSourcePath,
                  std::unique_ptr<llvm::MemoryBuffer> *moduleBuffer,
                  std::unique_ptr<llvm::MemoryBuffer> *moduleDocBuffer,
                  std::unique_ptr<llvm::MemoryBuffer> *moduleSourceInfoBuffer,
                  std::string *cacheKey, bool isCanImportLookup,
                  bool isTestableDependencyLookup, bool &isFramework,
                  bool &isSystemModule, bool isSourceCanImport) override;

  std::error_code findModuleFilesInDirectory(
      ImportPath::Element ModuleID, const SerializedModuleBaseName &BaseName,
      SmallVectorImpl<char> *ModuleInterfacePath,
      SmallVectorImpl<char> *ModuleInterfaceSourcePath,
      std::unique_ptr<llvm::MemoryBuffer> *ModuleBuffer,
      std::unique_ptr<llvm::MemoryBuffer> *ModuleDocBuffer,
      std::unique_ptr<llvm::MemoryBuffer> *ModuleSourceInfoBuffer,
      bool IsCanImportLookup, bool IsFramework,
      bool IsTestableDependencyLookup = false) override;

  bool canImportModule(ImportPath::Module named, SourceLoc loc,
                       ModuleVersionInfo *versionInfo,
                       bool isTestableDependencyLookup,
                       bool isSourceCanImport) override;

  struct Implementation;
  Implementation &Impl;

public:
  static std::unique_ptr<ExplicitCASModuleLoader> create(
      ASTContext &ctx, llvm::cas::ObjectStore &CAS,
      llvm::cas::ActionCache &cache, DependencyTracker *tracker,
      ModuleLoadingMode loadMode, StringRef ExplicitSwiftModuleMapPath,
      const llvm::StringMap<std::string> &ExplicitSwiftModuleInputs,
      bool IgnoreSwiftSourceInfoFile,
      std::unique_ptr<ExplicitSwiftModuleMap> ExplicitModuleMap = nullptr,
      std::unique_ptr<ExplicitClangModuleMap> ExplicitClangModuleMap = nullptr);

  /// Append visible module names to \p names. Note that names are possibly
  /// duplicated, and not guaranteed to be ordered in any way.
  void collectVisibleTopLevelModuleNames(
      SmallVectorImpl<Identifier> &names) const override;

  ~ExplicitCASModuleLoader();
  ExplicitSwiftModuleMap *getExplicitSwiftModuleMap() override;
  ExplicitClangModuleMap *getExplicitClangModuleMap() override;
};

/// Explicitly-specified Swift module inputs.
struct ExplicitSwiftModuleInputInfo {
  ExplicitSwiftModuleInputInfo(
      std::string modulePath, std::optional<std::string> moduleAlias,
      std::optional<std::string> moduleDocPath,
      std::optional<std::string> moduleSourceInfoPath,
      std::optional<std::vector<std::string>> headerDependencyPaths,
      bool isFramework = false, bool isSystem = false,
      std::optional<std::string> moduleCacheKey = std::nullopt,
      std::optional<std::string> libraryLevel = std::nullopt,
      std::optional<std::string> moduleDocCacheKey = std::nullopt,
      std::optional<std::string> moduleSourceInfoCacheKey = std::nullopt)
      : modulePath(modulePath), moduleAlias(moduleAlias),
        moduleDocPath(moduleDocPath),
        moduleSourceInfoPath(moduleSourceInfoPath),
        headerDependencyPaths(headerDependencyPaths), isFramework(isFramework),
        isSystem(isSystem), moduleCacheKey(moduleCacheKey),
        libraryLevel(libraryLevel), moduleDocCacheKey(moduleDocCacheKey),
        moduleSourceInfoCacheKey(moduleSourceInfoCacheKey) {}
  /// Path of the .swiftmodule file.
  std::string modulePath;
  /// Any alias for this module.
  std::optional<std::string> moduleAlias;
  /// Path of the .swiftmoduledoc file.
  std::optional<std::string> moduleDocPath;
  /// Path of the .swiftsourceinfo file.
  std::optional<std::string> moduleSourceInfoPath;
  /// Paths of the precompiled header dependencies of this module.
  std::optional<std::vector<std::string>> headerDependencyPaths;
  /// A flag that indicates whether this module is a framework
  bool isFramework = false;
  /// A flag that indicates whether this module is a system module
  bool isSystem = false;
  /// The cache key for the swift module.
  std::optional<std::string> moduleCacheKey;
  /// The library level of this module (e.g. "api", "spi").
  std::optional<std::string> libraryLevel;
  /// The CASID for the .swiftdoc file blob, if any.
  std::optional<std::string> moduleDocCacheKey;
  /// The CASID for the .swiftsourceinfo file blob, if any.
  std::optional<std::string> moduleSourceInfoCacheKey;
};

/// Explicitly-specified Clang module inputs.
struct ExplicitClangModuleInputInfo {
  ExplicitClangModuleInputInfo(
      std::string moduleMapPath, std::string modulePath,
      std::optional<std::string> moduleAlias, bool isFramework = false,
      bool isSystem = false, bool isBridgingHeaderDependency = true,
      std::optional<std::string> moduleCacheKey = std::nullopt,
      std::optional<std::string> libraryLevel = std::nullopt)
      : moduleMapPath(moduleMapPath), modulePath(modulePath),
        moduleAlias(moduleAlias), isFramework(isFramework), isSystem(isSystem),
        isBridgingHeaderDependency(isBridgingHeaderDependency),
        moduleCacheKey(moduleCacheKey), libraryLevel(libraryLevel) {}
  /// Path of the Clang module map file.
  std::string moduleMapPath;
  /// Path of a compiled Clang explicit module file (pcm).
  std::string modulePath;
  std::optional<std::string> moduleAlias;
  /// A flag that indicates whether this module is a framework
  bool isFramework = false;
  /// A flag that indicates whether this module is a system module
  bool isSystem = false;
  /// A flag that indicates whether this is a module dependency of a textual
  /// header input
  bool isBridgingHeaderDependency = true;
  /// The cache key for clang module.
  std::optional<std::string> moduleCacheKey;
  /// The library level of this module (e.g. "api", "spi").
  std::optional<std::string> libraryLevel;
};

struct ExplicitSwiftModuleMap
    : public llvm::StringMap<ExplicitSwiftModuleInputInfo> {};

struct ExplicitClangModuleMap
    : public llvm::StringMap<ExplicitClangModuleInputInfo> {};

/// Parser of explicit module maps passed into the compiler.
//  [
//    {
//      "moduleName": "A",
//      "modulePath": "A.swiftmodule",
//      "docPath": "A.swiftdoc",
//      "sourceInfoPath": "A.swiftsourceinfo",
//      "isFramework": false,
//      "clangModuleMapPath": "A/module.modulemap",
//      "clangModulePath": "A.pcm",
//      "moduleCacheKey": "llvmcas://<hash>",
//      "clangModuleCacheKey": "llvmcas://<hash>",
//    },
//    {
//      "moduleName": "B",
//      "modulePath": "B.swiftmodule",
//      "docPath": "B.swiftdoc",
//      "sourceInfoPath": "B.swiftsourceinfo",
//      "isFramework": false,
//      "clangModuleMapPath": "B/module.modulemap",
//      "clangModulePath": "B.pcm",
//      "moduleCacheKey": "llvmcas://<hash>",
//      "clangModuleCacheKey": "llvmcas://<hash>",
//    }
//  ]
class ExplicitModuleMapParser {
public:
  ExplicitModuleMapParser(llvm::BumpPtrAllocator &Allocator) : Saver(Allocator) {}

  llvm::Error
  parseSwiftExplicitModuleMap(llvm::MemoryBufferRef BufferRef,
                              ExplicitSwiftModuleMap &swiftModuleMap,
                              ExplicitClangModuleMap &clangModuleMap,
                              llvm::StringMap<std::string> &moduleAliases) {
    using namespace llvm::yaml;
    // Use a new source manager instead of the one from ASTContext because we
    // don't want the JSON file to be persistent.
    llvm::SourceMgr SM;
    Stream Stream(BufferRef, SM);
    for (auto DI = Stream.begin(); DI != Stream.end(); ++DI) {
      assert(DI != Stream.end() && "Failed to read a document");
      if (auto *MN = dyn_cast_or_null<SequenceNode>(DI->getRoot())) {
        for (auto &entry : *MN) {
          if (auto Err = parseSingleModuleEntry(entry, swiftModuleMap,
                                                clangModuleMap, moduleAliases))
            return Err;
        }
      } else {
        return llvm::createStringError("invalid JSON root object");
      }
    }
    return llvm::Error::success(); // success
  }

private:
  StringRef getScalaNodeText(llvm::yaml::Node *N) {
    SmallString<32> Buffer;
    return Saver.save(cast<llvm::yaml::ScalarNode>(N)->getValue(Buffer));
  }

  static bool parseBoolValue(StringRef val) {
    auto valStr = val.str();
    valStr.erase(std::remove(valStr.begin(), valStr.end(), '\n'), valStr.end());
    if (valStr.compare("true") == 0)
      return true;
    else if (valStr.compare("false") == 0)
      return false;
    else
      llvm_unreachable("Unexpected JSON value for isFramework");
  }

  llvm::Error
  parseSingleModuleEntry(llvm::yaml::Node &node,
                         ExplicitSwiftModuleMap &swiftModuleMap,
                         ExplicitClangModuleMap &clangModuleMap,
                         llvm::StringMap<std::string> &moduleAliases) {
    using namespace llvm::yaml;
    auto *mapNode = dyn_cast<MappingNode>(&node);
    if (!mapNode)
      return llvm::createStringError("incorrect entry type");
    StringRef moduleName;
    std::optional<std::string> swiftModulePath, swiftModuleDocPath,
        swiftModuleSourceInfoPath, swiftModuleCacheKey,
        swiftModuleDocCacheKey, swiftModuleSourceInfoCacheKey,
        clangModuleCacheKey, moduleAlias, libraryLevel;
    std::optional<std::vector<std::string>> headerDependencyPaths;
    std::string clangModuleMapPath = "", clangModulePath = "";
    bool isFramework = false, isSystem = false,
         // The default value is 'true' in case the build system does not yet
         // support emitting this field, in which case we must be conservative and
         // ensure all dependencies get '-fmodule-map-file', instead of strictly
         // module dependencies of textual header inputs.
         isBridgingHeaderDependency = true;
    for (auto &entry : *mapNode) {
      auto key = getScalaNodeText(entry.getKey());
      if (key == "prebuiltHeaderDependencyPaths") {
        continue;
      } else {
        auto val = getScalaNodeText(entry.getValue());
        if (key == "moduleName") {
          moduleName = val;
        } else if (key == "modulePath") {
          swiftModulePath = val.str();
        } else if (key == "docPath") {
          swiftModuleDocPath = val.str();
        } else if (key == "sourceInfoPath") {
          swiftModuleSourceInfoPath = val.str();
        } else if (key == "isFramework") {
          isFramework = parseBoolValue(val);
        } else if (key == "isSystem") {
          isSystem = parseBoolValue(val);
        } else if (key == "clangModuleMapPath") {
          clangModuleMapPath = val.str();
        } else if (key == "clangModulePath") {
          clangModulePath = val.str();
        } else if (key == "moduleCacheKey") {
          swiftModuleCacheKey = val.str();
        } else if (key == "moduleDocCacheKey") {
          swiftModuleDocCacheKey = val.str();
        } else if (key == "moduleSourceInfoCacheKey") {
          swiftModuleSourceInfoCacheKey = val.str();
        } else if (key == "clangModuleCacheKey") {
          clangModuleCacheKey = val.str();
        } else if (key == "isBridgingHeaderDependency") {
          isBridgingHeaderDependency = parseBoolValue(val);
        } else if (key == "moduleAlias") {
          moduleAlias = val.str();
        } else if (key == "libraryLevel") {
          libraryLevel = val.str();
        } else {
          // Being forgiving for future fields.
          continue;
        }
      }
    }
    if (moduleName.empty())
      return llvm::createStringError("entry is missing module name");

    bool didInsert;
    if (swiftModulePath.has_value()) {
      assert((clangModuleMapPath.empty() &&
              clangModulePath.empty()) &&
             "Unexpected Clang dependency details for Swift module");
      ExplicitSwiftModuleInputInfo entry(
          swiftModulePath.value(), moduleAlias, swiftModuleDocPath,
          swiftModuleSourceInfoPath, headerDependencyPaths, isFramework,
          isSystem, swiftModuleCacheKey, libraryLevel, swiftModuleDocCacheKey,
          swiftModuleSourceInfoCacheKey);
      didInsert = swiftModuleMap.try_emplace(moduleName, std::move(entry)).second;
    } else {
      assert((!clangModuleMapPath.empty() ||
              !clangModulePath.empty()) &&
             "Expected Clang dependency module");
      ExplicitClangModuleInputInfo entry(clangModuleMapPath, clangModulePath,
                                         moduleAlias, isFramework, isSystem,
                                         isBridgingHeaderDependency,
                                         clangModuleCacheKey, libraryLevel);
      didInsert = clangModuleMap.try_emplace(moduleName, std::move(entry)).second;
    }
    if (!didInsert)
      return llvm::createStringError(llvm::formatv(
          "duplicate {0} module with name {1}",
          swiftModulePath.has_value() ? "Swift" : "Clang", moduleName));

    if (moduleAlias.has_value()) {
      moduleAliases[*moduleAlias] = moduleName;
    }
    return llvm::Error::success();
  }

  llvm::StringSaver Saver;
};

class ModuleInterfaceLoaderOptions {
public:
  FrontendOptions::ActionType requestedAction =
      FrontendOptions::ActionType::EmitModuleOnly;
  bool remarkOnRebuildFromInterface = false;
  bool disableInterfaceLock = false;
  bool disableImplicitSwiftModule = false;
  bool disableBuildingInterface = false;
  std::optional<bool> downgradeInterfaceVerificationError;
  bool strictImplicitModuleContext = false;
  CompilerDebuggingOptions compilerDebuggingOptions;
  std::string mainExecutablePath;

  ModuleInterfaceLoaderOptions(const FrontendOptions &Opts,
                               bool inheritDebuggingOpts = false);
  ModuleInterfaceLoaderOptions() = default;
};

class ModuleInterfaceCheckerImpl: public ModuleInterfaceChecker {
  friend class ModuleInterfaceLoader;
  ASTContext &Ctx;
  std::string CacheDir;
  std::string PrebuiltCacheDir;
  std::string BackupInterfaceDir;
  ModuleInterfaceLoaderOptions Opts;

public:
  explicit ModuleInterfaceCheckerImpl(ASTContext &Ctx, StringRef cacheDir,
                                StringRef prebuiltCacheDir,
                                StringRef BackupInterfaceDir,
                                ModuleInterfaceLoaderOptions opts)
      : Ctx(Ctx), CacheDir(cacheDir), PrebuiltCacheDir(prebuiltCacheDir),
        BackupInterfaceDir(BackupInterfaceDir),
        Opts(opts) {}
  explicit ModuleInterfaceCheckerImpl(ASTContext &Ctx, StringRef cacheDir,
                                StringRef prebuiltCacheDir,
                                ModuleInterfaceLoaderOptions opts):
    ModuleInterfaceCheckerImpl(Ctx, cacheDir, prebuiltCacheDir, StringRef(),
                               opts) {}
  std::vector<std::string>
  getCompiledModuleCandidatesForInterface(StringRef moduleName,
                                          StringRef interfacePath) override;

  /// Given a list of potential ready-to-use compiled modules for \p interfacePath,
  /// check if any one of them is up-to-date. If so, emit a forwarding module
  /// to the candidate binary module to \p outPath.
  bool tryEmitForwardingModule(StringRef moduleName,
                               StringRef interfacePath,
                               ArrayRef<std::string> candidates,
                               llvm::vfs::OutputBackend &backend,
                               StringRef outPath) override;
  bool isCached(StringRef DepPath);
};

/// A ModuleLoader that runs a subordinate \c CompilerInvocation and
/// \c CompilerInstance to convert .swiftinterface files to .swiftmodule
/// files on the fly, caching the resulting .swiftmodules in the module cache
/// directory, and loading the serialized .swiftmodules from there.
class ModuleInterfaceLoader : public SerializedModuleLoaderBase {
  friend class unittest::ModuleInterfaceLoaderTest;
  explicit ModuleInterfaceLoader(
      ASTContext &ctx, ModuleInterfaceCheckerImpl &InterfaceChecker,
      DependencyTracker *tracker, ModuleLoadingMode loadMode,
      ArrayRef<std::string> PreferInterfaceForModules,
      bool IgnoreSwiftSourceInfoFile)
  : SerializedModuleLoaderBase(ctx, tracker, loadMode, IgnoreSwiftSourceInfoFile),
    InterfaceChecker(InterfaceChecker),
    PreferInterfaceForModules(PreferInterfaceForModules){}

  ModuleInterfaceCheckerImpl &InterfaceChecker;
  ArrayRef<std::string> PreferInterfaceForModules;

  std::error_code findModuleFilesInDirectory(
      ImportPath::Element ModuleID, const SerializedModuleBaseName &BaseName,
      SmallVectorImpl<char> *ModuleInterfacePath,
      SmallVectorImpl<char> *ModuleInterfaceSourcePath,
      std::unique_ptr<llvm::MemoryBuffer> *ModuleBuffer,
      std::unique_ptr<llvm::MemoryBuffer> *ModuleDocBuffer,
      std::unique_ptr<llvm::MemoryBuffer> *ModuleSourceInfoBuffer,
      bool IsCanImportLookup, bool IsFramework,
      bool IsTestableDependencyLookup = false) override;

  bool isCached(StringRef DepPath) override;
public:
  static std::unique_ptr<ModuleInterfaceLoader>
  create(ASTContext &ctx, ModuleInterfaceCheckerImpl &InterfaceChecker,
         DependencyTracker *tracker, ModuleLoadingMode loadMode,
         ArrayRef<std::string> PreferInterfaceForModules = {},
         bool IgnoreSwiftSourceInfoFile = false) {
    return std::unique_ptr<ModuleInterfaceLoader>(
      new ModuleInterfaceLoader(ctx, InterfaceChecker, tracker, loadMode,
                                PreferInterfaceForModules,
                                IgnoreSwiftSourceInfoFile));
  }

  /// Accessor used by LLDB.
  ModuleInterfaceLoaderOptions &getOptions();

  /// Append visible module names to \p names. Note that names are possibly
  /// duplicated, and not guaranteed to be ordered in any way.
  void collectVisibleTopLevelModuleNames(
      SmallVectorImpl<Identifier> &names) const override;

  /// Unconditionally build \p InPath (a swiftinterface file) to \p OutPath (as
  /// a swiftmodule file).
  ///
  /// A simplified version of the core logic in #openModuleFiles.
  static bool buildSwiftModuleFromSwiftInterface(
      SourceManager &SourceMgr, DiagnosticEngine &Diags,
      const SearchPathOptions &SearchPathOpts, const LangOptions &LangOpts,
      const ClangImporterOptions &ClangOpts, const CASOptions &CASOpts,
      const SILOptions &SILOpts,
      StringRef CacheDir, StringRef PrebuiltCacheDir,
      StringRef BackupInterfaceDir, StringRef ModuleName, StringRef InPath,
      StringRef OutPath, StringRef ABIOutputPath,
      ArrayRef<std::pair<std::string, std::string>> replayPrefixMap,
      bool SerializeDependencyHashes, bool TrackSystemDependencies,
      ModuleInterfaceLoaderOptions Opts,
      bool silenceInterfaceDiagnostics);

  /// Unconditionally build \p InPath (a swiftinterface file) to \p OutPath (as
  /// a swiftmodule file).
  ///
  /// Unlike the above `buildSwiftModuleFromSwiftInterface`, this method
  /// bypasses the instantiation of a `CompilerInstance` from the compiler
  /// configuration flags in the interface and instead directly uses the
  /// supplied \p Instance
  static bool buildExplicitSwiftModuleFromSwiftInterface(
      CompilerInstance &Instance, const StringRef moduleCachePath,
      const StringRef backupInterfaceDir, const StringRef prebuiltCachePath,
      const StringRef ABIDescriptorPath, StringRef interfacePath,
      StringRef outputPath, bool ShouldSerializeDeps,
      ArrayRef<std::string> CompiledCandidates,
      DependencyTracker *tracker = nullptr);
};

struct SwiftInterfaceInfo {
  /// The compiler arguments that were encoded in the swiftinterface.
  SmallVector<const char *, 64> Arguments;

  /// The string following `swift-compiler-version:` in the swiftinterface.
  std::string CompilerVersion;

  /// The tools version of the compiler (e.g. 5.8) that emitted the
  /// swiftinterface. This is extracted from the `CompilerVersion` string.
  std::optional<version::Version> CompilerToolsVersion;
};

namespace SwiftInterfaceModuleOutputPathResolution {
struct ResultTy {
  llvm::SmallString<256> outputPath;

  // Hash points to a segment of outputPath.
  StringRef hash;
};

using ArgListTy = std::vector<std::string>;

void setOutputPath(ResultTy &outputPath, const StringRef &moduleName,
                   const StringRef &interfacePath, const StringRef &sdkPath,
                   const CompilerInvocation &CI, const ArgListTy &extraArgs,
                   llvm::vfs::FileSystem &FS);
} // namespace SwiftInterfaceModuleOutputPathResolution

struct InterfaceSubContextDelegateImpl : InterfaceSubContextDelegate {
private:
  SourceManager &SM;
public:
  DiagnosticEngine *Diags;
private:
  llvm::BumpPtrAllocator Allocator;
  llvm::StringSaver ArgSaver;
  std::vector<StringRef> GenericArgs;
  CompilerInvocation genericSubInvocation;
  std::shared_ptr<llvm::cas::ObjectStore> CAS;
  std::shared_ptr<llvm::cas::ActionCache> ActionCache;

  template<typename ...ArgTypes>
  InFlightDiagnostic diagnose(StringRef interfacePath,
                              SourceLoc diagnosticLoc,
                              Diag<ArgTypes...> ID,
                              typename detail::PassArgument<ArgTypes>::type... Args) {
    return InterfaceSubContextDelegateImpl::diagnose(interfacePath, diagnosticLoc, SM, Diags, ID, std::move(Args)...);
  }
  void
  inheritOptionsForBuildingInterface(FrontendOptions::ActionType requestedAction,
                                     const SearchPathOptions &SearchPathOpts,
                                     const LangOptions &LangOpts,
                                     const ClangImporterOptions &clangImporterOpts,
                                     const CASOptions &casOpts,
                                     const SILOptions &silOpts,
                                     bool suppressNotes, bool suppressRemarks,
                                     PrintDiagnosticNamesMode diagnosticNamesMode);
  bool extractSwiftInterfaceVersionAndArgs(CompilerInvocation &subInvocation,
                                           DiagnosticEngine &subInstanceDiags,
                                           SwiftInterfaceInfo &interfaceInfo,
                                           StringRef interfacePath,
                                           SourceLoc diagnosticLoc);

public:
  InterfaceSubContextDelegateImpl(
      SourceManager &SM, DiagnosticEngine *Diags,
      const SearchPathOptions &searchPathOpts, const LangOptions &langOpts,
      const ClangImporterOptions &clangImporterOpts, const CASOptions &casOpts,
      const SILOptions &silOpts,
      ModuleInterfaceLoaderOptions LoaderOpts, bool buildModuleCacheDirIfAbsent,
      StringRef moduleCachePath, StringRef prebuiltCachePath,
      StringRef backupModuleInterfaceDir,
      ArrayRef<std::pair<std::string, std::string>> replayPrefixMap,
      bool serializeDependencyHashes,
      bool trackSystemDependencies,
      std::shared_ptr<llvm::cas::ObjectStore> CAS = nullptr,
      std::shared_ptr<llvm::cas::ActionCache> ActionCache = nullptr);

  template<typename ...ArgTypes>
  static InFlightDiagnostic diagnose(StringRef interfacePath,
                                     SourceLoc diagnosticLoc,
                                     SourceManager &SM,
                                     DiagnosticEngine *Diags,
                                     Diag<ArgTypes...> ID,
                                     typename detail::PassArgument<ArgTypes>::type... Args) {
    SourceLoc loc = diagnosticLoc;
    if (diagnosticLoc.isInvalid()) {
      // Diagnose this inside the interface file, if possible.
      loc = SM.getLocFromExternalSource(interfacePath, 1, 1);
    }
    return Diags->diagnose(loc, ID, std::move(Args)...);
  }

  std::error_code runInSubContext(StringRef moduleName,
                                  StringRef interfacePath,
                                  StringRef sdkPath,
                                  std::optional<StringRef> sysroot,
                                  StringRef outputPath,
                                  SourceLoc diagLoc,
    llvm::function_ref<std::error_code(ASTContext&, ModuleDecl*,
                                       ArrayRef<StringRef>,
                                       StringRef, StringRef)> action) override;
  std::error_code runInSubCompilerInstance(StringRef moduleName,
                                           StringRef interfacePath,
                                           StringRef sdkPath,
                                           std::optional<StringRef> sysroot,
                                           StringRef outputPath,
                                           SourceLoc diagLoc,
                                           bool silenceErrors,
    llvm::function_ref<std::error_code(SubCompilerInstanceInfo&)> action) override;

  ~InterfaceSubContextDelegateImpl() = default;

  /// resolvedOutputPath includes a hash of relevant key data.
  void getCachedOutputPath(
      SwiftInterfaceModuleOutputPathResolution::ResultTy &resolvedOutputPath,
      StringRef moduleName, StringRef interfacePath, StringRef sdkPath);
};

} // namespace swift

#endif
