//===--- ModuleDependencyScanner.cpp - Compute module dependencies --------===//
//
// This source file is part of the Swift.org open source project
//
// Copyright (c) 2014 - 2017 Apple Inc. and the Swift project authors
// Licensed under Apache License v2.0 with Runtime Library Exception
//
// See https://swift.org/LICENSE.txt for license information
// See https://swift.org/CONTRIBUTORS.txt for the list of Swift project authors
//
//===----------------------------------------------------------------------===//

#include "swift/DependencyScan/ModuleDependencyScanner.h"
#include "swift/AST/ASTContext.h"
#include "swift/AST/DiagnosticEngine.h"
#include "swift/AST/DiagnosticSuppression.h"
#include "swift/AST/DiagnosticsCommon.h"
#include "swift/AST/DiagnosticsSema.h"
#include "swift/AST/ModuleDependencies.h"
#include "swift/AST/ModuleLoader.h"
#include "swift/AST/PluginLoader.h"
#include "swift/AST/SourceFile.h"
#include "swift/Basic/FileTypes.h"
#include "swift/Basic/PrettyStackTrace.h"
#include "swift/Basic/Statistic.h"
#include "swift/ClangImporter/ClangImporter.h"
#include "swift/Frontend/ModuleInterfaceLoader.h"
#include "swift/Serialization/ScanningLoaders.h"
#include "swift/Serialization/SerializedModuleLoader.h"
#include "swift/Subsystems.h"
#include "clang/Basic/DiagnosticOptions.h"
#include "clang/CAS/IncludeTree.h"
#include "clang/DependencyScanning/DependencyScanningUtils.h"
#include "clang/DependencyScanning/DependencyScanningWorker.h"
#include "clang/Frontend/CompilerInstance.h"
#include "clang/Frontend/TextDiagnosticPrinter.h"
#include "clang/Lex/HeaderSearchOptions.h"
#include "llvm/ADT/IntrusiveRefCntPtr.h"
#include "llvm/ADT/SetVector.h"
#include "llvm/CAS/CASProvidingFileSystem.h"
#include "llvm/Support/Error.h"
#include "llvm/Support/MemoryBuffer.h"
#include "llvm/Support/MemoryBufferRef.h"
#include "llvm/Support/Path.h"
#include "llvm/Support/Threading.h"
#include "llvm/Support/VersionTuple.h"
#include "llvm/Support/VirtualFileSystem.h"
#include "llvm/Support/VirtualOutputBackends.h"
#include "llvm/Support/raw_ostream.h"
#include <algorithm>
#include <optional>

using namespace swift;

static void findPath_dfs(ModuleDependencyID X, ModuleDependencyID Y,
                         ModuleDependencyIDSet &visited,
                         std::vector<ModuleDependencyID> &stack,
                         std::vector<ModuleDependencyID> &result,
                         const ModuleDependenciesCache &cache) {
  stack.push_back(X);
  if (X == Y) {
    copy(stack.begin(), stack.end(), std::back_inserter(result));
    return;
  }
  visited.insert(X);
  auto optionalNode = cache.findDependency(X);
  auto node = optionalNode.value();
  assert(optionalNode.has_value() && "Expected cache value for dependency.");
  for (const auto &dep : node->getModuleImports()) {
    std::optional<ModuleDependencyKind> lookupKind = std::nullopt;
    // Underlying Clang module needs an explicit lookup to avoid confusing it
    // with the parent Swift module.
    if ((dep.importIdentifier == X.ModuleName && node->isSwiftModule()) ||
        node->isClangModule())
      lookupKind = ModuleDependencyKind::Clang;

    auto optionalDepNode =
        cache.findDependency(dep.importIdentifier, lookupKind);
    if (!optionalDepNode.has_value())
      continue;
    auto depNode = optionalDepNode.value();
    auto depID = ModuleDependencyID{dep.importIdentifier, depNode->getKind()};
    if (!visited.count(depID)) {
      findPath_dfs(depID, Y, visited, stack, result, cache);
    }
  }
  stack.pop_back();
}

static std::vector<ModuleDependencyID>
findPathToDependency(ModuleDependencyID dependency,
                     const ModuleDependenciesCache &cache) {
  auto mainModuleDep = cache.findDependency(cache.getMainModuleName(),
                                            ModuleDependencyKind::SwiftSource);
  if (!mainModuleDep.has_value())
    return {};
  auto mainModuleID = ModuleDependencyID{cache.getMainModuleName().str(),
                                         ModuleDependencyKind::SwiftSource};
  auto visited = ModuleDependencyIDSet();
  auto stack = std::vector<ModuleDependencyID>();
  auto dependencyPath = std::vector<ModuleDependencyID>();
  findPath_dfs(mainModuleID, dependency, visited, stack, dependencyPath, cache);
  return dependencyPath;
}

static bool isSwiftDependencyKind(ModuleDependencyKind Kind) {
  return Kind == ModuleDependencyKind::SwiftInterface ||
         Kind == ModuleDependencyKind::SwiftSource ||
         Kind == ModuleDependencyKind::SwiftBinary;
}

// The Swift compiler does not have a concept of a working directory.
// It is instead handled by the Swift driver by resolving relative paths
// according to the driver's notion of a working directory. On the other hand,
// Clang does have a concept working directory which may be specified on a
// Clang invocation with '-working-directory'. If so, it is crucial that we
// use this directory as an argument to the Clang scanner invocation below.
static std::string
computeClangWorkingDirectory(const std::vector<std::string> &commandLineArgs,
                             const ASTContext &ctx) {
  auto currentWorkingDirectory = [&ctx]() -> std::string {
    if (auto cwd =
            ctx.SourceMgr.getFileSystem()->getCurrentWorkingDirectory())
      return *cwd;
    ctx.Diags.diagnose(SourceLoc(), diag::clang_dependency_scan_error,
                       "Could not determine current working directory");
    return std::string();
  };

  std::string workingDir;
  auto clangWorkingDirPos = std::find(
      commandLineArgs.rbegin(), commandLineArgs.rend(), "-working-directory");
  if (clangWorkingDirPos == commandLineArgs.rend())
    workingDir = currentWorkingDirectory();
  else {
    if (clangWorkingDirPos - 1 == commandLineArgs.rend()) {
      ctx.Diags.diagnose(SourceLoc(), diag::clang_dependency_scan_error,
                         "Missing '-working-directory' argument");
      workingDir = currentWorkingDirectory();
    } else
      workingDir = *(clangWorkingDirPos - 1);
  }
  return workingDir;
}

std::string ModuleDependencyScanner::clangModuleOutputPathLookup(
    const clang::dependencies::ModuleDeps &clangDeps,
    clang::dependencies::ModuleOutputKind moduleOutputKind) const {
  llvm::SmallString<128> outputPath(ModuleOutputPath);
  if (clangDeps.IsInStableDirectories)
    outputPath = SDKModuleOutputPath;

  auto runtimeResourcePath = ScanASTContext.SearchPathOpts.RuntimeResourcePath;

  // FIXME: This is a hack to treat Clang modules defined in the compiler's
  // own resource directory as stable, when they are not reported as such
  // by the Clang scanner.
  if (!runtimeResourcePath.empty() &&
      hasPrefix(llvm::sys::path::begin(clangDeps.ClangModuleMapFile),
                llvm::sys::path::end(clangDeps.ClangModuleMapFile),
                llvm::sys::path::begin(runtimeResourcePath),
                llvm::sys::path::end(runtimeResourcePath)))
    outputPath = SDKModuleOutputPath;

  llvm::sys::path::append(outputPath, clangDeps.ID.ModuleName + "-" +
                                          clangDeps.ID.ContextHash);
  switch (moduleOutputKind) {
  case clang::dependencies::ModuleOutputKind::ModuleFile:
    llvm::sys::path::replace_extension(
        outputPath, getExtension(swift::file_types::TY_ClangModuleFile));
    break;
  case clang::dependencies::ModuleOutputKind::DependencyFile:
    llvm::sys::path::replace_extension(
        outputPath, getExtension(swift::file_types::TY_Dependencies));
    break;
  case clang::dependencies::ModuleOutputKind::DependencyTargets:
    return clangDeps.ID.ModuleName + "-" + clangDeps.ID.ContextHash;
  case clang::dependencies::ModuleOutputKind::
      DiagnosticSerializationFile:
    llvm::sys::path::replace_extension(
        outputPath, getExtension(swift::file_types::TY_SerializedDiagnostics));
    break;
  }
  return outputPath.str().str();
}

/// The clang system VFS overlay created by ClangImporter (see
/// ClangImporter::getClangSystemOverlayFile) is a virtual in-memory file that
/// does not exist on disk, so exclude it from any list of paths that is
/// expected to name only files that build systems can track or validate:
/// the Clang dependency scanner reports every -ivfsoverlay file as a file
/// dependency, and the -vfsoverlay options forwarded to the swift frontend
/// are similarly filtered to drop entries that clang cannot re-read.
static void filterClangSystemVFSOverlay(std::vector<std::string> &files,
                                         const SearchPathOptions &Opts) {
  std::string overlay = ClangImporter::getClangSystemOverlayFile(Opts);
  llvm::erase(files, overlay);
}

static std::vector<std::string> inputSpecificClangScannerCommand(
    const std::vector<std::string> &baseCommandLineArgs,
    std::optional<StringRef> sourceFileName) {
  std::vector<std::string> result(baseCommandLineArgs.begin(),
                                  baseCommandLineArgs.end());
  auto sourceFilePos =
      std::find(result.begin(), result.end(), "<swift-imported-modules>");
  assert(sourceFilePos != result.end());
  if (sourceFileName.has_value())
    *sourceFilePos = sourceFileName->str();
  else
    result.erase(sourceFilePos);
  return result;
}

namespace {
/// Aggregates the results of a stream of by-name Clang module queries into
/// result containers shared by all workers.
///
/// Clang reports a query's results before the query can still fail, so they
/// are buffered in queryModuleDeps and queryVisibleModules, and folded into
/// discoveredDependencyInfos and visibleModules only once finishQuery reports
/// success.
///
/// Each drainClangModuleQueries call creates its own consumer, so the buffers
/// need no synchronization. The shared containers are updated under
/// resultAccessLock.
class AggregatingDependencyConsumer
    : public clang::dependencies::DependencyConsumer {
  const llvm::DenseSet<clang::dependencies::ModuleID> &alreadySeen;
  llvm::StringMap<clang::dependencies::ModuleDeps> &discoveredDependencyInfos;
  llvm::StringMap<std::vector<std::string>> &visibleModules;
  std::mutex &resultAccessLock;
  std::function<void(StringRef, bool)> onFinishQuery;

  // Results of the current query.
  std::vector<clang::dependencies::ModuleDeps> queryModuleDeps;
  std::vector<std::string> queryVisibleModules;

public:
  AggregatingDependencyConsumer(
      const llvm::DenseSet<clang::dependencies::ModuleID> &alreadySeen,
      llvm::StringMap<clang::dependencies::ModuleDeps>
          &discoveredDependencyInfos,
      llvm::StringMap<std::vector<std::string>> &visibleModules,
      std::mutex &resultAccessLock,
      std::function<void(StringRef, bool)> onFinishQuery)
      : alreadySeen(alreadySeen),
        discoveredDependencyInfos(discoveredDependencyInfos),
        visibleModules(visibleModules), resultAccessLock(resultAccessLock),
        onFinishQuery(std::move(onFinishQuery)) {}

  // A clang module lookup only needs to record the module graph and the visible
  // modules.
  void
  handleDependencyOutputOpts(const clang::DependencyOutputOptions &) override {}
  void handleFileDependency(StringRef) override {}
  void handlePrebuiltModuleDependency(
      clang::dependencies::PrebuiltModuleDep) override {}
  void handleDirectModuleDependency(clang::dependencies::ModuleID) override {}
  void handleContextHash(std::string) override {}

  void handleModuleDependency(clang::dependencies::ModuleDeps deps) override {
    if (!alreadySeen.contains(deps.ID))
      queryModuleDeps.push_back(std::move(deps));
  }
  void handleVisibleModule(std::string moduleName) override {
    queryVisibleModules.push_back(std::move(moduleName));
  }

  void finishQuery(StringRef moduleName, bool success) override {
    if (success) {
      std::lock_guard<std::mutex> guard(resultAccessLock);
      for (auto &deps : queryModuleDeps) {
        // Copy the name out before moving from deps.
        std::string depName = deps.ID.ModuleName;
        discoveredDependencyInfos.try_emplace(depName, std::move(deps));
      }
      visibleModules.insert_or_assign(moduleName,
                                      std::move(queryVisibleModules));
    }
    queryModuleDeps.clear();
    queryVisibleModules.clear();
    onFinishQuery(moduleName, success);
  }
};

/// A fixed list of module names that workers take from concurrently. Each
/// name is handed out exactly once.
class ConcurrentModuleNameQueue {
  std::vector<std::string> names;
  std::atomic<size_t> next{0};

public:
  explicit ConcurrentModuleNameQueue(std::vector<std::string> names)
      : names(std::move(names)) {}

  size_t size() const { return names.size(); }

  std::optional<std::string> pop() {
    size_t index = next.fetch_add(1);
    if (index >= names.size())
      return std::nullopt;
    // Nobody else reads names[index] once it has been handed out.
    return std::move(names[index]);
  }
};

/// Captures the Clang scanner's diagnostics as text, and reports the text of
/// each failed by-name query through Swift's diagnostic engine.
///
/// FIXME: Consider reporting each Clang diagnostic directly through the
/// worker's DiagnosticEngine instead of capturing them as text.
class ClangScanDiagnosticCapture {
  DiagnosticEngine &diags;
  std::string buffer;
  llvm::raw_string_ostream bufferOS{buffer};
  std::unique_ptr<clang::DiagnosticOptions> diagOpts;
  clang::TextDiagnosticPrinter printer;

public:
  ClangScanDiagnosticCapture(DiagnosticEngine &diags,
                             ArrayRef<std::string> commandLine)
      : diags(diags),
        diagOpts(clang::dependencies::createScanningDiagOptions(commandLine)),
        printer(bufferOS, *diagOpts) {}

  clang::DiagnosticConsumer &getConsumer() { return printer; }

  /// Report the diagnostics of a query if it failed, then clear them.
  void finishQuery(StringRef moduleName, bool success) {
    // Empty messages are cached clang loadModule failures whose diagnostic
    // was already reported on the first lookup.
    if (!success && !buffer.empty() &&
        buffer.find("fatal error: module '" + moduleName.str() +
                    "' not found") == std::string::npos)
      diags.diagnose(SourceLoc(), diag::clang_dependency_scan_error, buffer);
    buffer.clear();
  }

  /// Report the diagnostics left after a failed scan. They come from setting up
  /// the compiler instance, before any query ran, so no module name is
  /// associated with them.
  void finishScan(bool success) {
    if (!success && !buffer.empty())
      diags.diagnose(SourceLoc(), diag::clang_dependency_scan_error, buffer);
  }
};
} // namespace

ModuleDependencyScanningWorker::ModuleDependencyScanningWorker(
    SwiftDependencyScanningService &globalScanningService,
    const CompilerInvocation &ScanCompilerInvocation,
    const SILOptions &SILOptions, ASTContext &ScanASTContext,
    swift::DependencyTracker &DependencyTracker,
    std::shared_ptr<llvm::cas::ObjectStore> CAS,
    std::shared_ptr<llvm::cas::ActionCache> ActionCache,
    DependencyScannerDiagnosticReporter &DiagnosticReporter,
    llvm::PrefixMapper *Mapper)
    : workerCompilerInvocation(
          std::make_unique<CompilerInvocation>(ScanCompilerInvocation)),
      workerSourceMgr(ScanASTContext.SourceMgr.getFileSystem()), CAS(CAS),
      ActionCache(ActionCache), diagnosticReporter(DiagnosticReporter) {
  assert(globalScanningService.ClangScanningService->getCAS() == CAS &&
         "Need to be the same CAS instance");
  assert(globalScanningService.ClangScanningService->getActionCache() ==
             ActionCache &&
         "Need to be the same ActionCache instance");

  // Instantiate a worker-specific diagnostic engine and copy over
  // the scanner's diagnostic consumers (expected to be thread-safe).
  workerDiagnosticEngine = std::make_unique<DiagnosticEngine>(workerSourceMgr);
  for (auto &scannerDiagConsumer :
       DiagnosticReporter.Diagnostics.getConsumers())
    workerDiagnosticEngine->addConsumer(*scannerDiagConsumer);

  workerASTContext = std::unique_ptr<ASTContext>(
      ASTContext::get(workerCompilerInvocation->getLangOptions(),
                      workerCompilerInvocation->getTypeCheckerOptions(),
                      workerCompilerInvocation->getSILOptions(),
                      workerCompilerInvocation->getSearchPathOptions(),
                      workerCompilerInvocation->getClangImporterOptions(),
                      workerCompilerInvocation->getSymbolGraphOptions(),
                      workerCompilerInvocation->getCASOptions(),
                      workerCompilerInvocation->getSerializationOptions(),
                      workerSourceMgr, *workerDiagnosticEngine));

  scanningASTDelegate = std::make_unique<InterfaceSubContextDelegateImpl>(
      workerASTContext->SourceMgr, workerDiagnosticEngine.get(),
      workerASTContext->SearchPathOpts, workerASTContext->LangOpts,
      workerASTContext->ClangImporterOpts, workerASTContext->CASOpts,
      workerASTContext->SILOpts,
      workerCompilerInvocation->getFrontendOptions(),
      /* buildModuleCacheDirIfAbsent */ false,
      getModuleCachePathFromClang(
          ScanASTContext.getClangModuleLoader()->getClangInstance()),
      workerCompilerInvocation->getFrontendOptions()
          .PrebuiltModuleCachePath,
      workerCompilerInvocation->getFrontendOptions()
          .BackupModuleInterfaceDir,
      workerCompilerInvocation->getFrontendOptions().CacheReplayPrefixMap,
      workerCompilerInvocation->getFrontendOptions()
          .SerializeModuleInterfaceDependencyHashes,
      workerCompilerInvocation->getFrontendOptions()
          .shouldTrackSystemDependencies(),
      CAS, ActionCache
      );

  auto loader = std::make_unique<PluginLoader>(
      *workerASTContext, /*DepTracker=*/nullptr,
      workerCompilerInvocation->getFrontendOptions().CacheReplayPrefixMap,
      workerCompilerInvocation->getFrontendOptions().DisableSandbox);
  workerASTContext->setPluginLoader(std::move(loader));

  // Set up the required command-line arguments and working directory
  // configuration required for clang dependency scanner queries
  auto scanClangImporter =
      static_cast<ClangImporter *>(ScanASTContext.getClangModuleLoader());
  clangScanningBaseCommandLineArgs =
      scanClangImporter->getClangDepScanningInvocationArguments(ScanASTContext);
  clangScanningModuleCommandLineArgs = inputSpecificClangScannerCommand(
      clangScanningBaseCommandLineArgs, std::nullopt);
  clangScanningWorkingDirectoryPath = computeClangWorkingDirectory(
      clangScanningBaseCommandLineArgs, ScanASTContext);

  // Handle clang arguments. For caching build, all arguments are passed
  // with `-direct-clang-cc1-module-build`.
  if (ScanASTContext.ClangImporterOpts.ClangImporterDirectCC1Scan) {
    swiftModuleClangCC1CommandLineArgs.push_back(
        "-direct-clang-cc1-module-build");
    for (auto &Arg : scanClangImporter->getSwiftExplicitModuleDirectCC1Args()) {
      swiftModuleClangCC1CommandLineArgs.push_back("-Xcc");
      swiftModuleClangCC1CommandLineArgs.push_back(Arg);
    }
  } else {
    swiftModuleClangCC1CommandLineArgs.push_back("-Xcc");
    swiftModuleClangCC1CommandLineArgs.push_back("-fno-implicit-modules");
    swiftModuleClangCC1CommandLineArgs.push_back("-Xcc");
    swiftModuleClangCC1CommandLineArgs.push_back("-fno-implicit-module-maps");
  }

  // Set up the Swift module loader for Swift queries.
  swiftModuleScannerLoader = std::make_unique<SwiftModuleScanner>(
      *workerASTContext,
      workerCompilerInvocation->getSearchPathOptions().ModuleLoadMode,
      *scanningASTDelegate, swiftModuleClangCC1CommandLineArgs,
      workerCompilerInvocation->getSearchPathOptions().ExplicitSwiftModuleInputs);

  // The VFS that is specific to the invocation. It will be overlayed over the
  // global scan service VFS.
  auto LocalClangScanVFS =
      [&]() -> llvm::IntrusiveRefCntPtr<llvm::vfs::FileSystem> {
    CASOptions &CASOpts = workerCompilerInvocation->getCASOptions();
    if (!CAS || CASOpts.DepscanCASFileSystemRootID.empty())
      return nullptr;

    auto reportError = [&](llvm::Error &&E)
        -> llvm::IntrusiveRefCntPtr<llvm::vfs::FileSystem> {
      workerDiagnosticEngine->diagnose(SourceLoc(),
                                       diag::clang_dependency_scan_error,
                                       llvm::toString(std::move(E)));
      return nullptr;
    };
    auto ID = CAS->parseID(CASOpts.DepscanCASFileSystemRootID);
    if (!ID)
      return reportError(ID.takeError());
    auto CASFS = llvm::cas::createCASFileSystem(CAS, *ID);
    if (!CASFS)
      return reportError(CASFS.takeError());
    return std::move(*CASFS);
  }();

  clangScanningTool = std::make_unique<clang::tooling::DependencyScanningTool>(
      *globalScanningService.ClangScanningService, LocalClangScanVFS);
}

SwiftModuleScannerQueryResult
ModuleDependencyScanningWorker::scanFilesystemForSwiftModuleDependency(
    Identifier moduleName, bool isTestableImport) {
  diagnosticReporter.registerSwiftModuleQuery();
  return swiftModuleScannerLoader->lookupSwiftModule(moduleName,
                                                     isTestableImport);
}

bool ModuleDependencyScanningWorker::checkClangCompilerInstanceSetup(
    LookupModuleOutputCallback lookupModuleCallback) {
  ClangScanDiagnosticCapture diagCapture(*workerDiagnosticEngine,
                                         clangScanningModuleCommandLineArgs);
  auto controller =
      clangScanningTool->createActionController(lookupModuleCallback);

  // No query runs, so the consumer receives nothing. It keeps a reference to
  // the set of already-seen modules, so the set must outlive it.
  llvm::DenseSet<clang::dependencies::ModuleID> noSeenModules;
  clang::dependencies::FullDependencyConsumer depConsumer(noSeenModules);

  // With no names, getByNameDependencies sets up the compiler instance and
  // returns without running a query.
  auto noModuleNames = []() -> std::optional<std::string> {
    return std::nullopt;
  };

  bool success = clangScanningTool->getByNameDependencies(
      clangScanningWorkingDirectoryPath, clangScanningModuleCommandLineArgs,
      diagCapture.getConsumer(), *controller, noModuleNames, depConsumer);
  diagCapture.finishScan(success);
  return success;
}

bool ModuleDependencyScanningWorker::drainClangModuleQueries(
    GetNextNameCallback getNextModuleName,
    LookupModuleOutputCallback lookupModuleCallback,
    const llvm::DenseSet<clang::dependencies::ModuleID> &alreadySeenModules,
    llvm::StringMap<clang::dependencies::ModuleDeps> &discoveredDependencyInfos,
    llvm::StringMap<std::vector<std::string>> &visibleModules,
    std::mutex &resultAccessLock) {
  ClangScanDiagnosticCapture diagCapture(*workerDiagnosticEngine,
                                         clangScanningModuleCommandLineArgs);

  auto controller =
      clangScanningTool->createActionController(lookupModuleCallback);

  AggregatingDependencyConsumer depConsumer(
      alreadySeenModules, discoveredDependencyInfos, visibleModules,
      resultAccessLock, [&](StringRef moduleName, bool success) {
        diagCapture.finishQuery(moduleName, success);
      });

  // The by-name API is a drain: it pulls names from the callback
  // getNextModuleName until the names are exhausted, reusing one Clang
  // compiler instance for all of them.
  bool success = clangScanningTool->getByNameDependencies(
      clangScanningWorkingDirectoryPath, clangScanningModuleCommandLineArgs,
      diagCapture.getConsumer(), *controller, getNextModuleName, depConsumer);

  // The compiler instance setup should be checked already. This check catches
  // the rare situation where the setup succeeded when the scanner was created
  // but fails later.
  diagCapture.finishScan(success);
  return success;
}

std::optional<clang::dependencies::TranslationUnitDeps>
ModuleDependencyScanningWorker::scanFilesystemForClangModuleDependency(
    Identifier moduleName, LookupModuleOutputCallback lookupModuleOutput,
    const llvm::DenseSet<clang::dependencies::ModuleID> &alreadySeenModules) {
  diagnosticReporter.registerNamedClangModuleQuery();

  ClangScanDiagnosticCapture diagCapture(*workerDiagnosticEngine,
                                         clangScanningModuleCommandLineArgs);
  auto controller =
      clangScanningTool->createActionController(lookupModuleOutput);

  clang::dependencies::FullDependencyConsumer depConsumer(alreadySeenModules);

  // Hand the clang scanner one name in contrast to sending a stream of names
  // to the clang scanner. Sending the scanner a single name has the effect of
  // asking clang to create a new compiler instance for each name it queries.
  bool delivered = false;
  auto getNextName = [&]() -> std::optional<std::string> {
    if (delivered)
      return std::nullopt;
    delivered = true;
    return moduleName.str().str();
  };

  bool success = clangScanningTool->getByNameDependencies(
      clangScanningWorkingDirectoryPath, clangScanningModuleCommandLineArgs,
      diagCapture.getConsumer(), *controller, getNextName, depConsumer);
  diagCapture.finishQuery(moduleName.str(), success);
  if (!success)
    return std::nullopt;

  return depConsumer.takeTranslationUnitDeps();
}

std::optional<clang::dependencies::TranslationUnitDeps>
ModuleDependencyScanningWorker::scanHeaderDependenciesOfSwiftModule(
    ModuleDependencyID moduleID,
    std::optional<StringRef> headerPath,
    std::optional<llvm::MemoryBufferRef> sourceBuffer,
    LookupModuleOutputCallback lookupModuleOutput,
    const llvm::DenseSet<clang::dependencies::ModuleID>
       &alreadySeenModules) {
  // Capture any diagnostics the Clang scanner emits into a string so that we
  // can surface them through the Swift diagnostic engine on failure. Unlike the
  // by-name scan, the translation-unit scan reports errors via a diagnostic
  // consumer rather than returning them as an llvm::Error.
  std::string errorStr;
  llvm::raw_string_ostream errorOS(errorStr);
  clang::DiagnosticOptions diagOpts;
  clang::TextDiagnosticPrinter diagConsumer(errorOS, diagOpts);

  // Scan the specified textual header file and collect its dependencies
  auto clangModuleDependencies =
      clangScanningTool->getTranslationUnitDependencies(
          inputSpecificClangScannerCommand(clangScanningBaseCommandLineArgs,
                                           headerPath),
          clangScanningWorkingDirectoryPath, diagConsumer, alreadySeenModules,
          lookupModuleOutput, sourceBuffer);

  // - If a generated header is provided, scan the generated header.
  // - Textual module dependencies require us to process their bridging header.
  // - Binary module dependnecies may have arbitrary header inputs.
  if (!clangModuleDependencies) {
    workerDiagnosticEngine->diagnose(
        SourceLoc(), diag::clang_header_dependency_scan_error, errorOS.str());
    return std::nullopt;
  }

  return *clangModuleDependencies;
}

llvm::StringMap<std::string>
ModuleDependencyScanningWorker::findClangModuleMapFiles(
    ArrayRef<StringRef> moduleNames) {
  auto controller = clangScanningTool->createActionController(
      clang::dependencies::CallbackActionController::
          lookupUnreachableModuleOutput);
  // Ignore diagnostics here as Clang setup errors were already reported when
  // the scanner that owns this worker was created.
  clang::IgnoringDiagConsumer diagConsumer;
  auto moduleMapFiles = clangScanningTool->getModuleMapsForModules(
      clangScanningWorkingDirectoryPath, clangScanningModuleCommandLineArgs,
      diagConsumer, *controller, moduleNames);
  if (!moduleMapFiles)
    return {};
  return std::move(*moduleMapFiles);
}

template <bool CountLookup, typename Function, typename... Args>
auto ModuleDependencyScanner::withDependencyScanningWorker(Function &&F,
                                                           Args &&...ArgList) {
  // It is not always the case that we need to increment NumLookups,
  // because it is not necessarily true that a single withDependencyScanningWorker
  // call maps to a single lookup.
  if constexpr (CountLookup)
    NumLookups++;
  auto getWorker = [this]() -> std::unique_ptr<ModuleDependencyScanningWorker> {
    std::lock_guard<std::mutex> guard(WorkersLock);
    // If we have run out of workers, something has gone wrong as we must never
    // have the number of workers exceeding the size of the thread pool
    // requesting them.
    if (Workers.empty())
      swift_unreachable("Out of Swift dependency scanning workers.");

    // Otherwise, return from the back.
    auto result = std::move(Workers.back());
    Workers.pop_back();
    return result;
  };

  auto releaseWorker =
      [this](std::unique_ptr<ModuleDependencyScanningWorker> &&worker) {
        std::lock_guard<std::mutex> guard(WorkersLock);
        Workers.emplace_front(std::move(worker));
      };

  std::unique_ptr<ModuleDependencyScanningWorker> worker = getWorker();
  auto Task = std::bind(std::forward<Function>(F), worker.get(),
                        std::forward<Args>(ArgList)...);
  auto result = Task();
  releaseWorker(std::move(worker));
  return result;
}

llvm::StringMap<std::string> ModuleDependencyScanner::findClangModuleMapFiles(
    ArrayRef<StringRef> moduleNames) {
  // Count each name as one lookup.
  NumLookups += moduleNames.size();
  return withDependencyScanningWorker</*CountLookup=*/false>(
      [&](ModuleDependencyScanningWorker *ScanningWorker) {
        return ScanningWorker->findClangModuleMapFiles(moduleNames);
      });
}

llvm::Error ModuleDependencyScanningWorker::createCacheKeyForEmbeddedHeader(
    std::string embeddedHeaderIncludeTree,
    std::string chainedHeaderIncludeTree) {
  assert(CAS && ActionCache && "CAS is not available");
  auto chained = CAS->parseID(chainedHeaderIncludeTree);
  if (!chained)
    return chained.takeError();
  auto chainedRef = CAS->getReference(*chained);
  if (!chainedRef)
    return llvm::createStringError("Chained IncludeTree missing");
  auto embedded = CAS->parseID(embeddedHeaderIncludeTree);
  if (!embedded)
    return embedded.takeError();
  auto key =
      ClangImporter::createEmbeddedBridgingHeaderCacheKey(*CAS, *chainedRef);
  if (!key)
    return key.takeError();

  return ActionCache->put(CAS->getID(*key), *embedded);
}

Identifier
ModuleDependencyScanner::getModuleImportIdentifier(StringRef moduleName) {
  return ScanASTContext.getIdentifier(moduleName);
}

SwiftDependencyTracker::SwiftDependencyTracker(
    std::shared_ptr<llvm::cas::ObjectStore> CAS, llvm::PrefixMapper *Mapper,
    const CompilerInvocation &CI, ArrayRef<std::string> ExtraFiles)
    : CAS(CAS), Mapper(Mapper) {
  auto &SearchPathOpts = CI.getSearchPathOptions();

  FS = llvm::cas::createCASProvidingFileSystem(
      CAS, llvm::vfs::createPhysicalFileSystem());

  auto addCommonFile = [&](StringRef path) {
    auto file = FS->openFileForRead(path);
    if (!file)
      return;
    auto status = (*file)->status();
    if (!status)
      return;

    auto casFile = dyn_cast<llvm::cas::CASBackedFile>(*file);
    if (!casFile)
      return;

    auto fileRef = casFile->getObjectRefForContent();
    std::string realPath = Mapper ? Mapper->mapToString(path) : path.str();
    CommonFiles.try_emplace(realPath, fileRef, (size_t)status->getSize());
  };

  // Add SDKSetting file.
  SmallString<256> SDKSettingPath;
  llvm::sys::path::append(SDKSettingPath, SearchPathOpts.getSDKPath(),
                          "SDKSettings.json");
  addCommonFile(SDKSettingPath);

  // Add SDK version file.
  SmallString<256> SDKVersionPath;
  llvm::sys::path::append(SDKVersionPath, SearchPathOpts.getSDKPath(), "System",
                          "Library", "CoreServices");
  llvm::sys::path::append(SDKVersionPath, "SystemVersion.plist");
  addCommonFile(SDKVersionPath);

  // Add VFSOverlay file.
  for (auto &Overlay: SearchPathOpts.VFSOverlayFiles)
    addCommonFile(Overlay);

  // Add blocklist file.
  for (auto &File: CI.getFrontendOptions().BlocklistConfigFilePaths)
    addCommonFile(File);

  // Add extra files that are needed at replay time but are not otherwise
  // named in the Swift invocation (e.g. sanitizer ignorelists auto-injected
  // by the Clang driver).
  for (auto &File : ExtraFiles)
    addCommonFile(File);

  // Add access notes.
  StringRef AccessNotePath = CI.getLangOptions().AccessNotesPath;
  if (!AccessNotePath.empty())
    addCommonFile(AccessNotePath);

  // Add localized diagnostic messages.
  std::string LocalizationPath = CI.getLocalizationPath(*FS);
  if (!LocalizationPath.empty()) {
    SmallString<256> LocalizationFile(LocalizationPath);
    llvm::sys::path::append(LocalizationFile,
                            CI.getDiagnosticOptions().LocalizationCode);
    for (StringRef Ext : {".db", ".strings"}) {
      llvm::sys::path::replace_extension(LocalizationFile, Ext);
      addCommonFile(LocalizationFile);
    }
  }
}

void SwiftDependencyTracker::startTracking(bool includeCommonDeps) {
  TrackedFiles.clear();
  if (includeCommonDeps) {
    for (auto &entry : CommonFiles)
      TrackedFiles.emplace(entry.first(), entry.second);
  }
}

bool SwiftDependencyTracker::trackFile(const Twine &path) {
  auto file = FS->openFileForRead(path);
  if (!file)
    return false;
  auto status = (*file)->status();
  if (!status)
    return false;
  auto CASFile = dyn_cast<llvm::cas::CASBackedFile>(*file);
  if (!CASFile)
    return false;
  auto fileRef = CASFile->getObjectRefForContent();
  std::string realPath =
      Mapper ? Mapper->mapToString(path.str()) : path.str();
  TrackedFiles.try_emplace(realPath, fileRef, (size_t)status->getSize());
  return true;
}

llvm::Expected<llvm::cas::ObjectProxy>
SwiftDependencyTracker::createTreeFromDependencies() {
  llvm::SmallVector<clang::cas::IncludeTree::FileList::FileEntry> Files;
  for (auto &file : TrackedFiles) {
    auto includeTreeFile = clang::cas::IncludeTree::File::create(
        *CAS, file.first, file.second.FileRef);
    if (!includeTreeFile) {
      return llvm::createStringError("CASFS createTree failed for " +
                                     file.first + ": " +
                                     toString(includeTreeFile.takeError()));
    }
    Files.push_back(
        {includeTreeFile->getRef(),
         (clang::cas::IncludeTree::FileList::FileSizeTy)file.second.Size});
  }

  auto includeTreeList =
      clang::cas::IncludeTree::FileList::create(*CAS, Files, {});
  if (!includeTreeList)
    return llvm::createStringError("casfs include-tree filelist error: " +
                                   toString(includeTreeList.takeError()));

  return *includeTreeList;
}

llvm::ErrorOr<std::unique_ptr<ModuleDependencyScanner>>
ModuleDependencyScanner::create(SwiftDependencyScanningService &service,
                                CompilerInstance *instance,
                                ModuleDependenciesCache &cache) {
  // The workers created below build their file systems from the Clang scanning
  // service, so it must exist by now.
  assert(service.hasClangScanningService() &&
         "dependency scanning service was not set up");

  auto scanner =
      std::unique_ptr<ModuleDependencyScanner>(new ModuleDependencyScanner(
          service, cache, instance->getInvocation(), instance->getSILOptions(),
          instance->getASTContext(), *instance->getDependencyTracker(),
          instance->getDiags(),
          instance->getInvocation().getFrontendOptions().ParallelDependencyScan,
          instance->getInvocation()
              .getFrontendOptions()
              .ShareClangCompilerInstance,
          instance->getInvocation()
              .getFrontendOptions()
              .EmitDependencyScannerRemarks));

  if (!scanner->checkClangCompilerInstanceSetup())
    return std::make_error_code(std::errc::invalid_argument);

  return scanner;
}

bool ModuleDependencyScanner::checkClangCompilerInstanceSetup() {
  // The check is not a module lookup, so don't count it as one.
  return withDependencyScanningWorker</*CountLookup=*/false>(
      [this](ModuleDependencyScanningWorker *ScanningWorker) {
        auto lookupModuleOutput = [this](const auto &cd, auto mok) -> auto {
          return clangModuleOutputPathLookup(cd, mok);
        };
        return ScanningWorker->checkClangCompilerInstanceSetup(
            lookupModuleOutput);
      });
}

ModuleDependencyScanner::ModuleDependencyScanner(
    SwiftDependencyScanningService &ScanningService,
    ModuleDependenciesCache &Cache,
    const CompilerInvocation &ScanCompilerInvocation,
    const SILOptions &SILOptions, ASTContext &ScanASTContext,
    swift::DependencyTracker &DependencyTracker, DiagnosticEngine &Diagnostics,
    bool ParallelScan, bool ShareClangCompilerInstance, bool EmitScanRemarks)
    : ScanCompilerInvocation(ScanCompilerInvocation),
      ScanASTContext(ScanASTContext),
      ScanDiagnosticReporter(Diagnostics, EmitScanRemarks),
      ModuleOutputPath(ScanCompilerInvocation.getFrontendOptions()
                           .ExplicitModulesOutputPath),
      SDKModuleOutputPath(ScanCompilerInvocation.getFrontendOptions()
                              .ExplicitSDKModulesOutputPath),
      DependencyCache(Cache),
      NumThreads(ParallelScan
                     ? llvm::hardware_concurrency().compute_thread_count()
                     : 1),
      ScanningThreadPool(llvm::hardware_concurrency(NumThreads)),
      CAS(ScanningService.ClangScanningService->getCAS()),
      ActionCache(ScanningService.ClangScanningService->getActionCache()),
      ShareClangCompilerInstance(ShareClangCompilerInstance) {
  // Setup prefix mapping.
  auto &ScannerPrefixMapper =
      ScanCompilerInvocation.getSearchPathOptions().ScannerPrefixMapper;
  if (!ScannerPrefixMapper.empty()) {
    PrefixMapper = std::make_unique<llvm::PrefixMapper>();
    ReversePrefixMapping = std::make_unique<llvm::PrefixMapper>();
    SmallVector<llvm::MappedPrefix, 4> Prefixes;
    llvm::MappedPrefix::transformPairs(ScannerPrefixMapper, Prefixes);
    PrefixMapper->addRange(Prefixes);
    PrefixMapper->sort();
    ReversePrefixMapping->addInverseRange(Prefixes);
    ReversePrefixMapping->sort();
  }

  if (CAS)
    CacheFS = cast<llvm::cas::CASBackedFileSystem>(
        llvm::cas::createCASProvidingFileSystem(
            CAS, ScanASTContext.SourceMgr.getFileSystem()));

  // TODO: Make num threads configurable
  for (size_t i = 0; i < NumThreads; ++i)
    Workers.emplace_front(std::make_unique<ModuleDependencyScanningWorker>(
        ScanningService, ScanCompilerInvocation, SILOptions, ScanASTContext,
        DependencyTracker, CAS, ActionCache, ScanDiagnosticReporter,
        PrefixMapper.get()));
}

ModuleDependencyScanner::~ModuleDependencyScanner() = default;

static std::set<ModuleDependencyID>
collectBinarySwiftDeps(const ModuleDependenciesCache &cache) {
  std::set<ModuleDependencyID> binarySwiftModuleDepIDs;
  auto binaryDepsMap =
      cache.getDependenciesMap(ModuleDependencyKind::SwiftBinary);
  for (const auto &binaryDepName : binaryDepsMap.keys())
    binarySwiftModuleDepIDs.insert(ModuleDependencyID{
        binaryDepName.str(), ModuleDependencyKind::SwiftBinary});
  return binarySwiftModuleDepIDs;
}

llvm::ErrorOr<ModuleDependencyInfo>
ModuleDependencyScanner::getMainModuleDependencyInfo(ModuleDecl *mainModule) {
  // Main module file name.
  auto newExt = file_types::getExtension(file_types::TY_SwiftModuleFile);
  llvm::SmallString<32> mainModulePath = mainModule->getName().str();
  llvm::sys::path::replace_extension(mainModulePath, newExt);

  std::string apinotesVer = (llvm::Twine("-fapinotes-swift-version=") +
                             ScanASTContext.LangOpts.EffectiveLanguageVersion
                                 .asAPINotesVersionString())
                                .str();

  auto clangImporter =
      static_cast<ClangImporter *>(ScanASTContext.getClangModuleLoader());
  std::vector<std::string> buildArgs;
  if (ScanASTContext.ClangImporterOpts.ClangImporterDirectCC1Scan) {
    buildArgs.push_back("-direct-clang-cc1-module-build");
    for (auto &arg : clangImporter->getSwiftExplicitModuleDirectCC1Args()) {
      buildArgs.push_back("-Xcc");
      buildArgs.push_back(arg);
    }
  }

  llvm::SmallVector<StringRef> buildCommands;
  buildCommands.reserve(buildArgs.size());
  llvm::for_each(buildArgs, [&](const std::string &arg) {
    buildCommands.emplace_back(arg);
  });

  auto mainDependencies =
      ModuleDependencyInfo::forSwiftSourceModule({}, buildCommands, {}, {}, {});
  mainDependencies.setLibraryLevel(ScanASTContext.LangOpts.LibraryLevel);

  llvm::StringSet<> alreadyAddedModules;
  // Compute Implicit dependencies of the main module
  {
    const auto &importInfo = mainModule->getImplicitImportInfo();
    // Swift standard library.
    switch (importInfo.StdlibKind) {
    case ImplicitStdlibKind::None:
    case ImplicitStdlibKind::Builtin:
      break;

    case ImplicitStdlibKind::Stdlib:
      mainDependencies.addModuleImport("Swift", /* isExported */ false,
                                       AccessLevel::Public,
                                       &alreadyAddedModules);
      break;
    }

    if (ScanASTContext.LangOpts.EnableCXXInterop) {
      StringRef mainModuleName = mainModule->getName().str();
      if (mainModuleName != CXX_MODULE_NAME)
        mainDependencies.addModuleImport(CXX_MODULE_NAME, /* isExported */ false,
                                         AccessLevel::Public,
                                         &alreadyAddedModules);
      if (llvm::none_of(llvm::ArrayRef<StringRef>{CXX_MODULE_NAME,
                            ScanASTContext.Id_CxxStdlib.str(), "std"},
                        [mainModuleName](StringRef Name) {
                          return mainModuleName == Name;
                        }))
        mainDependencies.addModuleImport(ScanASTContext.Id_CxxStdlib.str(),
                                         /* isExported */ false,
                                         AccessLevel::Public,
                                         &alreadyAddedModules);
    }

    // Add any implicit module names.
    for (const auto &import : importInfo.AdditionalUnloadedImports) {
      mainDependencies.addModuleImport(
          import.module.getModulePath(),
          import.options.contains(ImportFlags::Exported), import.accessLevel,
          &alreadyAddedModules, &ScanASTContext.SourceMgr);
    }

    // Already-loaded, implicitly imported module names.
    for (const auto &import : importInfo.AdditionalImports) {
      mainDependencies.addModuleImport(
          import.module.importedModule->getNameStr(),
          import.options.contains(ImportFlags::Exported), import.accessLevel,
          &alreadyAddedModules);
    }

    // Add the bridging header.
    if (!importInfo.BridgingHeaderPath.empty()) {
      mainDependencies.addBridgingHeader(importInfo.BridgingHeaderPath);
    }

    // If we are to import the underlying Clang module of the same name,
    // add a dependency with the same name to trigger the search.
    if (importInfo.ShouldImportUnderlyingModule) {
      mainDependencies.addModuleImport(
          mainModule->getName().str(),
          /* isExported */ true, AccessLevel::Public, &alreadyAddedModules);
    }

    // All modules specified with `-embed-tbd-for-module` are treated as
    // implicit dependnecies for this compilation since they are not guaranteed
    // to be impored in the source.
    for (const auto &tbdSymbolModule :
         ScanCompilerInvocation.getTBDGenOptions().embedSymbolsFromModules) {
      mainDependencies.addModuleImport(
          tbdSymbolModule,
          /* isExported */ false, AccessLevel::Public, &alreadyAddedModules);
    }
  }

  // Add source-specified `import` dependencies
  {
    for (auto fileUnit : mainModule->getFiles()) {
      auto sourceFile = dyn_cast<SourceFile>(fileUnit);
      if (!sourceFile)
        continue;

      mainDependencies.addModuleImports(*sourceFile, alreadyAddedModules,
                                        &ScanASTContext.SourceMgr);
    }

    // Pass all the successful canImport checks from the ASTContext as part of
    // build command to main module to ensure frontend gets the same result.
    // This needs to happen after visiting all the top-level decls from all
    // SourceFiles.
    std::vector<std::string> buildArgs = mainDependencies.getCommandline();
    mainModule->getASTContext().forEachCanImportVersionCheck(
        [&](StringRef moduleName, const llvm::VersionTuple &Version,
            const llvm::VersionTuple &UnderlyingVersion) {
          if (Version.empty() && UnderlyingVersion.empty()) {
            buildArgs.push_back("-module-can-import");
            buildArgs.push_back(moduleName.str());
          } else {
            buildArgs.push_back("-module-can-import-version");
            buildArgs.push_back(moduleName.str());
            buildArgs.push_back(Version.getAsString());
            buildArgs.push_back(UnderlyingVersion.getAsString());
          }
        });
    mainDependencies.updateCommandLine(buildArgs);
  }

  // Dependency only imports
  {
    for (auto &m : ScanASTContext.SearchPathOpts.DependencyOnlyModuleImports) {
      // If module is seen, then it is not dependency only, ignore.
      if (alreadyAddedModules.contains(m))
        continue;

      mainDependencies.addModuleImport(
          m,
          /*isExported=*/false, AccessLevel::Public, &alreadyAddedModules);
      mainDependencies.addDependencyOnlyImport(m);
    }
  }

  return mainDependencies;
}

/// For the dependency set of the main module, discover all
/// cross-import overlays and their corresponding '.swiftcrossimport'
/// files. Cross-import overlay dependencies are required when
/// the two constituent modules are imported *from the same source file*,
/// directly or indirectly.
///
/// Given a complete module dependency graph in this stage of the scan,
/// the algorithm for discovering cross-import overlays is:
/// 1. For each source file of the module under scan construct a
///    set of module dependnecies only reachable from this source file.
/// 2. For each module set constructed in (1), perform pair-wise lookup
///    of cross import files for each pair of modules in the set.
///
/// Notably, if for some pair of modules 'A' and 'B' there exists
/// a cross-import overlay '_A_B', and these two modules are not reachable
/// from any single source file via direct or indirect imports, then
/// the cross-import overlay module is not required for compilation.
static void discoverCrossImportOverlayFiles(
    ModuleDependenciesCache &cache, ASTContext &scanASTContext,
    llvm::SetVector<Identifier> &newOverlays,
    std::set<std::pair<std::string, std::string>> &overlayFiles) {
  auto mainModuleID = ModuleDependencyID{cache.getMainModuleName().str(),
                                         ModuleDependencyKind::SwiftSource};
  auto mainModuleInfo = cache.findKnownDependency(mainModuleID);

  llvm::StringMap<ModuleDependencyIDSet> perSourceFileDependencies;
  const ModuleDependencyIDSet mainModuleDirectSwiftDepsSet{
      mainModuleInfo.getImportedSwiftDependencies().begin(),
      mainModuleInfo.getImportedSwiftDependencies().end()};
  const ModuleDependencyIDSet mainModuleDirectClangDepsSet{
      mainModuleInfo.getImportedClangDependencies().begin(),
      mainModuleInfo.getImportedClangDependencies().end()};

  // A utility to map an import identifier to one of the
  // known resolved module dependencies
  auto getModuleIDForImportIdentifier =
      [](const std::string &importIdentifierStr,
         const ModuleDependencyIDSet &directSwiftDepsSet,
         const ModuleDependencyIDSet &directClangDepsSet)
      -> std::optional<ModuleDependencyID> {
    if (auto textualDepIt = directSwiftDepsSet.find(
            {importIdentifierStr, ModuleDependencyKind::SwiftInterface});
        textualDepIt != directSwiftDepsSet.end())
      return *textualDepIt;
    else if (auto binaryDepIt = directSwiftDepsSet.find(
                 {importIdentifierStr, ModuleDependencyKind::SwiftBinary});
             binaryDepIt != directSwiftDepsSet.end())
      return *binaryDepIt;
    else if (auto clangDepIt = directClangDepsSet.find(
                 {importIdentifierStr, ModuleDependencyKind::Clang});
             clangDepIt != directClangDepsSet.end())
      return *clangDepIt;
    else
      return std::nullopt;
  };

  // Collect the set of directly-imported module dependencies
  // for each source file in the source module under scan.
  for (const auto &import : mainModuleInfo.getModuleImports()) {
    auto importResolvedModuleID = getModuleIDForImportIdentifier(
        import.importIdentifier, mainModuleDirectSwiftDepsSet,
        mainModuleDirectClangDepsSet);
    if (importResolvedModuleID)
      for (const auto &importLocation : import.importLocations)
        perSourceFileDependencies[importLocation.bufferIdentifier].insert(
            *importResolvedModuleID);
  }

  // For each source-file, build a set of module dependencies of the
  // module under scan corresponding to a sub-graph of modules only reachable
  // from this source file's direct imports.
  for (auto &keyValPair : perSourceFileDependencies) {
    const auto &bufferIdentifier = keyValPair.getKey();
    auto &directDependencyIDs = keyValPair.second;
    SmallVector<ModuleDependencyID, 8> worklist{directDependencyIDs.begin(),
                                                directDependencyIDs.end()};
    while (!worklist.empty()) {
      auto moduleID = worklist.pop_back_val();
      perSourceFileDependencies[bufferIdentifier].insert(moduleID);
      if (isSwiftDependencyKind(moduleID.Kind)) {
        auto moduleInfo = cache.findKnownDependency(moduleID);
        if (llvm::any_of(moduleInfo.getModuleImports(),
                         [](const ScannerImportStatementInfo &importInfo) {
                           return importInfo.isExported;
                         })) {
          const ModuleDependencyIDSet directSwiftDepsSet{
              moduleInfo.getImportedSwiftDependencies().begin(),
              moduleInfo.getImportedSwiftDependencies().end()};
          const ModuleDependencyIDSet directClangDepsSet{
              moduleInfo.getImportedClangDependencies().begin(),
              moduleInfo.getImportedClangDependencies().end()};
          for (const auto &import : moduleInfo.getModuleImports()) {
            if (import.isExported) {
              auto importResolvedDepID = getModuleIDForImportIdentifier(
                  import.importIdentifier, directSwiftDepsSet,
                  directClangDepsSet);
              if (importResolvedDepID &&
                  !perSourceFileDependencies[bufferIdentifier].count(
                      *importResolvedDepID))
                worklist.push_back(*importResolvedDepID);
            }
          }
        }
      }
    }
  }

  // Within a provided set of module dependencies reachable via
  // direct imports from a given file, determine the available and required
  // cross-import overlays.
  auto discoverCrossImportOverlayFilesForModuleSet =
      [&mainModuleID, &cache, &scanASTContext, &newOverlays,
       &overlayFiles](const ModuleDependencyIDSet &inputDependencies) {
        for (auto moduleID : inputDependencies) {
          auto moduleName = moduleID.ModuleName;
          // Do not look for overlays of main module under scan
          if (moduleName == mainModuleID.ModuleName)
            continue;

          auto dependencies =
              cache.findDependency(moduleName, moduleID.Kind).value();
          // Collect a map from secondary module name to cross-import overlay
          // names.
          auto overlayMap = dependencies->collectCrossImportOverlayNames(
              scanASTContext, moduleName, overlayFiles);
          if (overlayMap.empty())
            continue;
          for (const auto &dependencyId : inputDependencies) {
            auto moduleName = dependencyId.ModuleName;
            // Do not look for overlays of main module under scan
            if (moduleName == mainModuleID.ModuleName)
              continue;
            // check if any explicitly imported modules can serve as a
            // secondary module, and add the overlay names to the
            // dependencies list.
            for (auto overlayName : overlayMap[moduleName]) {
              if (overlayName.str() != mainModuleID.ModuleName &&
                  std::find_if(inputDependencies.begin(),
                               inputDependencies.end(),
                               [&](ModuleDependencyID Id) {
                                 return moduleName == overlayName.str();
                               }) == inputDependencies.end()) {
                newOverlays.insert(overlayName);
              }
            }
          }
        }
      };

  for (const auto &keyValPair : perSourceFileDependencies)
    discoverCrossImportOverlayFilesForModuleSet(keyValPair.second);
}

std::vector<ModuleDependencyID>
ModuleDependencyScanner::performDependencyScan(ModuleDependencyID rootModuleID) {
  PrettyStackTraceStringAction trace("Performing dependency scan of: ",
                                     rootModuleID.ModuleName);
  // If scanning for an individual Clang module, simply resolve its imports
  if (rootModuleID.Kind == ModuleDependencyKind::Clang) {
    ModuleDependencyIDSetVector discoveredClangModules;
    resolveClangModuleDependencies({}, discoveredClangModules);
    return discoveredClangModules.takeVector();
  }

  // Resolve all, direct and transitive, imported module dependencies:
  // 1. Imported Swift modules
  // 2. Imported Clang modules
  // 3. Clang module dependencies of bridging headers
  // 4. Swift Overlay modules of imported Clang modules
  //    This may call into 'resolveImportedModuleDependencies'
  //    for the newly-added Swift overlay dependencies.
  ModuleDependencyIDSetVector allModules =
    resolveImportedModuleDependencies(rootModuleID);

  // 5. Resolve cross-import overlays
  // This must only be done for the main source module, since textual and
  // binary Swift modules already encode their dependencies on cross-import
  // overlays with explicit imports.
  if (ScanCompilerInvocation.getLangOptions().EnableCrossImportOverlays)
    resolveCrossImportOverlayDependencies(
        [&](ModuleDependencyID id) { allModules.insert(id); });

  if (ScanCompilerInvocation.getSearchPathOptions().BridgingHeaderChaining) {
    auto err = performBridgingHeaderChaining(rootModuleID, allModules);
    if (err)
      ScanDiagnosticReporter.Diagnostics.diagnose(SourceLoc(),
                                         diag::error_scanner_extra,
                                         toString(std::move(err)));
  }

  ScanDiagnosticReporter.emitScanMetrics(DependencyCache);
  return allModules.takeVector();
}

ModuleDependencyIDSetVector
ModuleDependencyScanner::resolveImportedModuleDependencies(
    const ModuleDependencyID &rootModuleID) {
  ModuleDependencyIDSetVector allModules;
  PrettyStackTraceStringAction trace(
      "Resolving transitive closure of dependencies of: ",
      rootModuleID.ModuleName);

  // Resolve all imports for which a Swift module can be found,
  // transitively, starting at 'rootModuleID'.
  ModuleDependencyIDSetVector discoveredSwiftModules;
  resolveSwiftModuleDependencies(rootModuleID, discoveredSwiftModules);
  allModules.insert(discoveredSwiftModules.begin(),
                    discoveredSwiftModules.end());

  // Resolve all remaining unresolved imports for which no Swift
  // module could be found, assuming them to be Clang modules.
  // This operation is done by gathering all unresolved import
  // identifiers and querying them in-parallel to the Clang
  // dependency scanner.
  resolveClangModuleDependencies(discoveredSwiftModules.getArrayRef(),
                                 allModules);

  // For each discovered Swift module which was built with a
  // bridging header, scan the header for module dependencies.
  // This includes the source module bridging header.
  resolveHeaderDependencies(discoveredSwiftModules.getArrayRef(), allModules);

  // For each Swift module which imports Clang modules,
  // query whether all visible Clang dependencies from such imports
  // have a Swift overaly module.
  resolveSwiftOverlayDependencies(discoveredSwiftModules.getArrayRef(),
                                  allModules);

  return allModules;
}

void ModuleDependencyScanner::resolveSwiftModuleDependencies(
    const ModuleDependencyID &rootModuleID,
    ModuleDependencyIDSetVector &allDiscoveredSwiftModules) {
  PrettyStackTraceStringAction trace(
      "Resolving transitive closure of Swift dependencies of: ",
      rootModuleID.ModuleName);
  // Clang modules cannot have Swift module dependencies
  if (!isSwiftDependencyKind(rootModuleID.Kind))
    return;

  allDiscoveredSwiftModules.insert(rootModuleID);
  for (unsigned currentModuleIdx = 0;
       currentModuleIdx < allDiscoveredSwiftModules.size();
       ++currentModuleIdx) {
    auto moduleID = allDiscoveredSwiftModules[currentModuleIdx];
    auto moduleDependencyInfo = DependencyCache.findKnownDependency(moduleID);

    // If this dependency module's Swift imports are already resolved,
    // we do not need to scan it.
    if (!moduleDependencyInfo.getImportedSwiftDependencies().empty()) {
      for (const auto &dep :
           moduleDependencyInfo.getImportedSwiftDependencies())
        allDiscoveredSwiftModules.insert(dep);
    } else {
      // Find the Swift dependencies of every module this module directly
      // depends on.
      ModuleDependencyIDSetVector importedSwiftDependencies;
      resolveSwiftImportsForModule(moduleID, importedSwiftDependencies);
      allDiscoveredSwiftModules.insert(importedSwiftDependencies.begin(),
                                       importedSwiftDependencies.end());
    }
  }
  return;
}

static void findAllReachableClangModules(ModuleDependencyID moduleID,
                                         const ModuleDependenciesCache &cache,
                                         ModuleDependencyIDSetVector &reachableClangModules) {
  if (!reachableClangModules.insert(moduleID))
    return;
  for (const auto &depID : cache.getImportedClangDependencies(moduleID))
    findAllReachableClangModules(depID, cache, reachableClangModules);
}

static void gatherUnresolvedImports(
    ModuleDependenciesCache &cache, ASTContext &scanASTContext,
    ArrayRef<ModuleDependencyID> swiftModuleDependents,
    ModuleDependencyIDSetVector &allDiscoveredClangModules,
    ImportStatementInfoMap &unresolvedImportsMap,
    ImportStatementInfoMap &unresolvedOptionalImportsMap,
    ModuleIDToModuleIDSetVectorMap &resolvedClangDependenciesMap) {
  for (const auto &moduleID : swiftModuleDependents) {
    auto moduleDependencyInfo = cache.findKnownDependency(moduleID);
    auto unresolvedImports =
        &unresolvedImportsMap
             .emplace(moduleID, std::vector<ScannerImportStatementInfo>())
             .first->second;
    auto unresolvedOptionalImports =
        &unresolvedOptionalImportsMap
             .emplace(moduleID, std::vector<ScannerImportStatementInfo>())
             .first->second;

    // If we have already fully resolved Clang dependencies for this module,
    // then we have the entire dependency sub-graph already computed for
    // it and ready to be added to 'allDiscoveredClangModules' without
    // additional scanning.
    if (!moduleDependencyInfo.getImportedClangDependencies().empty()) {
      auto directClangDeps = cache.getImportedClangDependencies(moduleID);
      ModuleDependencyIDSetVector reachableClangModules;
      for (const auto &depID : directClangDeps)
        findAllReachableClangModules(depID, cache, reachableClangModules);
      allDiscoveredClangModules.insert(
          reachableClangModules.getArrayRef().begin(),
          reachableClangModules.getArrayRef().end());
      continue;
    } else {
      llvm::StringSet<> resolvedImportIdentifiers;
      // Mark all import identifiers which were resolved to Swift dependencies
      // as resolved
      for (const auto &resolvedDep :
           moduleDependencyInfo.getImportedSwiftDependencies())
        resolvedImportIdentifiers.insert(resolvedDep.ModuleName);

      // Mark all import identifiers which can be fully resolved to a cached
      // Clang dependency (including visible modules) as resolved
      auto markCachedClangDependenciesResolved =
          [&cache, &moduleID, &resolvedImportIdentifiers,
           &resolvedClangDependenciesMap](
              ArrayRef<ScannerImportStatementInfo> imports) {
            for (const auto &import : imports) {
              auto &importIdentifier = import.importIdentifier;
              if (!resolvedImportIdentifiers.contains(importIdentifier) &&
                  cache.hasClangDependency(importIdentifier) &&
                  cache.hasVisibleClangModulesFromLookup(importIdentifier)) {
                resolvedImportIdentifiers.insert(importIdentifier);
                resolvedClangDependenciesMap[moduleID].insert(
                    {importIdentifier, ModuleDependencyKind::Clang});
              }
            }
          };
      markCachedClangDependenciesResolved(
          moduleDependencyInfo.getModuleImports());
      markCachedClangDependenciesResolved(
          moduleDependencyInfo.getOptionalModuleImports());

      // When querying a *clang* module 'CxxStdlib' we must
      // instead expect a module called 'std'...
      auto addCanonicalClangModuleImport =
          [&scanASTContext](
              const ScannerImportStatementInfo &importInfo,
              std::vector<ScannerImportStatementInfo> &unresolvedImports) {
            if (importInfo.importIdentifier ==
                scanASTContext.Id_CxxStdlib.str()) {
              auto canonicalImportInfo = ScannerImportStatementInfo(
                  "std", importInfo.isExported, importInfo.accessLevel,
                  importInfo.importLocations);
              unresolvedImports.push_back(canonicalImportInfo);
            } else {
              unresolvedImports.push_back(importInfo);
            }
          };

      // We need to query the Clang dependency scanner for all of this module's
      // unresolved imports
      for (const auto &depImport : moduleDependencyInfo.getModuleImports())
        if (!resolvedImportIdentifiers.contains(depImport.importIdentifier))
          addCanonicalClangModuleImport(depImport, *unresolvedImports);
      for (const auto &depImport :
           moduleDependencyInfo.getOptionalModuleImports())
        if (!resolvedImportIdentifiers.contains(depImport.importIdentifier))
          addCanonicalClangModuleImport(depImport, *unresolvedOptionalImports);
    }
  }
}

void ModuleDependencyScanner::reQueryMissedModulesFromCache(
    const std::vector<ModuleIDImportInfoPair> &failedToResolveImports,
    ModuleIDToModuleIDSetVectorMap &resolvedClangDependenciesMap) {
  // It is possible that a specific import resolution failed because we are
  // attempting to resolve a module which can only be brought in via a
  // modulemap of a different Clang module dependency which is not otherwise
  // on the current search paths. For example, suppose we are scanning a
  // `.swiftinterface` for module `Foo`, which contains:
  // -----
  // @_exported import Foo
  // import Bar
  // ...
  // -----
  // Where `Foo` is the underlying Framework clang module whose .modulemap
  // defines an auxiliary module `Bar`. Because Foo is a framework, its
  // modulemap is under
  // `<some_framework_search_path>/Foo.framework/Modules/module.modulemap`.
  // Which means that lookup of `Bar` alone from Swift will not be able to
  // locate the module in it. However, the lookup of Foo will itself bring in
  // the auxiliary module becuase the Clang scanner instance scanning for
  // clang module Foo will be able to find it in the corresponding framework
  // module's modulemap and register it as a dependency which means it will be
  // registered with the scanner's cache in the step above. To handle such
  // cases, we first add all successfully-resolved modules and (for Clang
  // modules) their transitive dependencies to the cache, and then attempt to
  // re-query imports for which resolution originally failed from the cache.
  // If this fails, then the scanner genuinely failed to resolve this
  // dependency.
  for (const auto &unresolvedImport : failedToResolveImports) {
    auto unresolvedModuleID = ModuleDependencyID{
        unresolvedImport.second.importIdentifier, ModuleDependencyKind::Clang};
    auto optionalCachedModuleInfo =
        DependencyCache.findDependency(unresolvedModuleID);
    if (optionalCachedModuleInfo) {
      resolvedClangDependenciesMap[unresolvedImport.first].insert(
          unresolvedModuleID);
      DependencyCache.setVisibleClangModulesFromLookup(
          unresolvedModuleID,
          {unresolvedImport.second.importIdentifier});
      ScanDiagnosticReporter.registerNamedClangDependency();
    } else {
      // Failed to resolve module dependency.
      ScanDiagnosticReporter.diagnoseModuleNotFoundFailure(
          unresolvedImport.second, DependencyCache, unresolvedImport.first,
          attemptToFindResolvingSerializedSearchPath(unresolvedImport.second));
    }
  }
}

void ModuleDependencyScanner::performClangModuleLookup(
    const ImportStatementInfoMap &unresolvedImportsMap,
    const ImportStatementInfoMap &unresolvedOptionalImportsMap,
    BatchClangModuleLookupResult &result) {
  llvm::SetVector<StringRef> moduleNames;
  for (const auto *importsMap :
       {&unresolvedImportsMap, &unresolvedOptionalImportsMap})
    for (const auto &imports : llvm::make_second_range(*importsMap))
      for (const auto &importInfo : imports)
        moduleNames.insert(importInfo.importIdentifier);

  auto seenClangModules = DependencyCache.getAlreadySeenClangModules();
  if (ShareClangCompilerInstance)
    performClangModuleLookupSharingCompilerInstances(moduleNames.getArrayRef(),
                                                     seenClangModules, result);
  else
    performClangModuleLookupPerName(moduleNames.getArrayRef(), seenClangModules,
                                    result);
}

void ModuleDependencyScanner::performClangModuleLookupSharingCompilerInstances(
    ArrayRef<StringRef> moduleNames,
    const llvm::DenseSet<clang::dependencies::ModuleID> &seenClangModules,
    BatchClangModuleLookupResult &result) {
  std::mutex resultAccessLock;
  ConcurrentModuleNameQueue moduleNameQueue(
      {moduleNames.begin(), moduleNames.end()});

  auto getNextModuleName = [&]() -> std::optional<std::string> {
    auto moduleName = moduleNameQueue.pop();
    if (moduleName)
      ScanDiagnosticReporter.registerNamedClangModuleQuery();
    return moduleName;
  };

  auto scanForClangModuleDependencies = [&]() {
    withDependencyScanningWorker</*CountLookup=*/false>(
        [&](ModuleDependencyScanningWorker *ScanningWorker) {
          auto lookupModuleOutput = [this](const auto &cd, auto mok) -> auto {
            return clangModuleOutputPathLookup(cd, mok);
          };
          return ScanningWorker->drainClangModuleQueries(
              getNextModuleName, lookupModuleOutput, seenClangModules,
              result.discoveredDependencyInfos, result.visibleModules,
              resultAccessLock);
        });
  };

  // Count each name as one lookup here: a single
  // withDependencyScanningWorker call below drains many names, so those
  // calls don't count.
  NumLookups += moduleNames.size();

  // A worker builds its compiler instance before it takes a name, so don't
  // start more workers than there are names.
  for (size_t i = 0, e = std::min<size_t>(NumThreads, moduleNames.size());
       i < e; ++i)
    ScanningThreadPool.async(scanForClangModuleDependencies);
  ScanningThreadPool.wait();
}

void ModuleDependencyScanner::performClangModuleLookupPerName(
    ArrayRef<StringRef> moduleNames,
    const llvm::DenseSet<clang::dependencies::ModuleID> &seenClangModules,
    BatchClangModuleLookupResult &result) {
  std::mutex resultAccessLock;
  auto scanForClangModuleDependency = [this, &result, &resultAccessLock,
                                       &seenClangModules](
                                          Identifier moduleIdentifier) {
    auto scanResult = withDependencyScanningWorker(
        [&](ModuleDependencyScanningWorker *ScanningWorker) {
          auto lookupModuleOutput = [this](const auto &cd, auto mok) -> auto {
            return clangModuleOutputPathLookup(cd, mok);
          };
          return ScanningWorker->scanFilesystemForClangModuleDependency(
              moduleIdentifier, lookupModuleOutput, seenClangModules);
        });
    {
      std::lock_guard<std::mutex> guard(resultAccessLock);
      if (scanResult) {
        llvm::for_each(scanResult->ModuleGraph, [&result](const auto &dep) {
          result.discoveredDependencyInfos.try_emplace(dep.ID.ModuleName, dep);
        });
        result.visibleModules.insert_or_assign(moduleIdentifier.str(),
                                               scanResult->VisibleModules);
      }
    }
  };

  // Enque asynchronous lookup tasks
  for (StringRef moduleName : moduleNames)
    ScanningThreadPool.async(scanForClangModuleDependency,
                             getModuleImportIdentifier(moduleName));
  ScanningThreadPool.wait();
}

void ModuleDependencyScanner::processBatchClangModuleQueryResult(
    const BatchClangModuleLookupResult &lookupResult,
    const ImportStatementInfoMap &unresolvedImportsMap,
    const ImportStatementInfoMap &unresolvedOptionalImportsMap,
    ModuleDependencyIDSetVector &allDiscoveredClangModules,
    std::vector<ModuleIDImportInfoPair> &failedToResolveImports,
    ModuleIDToModuleIDSetVectorMap &resolvedClangDependenciesMap) {

  llvm::StringSet<> cachedNamedDependencies;
  auto recordResolvedClangModuleImport =
      [this, &lookupResult, &resolvedClangDependenciesMap,
       &allDiscoveredClangModules, &failedToResolveImports,
       &cachedNamedDependencies](
          const ModuleDependencyID &moduleID,
          const ScannerImportStatementInfo &moduleImport, bool optionalImport) {
        auto &moduleIdentifier = moduleImport.importIdentifier;
        auto dependencyID =
            ModuleDependencyID{moduleIdentifier, ModuleDependencyKind::Clang};

        // A successful named query will have returned a set of visible modules
        if (lookupResult.visibleModules.contains(moduleIdentifier)) {
          // If this dependency has already been recorded in the cache,
          // mark it as resolved for the current dependent and exit.
          if (!cachedNamedDependencies.insert(moduleIdentifier).second) {
            resolvedClangDependenciesMap[moduleID].insert(dependencyID);
            return;
          }

          ScanDiagnosticReporter.registerNamedClangDependency();
          DependencyCache.setVisibleClangModulesFromLookup(
              dependencyID, lookupResult.visibleModules.at(moduleIdentifier));
          resolvedClangDependenciesMap[moduleID].insert(dependencyID);

          // If this module was not seen before as a transitive dependency
          // of another lookup, record it into the cache
          if (lookupResult.discoveredDependencyInfos.contains(
                  moduleIdentifier)) {
            allDiscoveredClangModules.insert(dependencyID);
            DependencyCache.recordClangDependency(
                lookupResult.discoveredDependencyInfos.at(
                    moduleImport.importIdentifier),
                ScanASTContext.Diags, [this](auto &clangDep) {
                  return bridgeClangModuleDependency(clangDep);
                });
          } else {
            // If the query produced a set of visible modules but not
            // a `ModuleDeps` info for the queried module itself, then
            // it has to have been included in the set of already-seen
            // module dependencies from a prior query.
            assert(DependencyCache.hasClangDependency(moduleIdentifier));
          }
        } else if (!optionalImport) {
          // Otherwise, we failed to resolve this dependency. We will try
          // again using the cache after all other imports have been
          // resolved. If that fails too, a scanning failure will be
          // diagnosed.
          failedToResolveImports.push_back(
              std::make_pair(moduleID, moduleImport));
        }
      };

  for (const auto &moduleUnresolvedImports : unresolvedImportsMap)
    for (const auto &unresolvedImport : moduleUnresolvedImports.second)
      recordResolvedClangModuleImport(moduleUnresolvedImports.first,
                                      unresolvedImport, false);

  for (const auto &moduleUnresolvedImports : unresolvedOptionalImportsMap)
    for (const auto &unresolvedImport : moduleUnresolvedImports.second)
      recordResolvedClangModuleImport(moduleUnresolvedImports.first,
                                      unresolvedImport, true);

  // Use the computed scan results to record all transitive clang module
  // dependencies
  for (const auto &dep : lookupResult.discoveredDependencyInfos) {
    auto depID =
        ModuleDependencyID{dep.getKey().str(), ModuleDependencyKind::Clang};
    if (!allDiscoveredClangModules.contains(depID)) {
      DependencyCache.recordClangDependency(
          dep.second, ScanASTContext.Diags, [this](auto &clangDep) {
            return bridgeClangModuleDependency(clangDep);
          });
      allDiscoveredClangModules.insert(depID);
    }
  }
}

void ModuleDependencyScanner::resolveClangModuleDependencies(
    ArrayRef<ModuleDependencyID> swiftModuleDependents,
    ModuleDependencyIDSetVector &allDiscoveredClangModules) {
  // Gather all remaining unresolved imports which must correspond to
  // Clang modules (since no Swift module for them was found).
  ImportStatementInfoMap unresolvedImportsMap;
  ImportStatementInfoMap unresolvedOptionalImportsMap;
  ModuleIDToModuleIDSetVectorMap resolvedClangDependenciesMap;
  gatherUnresolvedImports(DependencyCache, ScanASTContext,
                          swiftModuleDependents, allDiscoveredClangModules,
                          unresolvedImportsMap, unresolvedOptionalImportsMap,
                          resolvedClangDependenciesMap);

  // Execute parallel lookup of all unresolved import
  // identifiers as Clang modules.
  BatchClangModuleLookupResult lookupResult;
  performClangModuleLookup(unresolvedImportsMap, unresolvedOptionalImportsMap,
                           lookupResult);

  // Use the computed scan results to record directly-queried clang module
  // dependencies.
  std::vector<ModuleIDImportInfoPair> failedToResolveImports;
  processBatchClangModuleQueryResult(
      lookupResult, unresolvedImportsMap, unresolvedOptionalImportsMap,
      allDiscoveredClangModules, failedToResolveImports,
      resolvedClangDependenciesMap);

  // Re-query some failed-to-resolve Clang imports from cache
  // in chance they were brought in as transitive dependencies.
  reQueryMissedModulesFromCache(failedToResolveImports,
                                resolvedClangDependenciesMap);

  // Record the computed result for each Swift module in the graph.
  for (const auto &moduleID : swiftModuleDependents) {
    auto resolvedDependencies =
        resolvedClangDependenciesMap[moduleID].getArrayRef();
    if (!resolvedDependencies.empty())
      DependencyCache.setImportedClangDependencies(moduleID,
                                                   resolvedDependencies);
  }
}

void ModuleDependencyScanner::resolveHeaderDependencies(
    ArrayRef<ModuleDependencyID> allSwiftModules,
    ModuleDependencyIDSetVector &allDiscoveredHeaderDependencyClangModules) {
  for (const auto &moduleID : allSwiftModules) {
    auto moduleDependencyInfo = DependencyCache.findKnownDependency(moduleID);
    if (!moduleDependencyInfo.getHeaderClangDependencies().empty()) {
      allDiscoveredHeaderDependencyClangModules.insert(
          moduleDependencyInfo.getHeaderClangDependencies().begin(),
          moduleDependencyInfo.getHeaderClangDependencies().end());
    } else {
      ModuleDependencyIDSetVector headerClangModuleDependencies;
      resolveHeaderDependenciesForModule(moduleID,
                                         headerClangModuleDependencies);
      allDiscoveredHeaderDependencyClangModules.insert(
          headerClangModuleDependencies.begin(),
          headerClangModuleDependencies.end());
    }
  }
}

void ModuleDependencyScanner::resolveSwiftOverlayDependencies(
    ArrayRef<ModuleDependencyID> allSwiftModules,
    ModuleDependencyIDSetVector &allDiscoveredDependencies) {
  std::string batchOverlayQueryModuleName =
      "_" + DependencyCache.getMainModuleName().str() + "-OverlayDependencies";

  ModuleDependencyIDSetVector discoveredSwiftOverlays;
  for (const auto &moduleID : allSwiftModules) {
    // Do not re-consider the supplied dummy module's Swift overlays,
    // if it is included in this list then we have already done so.
    if (moduleID.ModuleName == batchOverlayQueryModuleName)
      continue;

    auto moduleDependencyInfo = DependencyCache.findKnownDependency(moduleID);
    if (!moduleDependencyInfo.getSwiftOverlayDependencies().empty()) {
      allDiscoveredDependencies.insert(
          moduleDependencyInfo.getSwiftOverlayDependencies().begin(),
          moduleDependencyInfo.getSwiftOverlayDependencies().end());
    } else {
      ModuleDependencyIDSetVector swiftOverlayDependencies;
      resolveSwiftOverlayDependenciesForModule(moduleID,
                                               swiftOverlayDependencies);
      discoveredSwiftOverlays.insert(swiftOverlayDependencies.begin(),
                                     swiftOverlayDependencies.end());
    }
  }

  if (discoveredSwiftOverlays.empty())
    return;

  auto batchOverlayQueryModuleID = ModuleDependencyID{
      batchOverlayQueryModuleName, ModuleDependencyKind::SwiftSource};
  auto batchOverlayQueryModuleInfo =
      ModuleDependencyInfo::forSwiftSourceModule();
  // For each additional Swift overlay dependency, ensure we perform a full scan
  // in case it itself has unresolved module dependencies.
  llvm::for_each(discoveredSwiftOverlays, [&](ModuleDependencyID modID) {
    batchOverlayQueryModuleInfo.addModuleImport(modID.ModuleName, false,
                                                AccessLevel::Public);
  });
  // Record the dummy main module's direct dependencies. The dummy query module
  // only directly depend on these newly discovered overlay modules.
  if (DependencyCache.findDependency(batchOverlayQueryModuleID))
    DependencyCache.updateDependency(batchOverlayQueryModuleID,
                                     batchOverlayQueryModuleInfo);
  else
    DependencyCache.recordDependency(batchOverlayQueryModuleName,
                                     batchOverlayQueryModuleInfo);

  ModuleDependencyIDSetVector allNewModules =
      resolveImportedModuleDependencies(batchOverlayQueryModuleID);
  // Remove the dummy module
  allNewModules.remove(batchOverlayQueryModuleID);
  DependencyCache.removeDependency(batchOverlayQueryModuleID);

  allDiscoveredDependencies.insert(allNewModules.begin(), allNewModules.end());
}

void ModuleDependencyScanner::resolveSwiftImportsForModule(
    const ModuleDependencyID &moduleID,
    ModuleDependencyIDSetVector &importedSwiftDependencies) {
  PrettyStackTraceStringAction trace("Resolving Swift imports of: ",
                                     moduleID.ModuleName);
  if (!isSwiftDependencyKind(moduleID.Kind))
    return;

  auto moduleDependencyInfo = DependencyCache.findKnownDependency(moduleID);
  llvm::StringMap<SwiftModuleScannerQueryResult> moduleLookupResult;
  std::mutex lookupResultLock;

  // A scanning task to query a module by-name. If the module already exists
  // in the cache, do nothing and return.
  auto scanForSwiftModuleDependency =
      [this, &lookupResultLock,
       &moduleLookupResult](Identifier moduleIdentifier, bool isTestable) {
        auto moduleDependencies = withDependencyScanningWorker(
            [moduleIdentifier,
             isTestable](ModuleDependencyScanningWorker *ScanningWorker) {
              return ScanningWorker->scanFilesystemForSwiftModuleDependency(
                  moduleIdentifier, isTestable);
            });
        {
          std::lock_guard<std::mutex> guard(lookupResultLock);
          moduleLookupResult.insert_or_assign(moduleIdentifier.str().str(),
                                              moduleDependencies);
        }
      };

  llvm::StringSet<> enquedIdentifiers;
  auto enqueIfNeeded = [&](const ScannerImportStatementInfo &importInfo) {
    // Avoid querying the underlying Clang module
    if (moduleID.ModuleName == importInfo.importIdentifier)
      return;
    // Avoid querying Swift module dependencies previously looked up
    if (DependencyCache.hasQueriedSwiftDependency(importInfo.importIdentifier))
      return;
    // If we have already enqued this module here, avoid doing it
    // again. For example, if there's an optional import with the
    // same identifier as a non-optional import
    if (!enquedIdentifiers.insert(importInfo.importIdentifier).second)
      return;

    ScanningThreadPool.async(
        scanForSwiftModuleDependency,
        getModuleImportIdentifier(importInfo.importIdentifier),
        moduleDependencyInfo.isTestableImport(importInfo.importIdentifier));
  };

  // Enque asynchronous lookup tasks
  for (const auto &dependsOn : moduleDependencyInfo.getModuleImports())
    enqueIfNeeded(dependsOn);
  for (const auto &dependsOn : moduleDependencyInfo.getOptionalModuleImports())
    enqueIfNeeded(dependsOn);

  ScanningThreadPool.wait();

  auto recordResolvedModuleImport =
      [this, &moduleLookupResult, &importedSwiftDependencies,
       moduleID](const ScannerImportStatementInfo &moduleImport) {
        if (moduleID.ModuleName == moduleImport.importIdentifier)
          return;
        auto lookupResult = moduleLookupResult[moduleImport.importIdentifier];

        // Query found module
        if (lookupResult.foundDependencyInfo) {
          DependencyCache.recordDependency(moduleImport.importIdentifier,
                                           *(lookupResult.foundDependencyInfo));
          importedSwiftDependencies.insert(
              {moduleImport.importIdentifier,
               lookupResult.foundDependencyInfo->getKind()});
          ScanDiagnosticReporter.diagnoseIncompatibleCandidates(
              moduleImport, lookupResult.incompatibleCandidates,
              /*moduleResolved=*/true, DependencyCache, std::nullopt);
          // Module was resolved from a cache
        } else if (auto cachedInfo = DependencyCache.findSwiftDependency(
                       moduleImport.importIdentifier))
          importedSwiftDependencies.insert(
              {moduleImport.importIdentifier, cachedInfo.value()->getKind()});
        else {
          ScanDiagnosticReporter.diagnoseIncompatibleCandidates(
              moduleImport, lookupResult.incompatibleCandidates,
              /*moduleResolved=*/false, DependencyCache, std::nullopt);
          DependencyCache
            .recordFailedSwiftDependencyLookup(moduleImport.importIdentifier);
        }
      };

  for (const auto &importInfo : moduleDependencyInfo.getModuleImports())
    recordResolvedModuleImport(importInfo);
  for (const auto &importInfo : moduleDependencyInfo.getOptionalModuleImports())
    recordResolvedModuleImport(importInfo);

  // Resolve the dependency info with Swift dependency module information.
  DependencyCache.setImportedSwiftDependencies(
      moduleID, importedSwiftDependencies.getArrayRef());
}

void ModuleDependencyScanner::resolveHeaderDependenciesForModule(
    const ModuleDependencyID &moduleID,
    ModuleDependencyIDSetVector &headerClangModuleDependencies) {
  PrettyStackTraceStringAction trace(
      "Resolving header dependencies of Swift module", moduleID.ModuleName);
  std::vector<std::string> allClangModules;
  auto moduleDependencyInfo = DependencyCache.findKnownDependency(moduleID);

  bool isTextualModuleWithABridgingHeader =
      moduleDependencyInfo.isTextualSwiftModule() &&
      moduleDependencyInfo.getBridgingHeader();
  bool isBinaryModuleWithHeaderInput =
      moduleDependencyInfo.isSwiftBinaryModule() &&
      !moduleDependencyInfo.getAsSwiftBinaryModule()->headerImport.empty();

  if (!isTextualModuleWithABridgingHeader && !isBinaryModuleWithHeaderInput)
    return;

  std::optional<std::string> headerPath;
  std::unique_ptr<llvm::MemoryBuffer> sourceBuffer;
  std::optional<llvm::MemoryBufferRef> sourceBufferRef;

  auto extractHeaderContent =
      [&](const SwiftBinaryModuleDependencyStorage &binaryMod)
      -> std::unique_ptr<llvm::MemoryBuffer> {
    auto header =
        ReversePrefixMapping
            ? ReversePrefixMapping->mapToString(binaryMod.headerImport)
            : binaryMod.headerImport;
    // Check to see if the header input exists on disk.
    auto FS = ScanASTContext.SourceMgr.getFileSystem();
    if (FS->exists(header))
      return nullptr;

    auto moduleBuf = FS->getBufferForFile(binaryMod.compiledModulePath);
    if (!moduleBuf)
      return nullptr;

    return extractEmbeddedBridgingHeaderContent(std::move(*moduleBuf), header,
                                                ScanASTContext);
  };

  if (isBinaryModuleWithHeaderInput) {
    auto &binaryMod = *moduleDependencyInfo.getAsSwiftBinaryModule();
    if (auto embeddedHeader = extractHeaderContent(binaryMod)) {
      sourceBuffer = std::move(embeddedHeader);
      sourceBufferRef = sourceBuffer->getMemBufferRef();
    } else
      headerPath = binaryMod.headerImport;
  } else
    headerPath = *moduleDependencyInfo.getBridgingHeader();

  withDependencyScanningWorker(
      [&](ModuleDependencyScanningWorker *ScanningWorker) {
        std::vector<std::string> headerFileInputs;
        std::optional<std::string> includeTreeID;
        std::vector<std::string> bridgingHeaderCommandLine;
        std::vector<std::string> visibleClangModules;
        auto lookupModuleOutput = [this](const auto &cd, auto mok) -> auto {
          return clangModuleOutputPathLookup(cd, mok);
        };
        auto headerScanResult =
            ScanningWorker->scanHeaderDependenciesOfSwiftModule(
                moduleID, headerPath, sourceBufferRef, lookupModuleOutput,
                DependencyCache.getAlreadySeenClangModules());

        if (headerScanResult) {
          // Record module dependencies for each new module we found.
          DependencyCache.recordClangDependencies(
              headerScanResult->ModuleGraph, ScanASTContext.Diags,
              [this](auto &clangDep) {
                return bridgeClangModuleDependency(clangDep);
              });
          llvm::copy(headerScanResult->FileDeps,
                     std::back_inserter(headerFileInputs));
          filterClangSystemVFSOverlay(headerFileInputs,
                                      ScanASTContext.SearchPathOpts);
          auto bridgedDependencyIDs = llvm::map_range(
              headerScanResult->ClangModuleDeps, [](auto &input) {
                return ModuleDependencyID{input.ModuleName,
                                          ModuleDependencyKind::Clang};
              });
          headerClangModuleDependencies.insert(bridgedDependencyIDs.begin(),
                                               bridgedDependencyIDs.end());

          auto targetModuleInfo = DependencyCache.findKnownDependency(moduleID);
          if (targetModuleInfo.isTextualSwiftModule()) {
            if (auto TreeID = headerScanResult->IncludeTreeID)
              includeTreeID = TreeID;
            ClangImporter::getBridgingHeaderOptions(
                ScanASTContext, *headerScanResult, bridgingHeaderCommandLine);
          }

          // Record direct header Clang dependencies
          moduleDependencyInfo.setHeaderClangDependencies(
              headerClangModuleDependencies.getArrayRef());
          // Record include Tree ID
          if (includeTreeID)
            moduleDependencyInfo.addBridgingHeaderIncludeTree(*includeTreeID);
          // Record the bridging header command line
          if (isTextualModuleWithABridgingHeader)
            moduleDependencyInfo.updateBridgingHeaderCommandLine(
                bridgingHeaderCommandLine);
          moduleDependencyInfo.setHeaderSourceFiles(headerFileInputs);
          // Update the set of visible Clang modules
          moduleDependencyInfo.setHeaderVisibleClangModules(
              headerScanResult->VisibleModules);
          // Update the dependency in the cache
          DependencyCache.updateDependency(moduleID, moduleDependencyInfo);
        } else {
          // Failure to scan header
        }
        return true;
      });
}

void ModuleDependencyScanner::resolveSwiftOverlayDependenciesForModule(
    const ModuleDependencyID &moduleID,
    ModuleDependencyIDSetVector &swiftOverlayDependencies) {
  PrettyStackTraceStringAction trace(
      "Resolving Swift Overlay dependencies of module", moduleID.ModuleName);
  auto visibleClangDependencies =
      DependencyCache.getAllVisibleClangModules(moduleID);

  llvm::StringMap<SwiftModuleScannerQueryResult> swiftOverlayLookupResult;
  std::mutex lookupResultLock;

  // A scanning task to query a Swift module by-name. If the module already
  // exists in the cache, do nothing and return.
  auto scanForSwiftDependency =
      [this, &lookupResultLock,
       &swiftOverlayLookupResult](Identifier moduleIdentifier) {
        auto moduleDependencies = withDependencyScanningWorker(
            [moduleIdentifier](ModuleDependencyScanningWorker *ScanningWorker) {
              return ScanningWorker->scanFilesystemForSwiftModuleDependency(
                  moduleIdentifier, /* isTestableImport */ false);
            });
        {
          std::lock_guard<std::mutex> guard(lookupResultLock);
          swiftOverlayLookupResult.insert_or_assign(moduleIdentifier.str(),
                                                    moduleDependencies);
        }
      };

  // Enque asynchronous lookup tasks
  for (const auto &clangDep : visibleClangDependencies) {
    auto clangDepName = clangDep.getKey().str();
    // Avoid Swift overlay lookup for the underlying clang module of a known
    // Swift module. i.e. When computing set of Swift Overlay dependencies
    // for module 'A', which depends on a Clang module 'A', ensure we don't
    // lookup Swift module 'A' itself here.
    if (clangDepName == moduleID.ModuleName)
      continue;
    // Avoid querying Swift module dependencies previously looked up
    if (DependencyCache.hasQueriedSwiftDependency(clangDepName))
      continue;
    ScanningThreadPool.async(scanForSwiftDependency,
                             getModuleImportIdentifier(clangDepName));
  }
  ScanningThreadPool.wait();

  // Aggregate both previously-cached and freshly-scanned module results
  auto recordResult = [this, &swiftOverlayLookupResult,
                       &swiftOverlayDependencies,
                       moduleID](const std::string &moduleName) {
    auto lookupResult = swiftOverlayLookupResult[moduleName];
    if (moduleName != moduleID.ModuleName) {

      // Query found module
      if (lookupResult.foundDependencyInfo) {
        DependencyCache.recordDependency(moduleName,
                                         *(lookupResult.foundDependencyInfo));
        swiftOverlayDependencies.insert(
            {moduleName, lookupResult.foundDependencyInfo->getKind()});
        ScanDiagnosticReporter.diagnoseIncompatibleCandidates(
            ScannerImportStatementInfo(moduleName),
            lookupResult.incompatibleCandidates, /*moduleResolved=*/true,
            DependencyCache, std::nullopt);
        // Module was resolved from a cache
      } else if (auto cachedInfo =
                     DependencyCache.findSwiftDependency(moduleName))
        swiftOverlayDependencies.insert(
            {moduleName, cachedInfo.value()->getKind()});
      else
        ScanDiagnosticReporter.diagnoseIncompatibleCandidates(
            ScannerImportStatementInfo(moduleName),
            lookupResult.incompatibleCandidates, /*moduleResolved=*/false,
            DependencyCache, std::nullopt);
    }
  };
  for (const auto &clangDep : visibleClangDependencies)
    recordResult(clangDep.getKey().str());

  // C++ Interop requires additional handling
  bool lookupCxxStdLibOverlay =
      ScanCompilerInvocation.getLangOptions().EnableCXXInterop;
  if (lookupCxxStdLibOverlay &&
      moduleID.Kind == ModuleDependencyKind::SwiftInterface) {
    const auto &moduleInfo = DependencyCache.findKnownDependency(moduleID);
    const auto commandLine = moduleInfo.getCommandline();
    // If the textual interface was built without C++ interop, do not query
    // the C++ Standard Library Swift overlay for its compilation.
    if (llvm::find(commandLine, "-formal-cxx-interoperability-mode=off") !=
        commandLine.end())
      lookupCxxStdLibOverlay = false;
  } else if (lookupCxxStdLibOverlay &&
             moduleID.Kind == ModuleDependencyKind::SwiftBinary) {
    const auto &moduleDetails =
      DependencyCache.findKnownDependency(moduleID).getAsSwiftBinaryModule();
    // If the binary module was built without C++ interop, do not query
    // the C++ Standard Library Swift overlay.
    if (!moduleDetails->isBuiltWithCxxInterop)
      lookupCxxStdLibOverlay = false;
  }

  // FIXME: We always declare the 'Darwin' module as formally having been built
  // without C++Interop, for compatibility with prior versions. Once we are certain
  // that we are only building against modules built with support of
  // '-formal-cxx-interoperability-mode', this hard-coded check should be removed.
  if (lookupCxxStdLibOverlay && moduleID.ModuleName == "Darwin")
    lookupCxxStdLibOverlay = false;

  if (lookupCxxStdLibOverlay) {
    for (const auto &clangDepNameEntry : visibleClangDependencies) {
      auto clangDepName = clangDepNameEntry.getKey().str();

      // If this Clang module is a part of the C++ stdlib, and we haven't
      // loaded the overlay for it so far, it is a split libc++ module (e.g.
      // std_vector). Load the CxxStdlib overlay explicitly.
      const auto &clangDepInfo =
        DependencyCache.findDependency(clangDepName,
                                       ModuleDependencyKind::Clang)
              .value()
              ->getAsClangModule();
      if (importer::isCxxStdModule(clangDepName, clangDepInfo->IsSystem) &&
          !swiftOverlayDependencies.contains(
              {clangDepName, ModuleDependencyKind::SwiftInterface}) &&
          !swiftOverlayDependencies.contains(
              {clangDepName, ModuleDependencyKind::SwiftBinary})) {
        scanForSwiftDependency(
            getModuleImportIdentifier(ScanASTContext.Id_CxxStdlib.str()));
        recordResult(ScanASTContext.Id_CxxStdlib.str().str());
        break;
      }
    }
  }

  // Resolve the dependency info with Swift overlay dependency module
  // information.
  DependencyCache.setSwiftOverlayDependencies(
      moduleID, swiftOverlayDependencies.getArrayRef());
}

void ModuleDependencyScanner::resolveCrossImportOverlayDependencies(
    llvm::function_ref<void(ModuleDependencyID)> action) {
  // Modules explicitly imported. Only these can be secondary module.
  llvm::SetVector<Identifier> newOverlays;
  std::set<std::pair<std::string, std::string>> overlayFiles;
  discoverCrossImportOverlayFiles(DependencyCache, ScanASTContext, newOverlays,
                                  overlayFiles);

  auto mainModuleID = ModuleDependencyID{DependencyCache.getMainModuleName().str(),
                                         ModuleDependencyKind::SwiftSource};

  // Update the command-line on the main module to disable implicit
  // cross-import overlay search.
  auto mainModuleInfo = DependencyCache.findKnownDependency(mainModuleID);
  std::vector<std::string> cmdCopy = mainModuleInfo.getCommandline();
  cmdCopy.push_back("-disable-cross-import-overlay-search");
  for (auto &entry : overlayFiles) {
    mainModuleInfo.addAuxiliaryFile(entry.second);
    cmdCopy.push_back("-swift-module-cross-import");
    cmdCopy.push_back(entry.first);
    auto overlayPath = remapPath(entry.second);
    cmdCopy.push_back(overlayPath);
  }
  mainModuleInfo.updateCommandLine(cmdCopy);
  DependencyCache.updateDependency(mainModuleID, mainModuleInfo);

  // No new cross-import overlays are found, return.
  if (newOverlays.empty())
    return;

  // Construct a dummy main to resolve the newly discovered cross import
  // overlays.
  std::string batchCrossImportQueryModuleName =
      "_" + DependencyCache.getMainModuleName().str() + "-CrossImportOverlays";
  auto queryModuleID = ModuleDependencyID{batchCrossImportQueryModuleName,
                                        ModuleDependencyKind::SwiftSource};
  auto queryModuleInfo = ModuleDependencyInfo::forSwiftSourceModule();
  llvm::for_each(
      newOverlays, [&](Identifier modName) {
        queryModuleInfo.addModuleImport(
            modName.str(),
            /* isExported */ false,
            // TODO: What is the right access level for a cross-import overlay?
            AccessLevel::Public);
      });

  // Record the dummy query module's direct dependencies. The dummy query module
  // only directly depend on these newly discovered overlay modules.
  if (DependencyCache.findDependency(queryModuleID))
    DependencyCache.updateDependency(queryModuleID, queryModuleInfo);
  else
    DependencyCache.recordDependency(batchCrossImportQueryModuleName,
                                     queryModuleInfo);

  ModuleDependencyIDSetVector allModules =
      resolveImportedModuleDependencies(queryModuleID);

  // Update main module's dependencies to include these new overlays.
  DependencyCache.setCrossImportOverlayDependencies(
      mainModuleID, DependencyCache.getAllDependencies(queryModuleID));
  DependencyCache.removeDependency(queryModuleID);

  // Report any discovered modules to the clients, which include all overlays
  // and their dependencies.
  std::for_each(/* +1 to exclude dummy main*/ allModules.begin() + 1,
                allModules.end(), action);
}

llvm::Error ModuleDependencyScanner::performBridgingHeaderChaining(
    const ModuleDependencyID &rootModuleID,
    ModuleDependencyIDSetVector &allModules) {
  if (rootModuleID.Kind != ModuleDependencyKind::SwiftSource)
    return llvm::Error::success();

  llvm::SmallString<256> chainedHeaderBuffer;
  llvm::raw_svector_ostream outOS(chainedHeaderBuffer);

  auto FS = ScanASTContext.SourceMgr.getFileSystem();

  llvm::StringSet<> SeenBridgingHeader;

  // Chaining bridging header together. If the header can be found in file
  // system, chain the header by include the file directly. Otherwise, directly
  // importing the preprocessed file content. If prefix mapping is used,
  // including the prefix mapped path because clang dependency scanner knows how
  // to remap the path to look for the actual file.
  auto chainBridgingHeader = [&](StringRef moduleName, StringRef headerPath,
                                 StringRef binaryModulePath) -> llvm::Error {
    // Ideally, the check can be done in dependency scanner via `__has_include`
    // but that will return error if the path returns permission error. Since
    // this is a hard-coded path from upstream binary module, thus user can't
    // workaround it. Do the check when generating the header using a reverse
    // prefix mapping.
    std::string lookupPath = ReversePrefixMapping
                                 ? ReversePrefixMapping->mapToString(headerPath)
                                 : headerPath.str();

    // Check to see if the bridging header has been included before. This is a
    // workaround for legacy code that uses the same bridging header (without
    // header guard) for multiple modules and they are depending on each other.
    if (!SeenBridgingHeader.insert(lookupPath).second)
      return llvm::Error::success();

    // Use openFileForRead to check if file can be open (with permission).
    if (FS->openFileForRead(lookupPath)) {
      outOS << "#include \"" << remapPath(headerPath) << "\"\n";
      return llvm::Error::success();
    }

    if (binaryModulePath.empty())
      return llvm::createStringError(
          "No fallback binary module for bridging header in module " +
          moduleName);

    // Extract the embedded bridging header
    auto moduleBuf = FS->getBufferForFile(binaryModulePath);
    if (!moduleBuf)
      return llvm::errorCodeToError(moduleBuf.getError());

    auto content = extractEmbeddedBridgingHeaderContent(
        std::move(*moduleBuf), /*headerPath=*/"", ScanASTContext);
    if (!content)
      return llvm::createStringError("can't load embedded header from " +
                                     binaryModulePath);

    outOS << "# 1 \"<module-" << moduleName
          << "-embedded-bridging-header>\" 1\n";
    outOS << content->getBuffer() << "\n";

    return llvm::Error::success();
  };

  // Iterate through all the modules and collect all the bridging header
  // and chain them into a single file. The allModules list is in the order of
  // discover, thus providing stable ordering for a deterministic generated
  // buffer.
  for (const auto &moduleID : allModules) {
    if (moduleID.Kind != ModuleDependencyKind::SwiftBinary)
      continue;

    auto moduleDependencyInfo = DependencyCache.findKnownDependency(moduleID);
    if (auto *binaryMod = moduleDependencyInfo.getAsSwiftBinaryModule()) {
      if (binaryMod->headerImport.empty())
        continue;

      if (auto E =
              chainBridgingHeader(moduleID.ModuleName, binaryMod->headerImport,
                                  binaryMod->compiledModulePath))
        return E;
    }
  }

  // Handle bridging header in main module.
  auto mainModuleDeps = DependencyCache.findKnownDependency(rootModuleID);
  auto *mainModule = mainModuleDeps.getAsSwiftSourceModule();
  assert(mainModule && "expect main module to be a swift source module");
  std::unique_ptr<llvm::MemoryBuffer> sourceBuffer;
  bool needChainedHeader = !chainedHeaderBuffer.empty();
  if (!needChainedHeader) {
    // There is no bridging header chained from dependencies.
    // If main module also has no bridging header, ther is nothing to scan.
    if (!mainModule->textualModuleDetails.bridgingHeaderFile)
      return llvm::Error::success();

    // Otherwise, there is no chaining needed. Just use the bridging header from
    // main module.
    if (auto headerBuffer = FS->getBufferForFile(
            *mainModule->textualModuleDetails.bridgingHeaderFile))
      sourceBuffer = std::move(*headerBuffer);
    else
      return llvm::errorCodeToError(headerBuffer.getError());
  } else {
    // There are bridging header needed to be chained. Append the bridging
    // header from main module if needed and create use a new source buffer.
    if (mainModule->textualModuleDetails.bridgingHeaderFile) {
      if (auto E = chainBridgingHeader(
              rootModuleID.ModuleName,
              *mainModule->textualModuleDetails.bridgingHeaderFile, ""))
        return E;
    }

    SmallString<256> outputPath(
        ScanCompilerInvocation.getFrontendOptions().ScannerOutputDir);

    if (outputPath.empty())
      outputPath = "/<compiler-generated>";

    // Use the hash of the file content to differentiate the chained header.
    auto fileHash =
        llvm::toString(llvm::APInt(64, llvm::hash_value(chainedHeaderBuffer)),
                       36, /*Signed=*/false);
    llvm::sys::path::append(
        outputPath, ScanCompilerInvocation.getFrontendOptions().ModuleName +
                        "-" + fileHash + "-ChainedBridgingHeader.h");

    if (ScanCompilerInvocation.getFrontendOptions().WriteScannerOutput) {
      llvm::vfs::OnDiskOutputBackend outputBackend;
      auto outFile = outputBackend.createFile(outputPath);
      if (!outFile)
        return outFile.takeError();
      *outFile << chainedHeaderBuffer;
      if (auto err = outFile->keep())
        return err;
    }

    sourceBuffer =
        llvm::MemoryBuffer::getMemBufferCopy(chainedHeaderBuffer, outputPath);
  }

  // Scan and update the main module dependency.
  ModuleDependencyIDSetVector headerClangModuleDependencies;
  std::optional<std::string> includeTreeID;
  auto err = withDependencyScanningWorker(
      [&](ModuleDependencyScanningWorker *ScanningWorker) -> llvm::Error {
        std::vector<std::string> headerFileInputs;
        std::vector<std::string> bridgingHeaderCommandLine;
        std::vector<std::string> visibleClangModules;
        auto lookupModuleOutput = [this](const auto &cd, auto mok) -> auto {
          return clangModuleOutputPathLookup(cd, mok);
        };
        auto headerScanResult =
            ScanningWorker->scanHeaderDependenciesOfSwiftModule(
                rootModuleID, /*headerPath=*/std::nullopt,
                sourceBuffer->getMemBufferRef(), lookupModuleOutput,
                DependencyCache.getAlreadySeenClangModules());

        if (!headerScanResult)
          return llvm::createStringError(
              "failed to scan generated bridging header " +
              sourceBuffer->getBufferIdentifier());

        // Record module dependencies for each new module we found.
        DependencyCache.recordClangDependencies(
            headerScanResult->ModuleGraph, ScanASTContext.Diags,
            [this](auto &clangDep) {
              return bridgeClangModuleDependency(clangDep);
            });
        llvm::copy(headerScanResult->FileDeps,
                   std::back_inserter(headerFileInputs));
        filterClangSystemVFSOverlay(headerFileInputs,
                                    ScanASTContext.SearchPathOpts);
        auto bridgedDependencyIDs =
            llvm::map_range(headerScanResult->ClangModuleDeps, [](auto &input) {
              return ModuleDependencyID{input.ModuleName,
                                        ModuleDependencyKind::Clang};
            });
        headerClangModuleDependencies.insert(bridgedDependencyIDs.begin(),
                                             bridgedDependencyIDs.end());

        // Update visible module set
        if (auto TreeID = headerScanResult->IncludeTreeID)
          includeTreeID = TreeID;
        ClangImporter::getBridgingHeaderOptions(
            ScanASTContext, *headerScanResult, bridgingHeaderCommandLine);

        DependencyCache.setHeaderClangDependencies(
            rootModuleID, headerClangModuleDependencies.getArrayRef());
        // Record include Tree ID
        if (includeTreeID) {
          // Save the old include tree ID inside the CAS for lookup. Old include
          // tree can be used to create embedded header for the original
          // bridging header.
          if (auto embeddedHeaderIncludeTree =
                  mainModuleDeps.getBridgingHeaderIncludeTree()) {
            if (auto err = ScanningWorker->createCacheKeyForEmbeddedHeader(
                    *embeddedHeaderIncludeTree, *includeTreeID))
              return err;
          }
          mainModuleDeps.addBridgingHeaderIncludeTree(*includeTreeID);
        }
        mainModuleDeps.updateBridgingHeaderCommandLine(
            bridgingHeaderCommandLine);
        if (needChainedHeader) {
          // As only the chained bridging header is scanned, the dependency will
          // not include the original bridging header passed by user. Fixup the
          // headerFileInputs to include original bridging header and not
          // include the generated header so build system can correctly computes
          // the dependencies.
          auto generated =
              llvm::find(headerFileInputs, sourceBuffer->getBufferIdentifier());
          if (generated != headerFileInputs.end()) {
            if (mainModule->textualModuleDetails.bridgingHeaderFile)
              *generated = *mainModule->textualModuleDetails.bridgingHeaderFile;
            else
              headerFileInputs.erase(generated);
          }
        }
        mainModuleDeps.setHeaderSourceFiles(headerFileInputs);
        if (needChainedHeader)
          mainModuleDeps.setChainedBridgingHeaderBuffer(
              sourceBuffer->getBufferIdentifier(), sourceBuffer->getBuffer());
        // Update the set of visible Clang modules
        mainModuleDeps.setHeaderVisibleClangModules(
            headerScanResult->VisibleModules);
        // Update the dependency in the cache
        DependencyCache.updateDependency(rootModuleID, mainModuleDeps);
        return llvm::Error::success();
      });

  if (err)
    return err;

  DependencyCache.setHeaderClangDependencies(
      rootModuleID, headerClangModuleDependencies.getArrayRef());

  llvm::for_each(
      headerClangModuleDependencies,
      [&allModules](const ModuleDependencyID &dep) { allModules.insert(dep); });

  return llvm::Error::success();
}

std::string ModuleDependencyScanner::remapPath(StringRef Path) const {
  if (!PrefixMapper)
    return Path.str();
  return PrefixMapper->mapToString(Path);
}

std::optional<SwiftDependencyTracker>
ModuleDependencyScanner::createSwiftDependencyTracker(
    const CompilerInvocation &CI) {
  if (!CAS)
    return std::nullopt;

  // Files referenced by cc1 args that the Clang driver implicitly injects
  // (e.g. sanitizer ignorelists for `-fsanitize=...`) live on the parsed
  // Clang invocation and must be added to the CAS input tree.
  const auto &clangLangOpts =
      ScanASTContext.getClangModuleLoader()->getClangInstance().getLangOpts();
  return SwiftDependencyTracker(CAS, PrefixMapper.get(), CI,
                                clangLangOpts.NoSanitizeFiles);
}

LibraryLevel swift::libraryLevelFromPath(StringRef modulePath,
                                         StringRef sdkPath,
                                         const llvm::Triple &target) {
  if (!target.isOSDarwin())
    return LibraryLevel::API;

  namespace path = llvm::sys::path;

  auto hasSDKPrefix = [&](const Twine &a, const Twine &b = "",
                          const Twine &c = "", const Twine &d = "",
                          const Twine &e = "") -> bool {
    SmallString<128> prefix(sdkPath);
    path::append(prefix, a, b, c, d);
    path::append(prefix, e);
    return modulePath.starts_with(prefix);
  };

  if (hasSDKPrefix("AppleInternal", "Library", "Frameworks") ||
      hasSDKPrefix("System", "Library", "PrivateFrameworks") ||
      hasSDKPrefix("System", "iOSSupport", "System", "Library",
                   "PrivateFrameworks") ||
      hasSDKPrefix("usr", "local", "include"))
    return LibraryLevel::SPI;

  return LibraryLevel::API;
}

ModuleDependencyInfo ModuleDependencyScanner::bridgeClangModuleDependency(
    const clang::dependencies::ModuleDeps &clangModuleDep) {
  // File dependencies for this module.
  std::vector<std::string> fileDeps;
  clangModuleDep.forEachFileDep(
      [&fileDeps](StringRef fileDep) { fileDeps.emplace_back(fileDep); });

  std::vector<std::string> swiftArgs;
  auto addClangArg = [&](Twine arg) {
    swiftArgs.push_back("-Xcc");
    swiftArgs.push_back(arg.str());
  };

  // We are using Swift frontend mode.
  swiftArgs.push_back("-frontend");

  // Swift frontend action: -emit-pcm
  swiftArgs.push_back("-emit-pcm");
  swiftArgs.push_back("-module-name");
  swiftArgs.push_back(clangModuleDep.ID.ModuleName);

  auto pcmPath = clangModuleOutputPathLookup(
      clangModuleDep,
      clang::dependencies::ModuleOutputKind::ModuleFile);
  swiftArgs.push_back("-o");
  swiftArgs.push_back(pcmPath);

  // Ensure that the resulting PCM build invocation uses Clang frontend
  // directly
  swiftArgs.push_back("-direct-clang-cc1-module-build");

  // Swift frontend option for input file path (Foo.modulemap).
  swiftArgs.push_back(remapPath(clangModuleDep.ClangModuleMapFile));

  auto invocation = clangModuleDep.getUnderlyingCompilerInvocation();
  // Clear some options from clang scanner.
  invocation.getMutFrontendOpts().ModuleCacheKeys.clear();
  invocation.getMutFrontendOpts().PathPrefixMappings.clear();
  invocation.getMutFrontendOpts().OutputFile.clear();

  // Reset CASOptions since that should be coming from swift.
  invocation.getMutCASOpts() = clang::CASOptions();
  invocation.getMutFrontendOpts().CASIncludeTreeID.clear();

  // Enable C++ interop so the PCM build writes the same Swift lookup tables as
  // the scan's importer and injects the libstdc++ module map.
  if (ScanASTContext.LangOpts.EnableCXXInterop)
    swiftArgs.push_back("-cxx-interoperability-mode=default");

  if (!ScanASTContext.CASOpts.EnableCaching) {
    auto &overlayFiles = invocation.getMutHeaderSearchOpts().VFSOverlayFiles;
    filterClangSystemVFSOverlay(overlayFiles, ScanASTContext.SearchPathOpts);

    // FIXME: workaround for rdar://105684525: find the -ivfsoverlay option
    // from clang scanner and pass to swift.
    for (auto overlay : overlayFiles) {
      swiftArgs.push_back("-vfsoverlay");
      swiftArgs.push_back(overlay);
    }

    // <clang-imported-headers-vfs-overlay.yaml> is in-memory only and was
    // just filtered out, so a direct-cc1 -emit-pcm job must reconstruct it by
    // running the Clang driver. Forward the scan's search-path options when
    // VFS files were injected.
    auto *clangImporter =
        static_cast<ClangImporter *>(ScanASTContext.getClangModuleLoader());
    const auto &fileMapping = clangImporter->getClangFileMapping();
    if (!fileMapping.redirectedFiles.empty() ||
        !fileMapping.overridenFiles.empty()) {
      const auto &searchPathOpts = ScanASTContext.SearchPathOpts;
      auto forwardOption = [&](StringRef option,
                               std::optional<StringRef> value) {
        if (!value)
          return;
        swiftArgs.push_back(option.str());
        swiftArgs.push_back(value->str());
      };
      forwardOption("-sysroot", searchPathOpts.getSysRoot());
      forwardOption("-windows-sdk-root", searchPathOpts.getWinSDKRoot());
      forwardOption("-windows-sdk-version", searchPathOpts.getWinSDKVersion());
      forwardOption("-visualc-tools-root", searchPathOpts.getVCToolsRoot());
      forwardOption("-visualc-tools-version",
                    searchPathOpts.getVCToolsVersion());
      if (!searchPathOpts.RuntimeResourcePath.empty())
        forwardOption("-resource-dir", searchPathOpts.RuntimeResourcePath);
    }
  }

  // Pass the -sdk flag to make the system header VFS overlay finable
  // for the -direct-clang-cc1-module-build emit-pcm command on Windows.
  StringRef SDKPath = ScanASTContext.SearchPathOpts.getSDKPath();
  if (!SDKPath.empty()) {
    swiftArgs.push_back("-sdk");
    swiftArgs.push_back(SDKPath.str());
  }

  // Pass the -target flag so the Swift frontend uses the correct target
  // triple for the -direct-clang-cc1-module-build action.
  swiftArgs.push_back("-target");
  swiftArgs.push_back(ScanASTContext.LangOpts.Target.str());

  // If the scanner was invoked with -clang-target, forward it so the
  // frontend can distinguish the Clang target from the Swift target
  // (e.g. zippered Mac Catalyst builds).
  if (ScanASTContext.LangOpts.ClangTarget.has_value()) {
    swiftArgs.push_back("-clang-target");
    swiftArgs.push_back(ScanASTContext.LangOpts.ClangTarget->str());
  }

  // Add args reported by the scanner.
  auto clangArgs = invocation.getCC1CommandLine();
  llvm::for_each(clangArgs, addClangArg);

  std::string IncludeTree =
      clangModuleDep.IncludeTreeID ? *clangModuleDep.IncludeTreeID : "";

  ScanASTContext.CASOpts.enumerateCASConfigurationFlags(
      [&](StringRef Arg) { swiftArgs.push_back(Arg.str()); });

  if (!IncludeTree.empty()) {
    swiftArgs.push_back("-clang-include-tree-root");
    swiftArgs.push_back(IncludeTree);
  }
  std::string mappedPCMPath = remapPath(pcmPath);

  std::vector<LinkLibrary> LinkLibraries;
  for (const auto &ll : clangModuleDep.LinkLibraries)
    LinkLibraries.emplace_back(ll.Library,
                               ll.IsFramework ? LibraryKind::Framework
                                              : LibraryKind::Library,
                               /*static=*/false);

  // Module-level dependencies.
  llvm::StringSet<> alreadyAddedModules;
  auto bridgedDependencyInfo = ModuleDependencyInfo::forClangModule(
      pcmPath, mappedPCMPath, clangModuleDep.ClangModuleMapFile,
      clangModuleDep.ID.ContextHash, swiftArgs, fileDeps,
      clangModuleDep.DirectoryDeps, LinkLibraries, IncludeTree,
      /*module-cache-key*/ "", clangModuleDep.IsSystem);
  bridgedDependencyInfo.setLibraryLevel(
      clangModuleDep.ModuleMapIsPrivate
          ? LibraryLevel::SPI
          : libraryLevelFromPath(clangModuleDep.ClangModuleMapFile,
                                 ScanASTContext.SearchPathOpts.getSDKPath(),
                                 ScanASTContext.LangOpts.Target));

  std::vector<ModuleDependencyID> directDependencyIDs;
  for (const auto &moduleName : clangModuleDep.ClangModuleDeps) {
    // FIXME: This assumes, conservatively, that all Clang module imports
    // are exported. We need to fix this once the clang scanner gains the
    // appropriate API to query this.
    bridgedDependencyInfo.addModuleImport(
        moduleName.ModuleName, /* isExported */ true, AccessLevel::Public,
        &alreadyAddedModules);
    // It is safe to assume that all dependencies of a Clang module are Clang
    // modules.
    directDependencyIDs.push_back(
        {moduleName.ModuleName, ModuleDependencyKind::Clang});
  }
  bridgedDependencyInfo.setImportedClangDependencies(directDependencyIDs);
  return bridgedDependencyInfo;
}

void DependencyScannerDiagnosticReporter::diagnoseModuleNotFoundFailure(
    const ScannerImportStatementInfo &moduleImport,
    const ModuleDependenciesCache &cache,
    std::optional<ModuleDependencyID> dependencyOf,
    std::optional<std::pair<ModuleDependencyID, std::string>>
        resolvingSerializedSearchPath,
    std::optional<
        std::vector<SwiftModuleScannerQueryResult::IncompatibleCandidate>>
        foundIncompatibleCandidates) {
  // Do not report the same failure multiple times. This can
  // happen, for example, when we first report that a valid Swift module is
  // missing and then look it up again as a Swift overlay of its underlying
  // Clang module.
  if (ReportedMissing.find(moduleImport.importIdentifier) !=
      ReportedMissing.end())
    return;

  SourceLoc importLoc = SourceLoc();
  if (!moduleImport.importLocations.empty()) {
    auto locInfo = moduleImport.importLocations[0];
    importLoc = Diagnostics.SourceMgr.getLocFromExternalSource(
        locInfo.bufferIdentifier, locInfo.lineNumber, locInfo.columnNumber);
  }

  // Emit the top-level error diagnostic, which is one of 3 possibilities:
  // 1. Module dependency can not be found but could be resolved if using search
  // paths serialized into some binary Swift module dependency
  //
  // 2. Swift Module dependency can not be found but we did find binary Swift
  // module candidates for this module which are not compatible with current
  // compilation
  //
  // 3. All other generic "module not found" cases
  if (resolvingSerializedSearchPath) {
    Diagnostics.diagnose(
        importLoc,
        diag::dependency_scan_module_not_found_on_specified_search_paths,
        moduleImport.importIdentifier);
    Diagnostics.diagnose(importLoc, diag::inherited_search_path_resolves_module,
                         moduleImport.importIdentifier,
                         resolvingSerializedSearchPath->first.ModuleName,
                         resolvingSerializedSearchPath->second);
  } else if (foundIncompatibleCandidates) {
    Diagnostics.diagnose(
        importLoc, diag::dependency_scan_compatible_swift_module_not_found,
        moduleImport.importIdentifier);
    for (const auto &candidate : *foundIncompatibleCandidates)
      Diagnostics.diagnose(importLoc,
                           diag::dependency_scan_incompatible_module_found,
                           candidate.path, candidate.incompatibilityReason);
  } else
    Diagnostics.diagnose(importLoc, diag::dependency_scan_module_not_found,
                         moduleImport.importIdentifier);

  // Emit notes for every link in the dependency chain from the root
  // module-under-scan to the module whose import failed to resolve.
  if (dependencyOf.has_value()) {
    auto path = findPathToDependency(dependencyOf.value(), cache);
    // We may fail to construct a path in some cases, such as a Swift overlay of
    // a Clang module dependnecy.
    if (path.empty())
      path = {dependencyOf.value()};

    for (auto it = path.rbegin(), end = path.rend(); it != end; ++it) {
      const auto &entry = *it;
      auto optionalEntryNode = cache.findDependency(entry);
      assert(optionalEntryNode.has_value());
      auto entryNode = optionalEntryNode.value();
      std::string moduleFilePath = "";
      bool isClang = false;
      switch (entryNode->getKind()) {
      case swift::ModuleDependencyKind::SwiftSource:
        Diagnostics.diagnose(importLoc,
                             diag::dependency_as_imported_by_main_module,
                             entry.ModuleName);
        continue;
      case swift::ModuleDependencyKind::SwiftInterface:
        moduleFilePath =
            entryNode->getAsSwiftInterfaceModule()->swiftInterfaceFile;
        break;
      case swift::ModuleDependencyKind::SwiftBinary:
        moduleFilePath =
            entryNode->getAsSwiftBinaryModule()->compiledModulePath;
        break;
      case swift::ModuleDependencyKind::Clang:
        moduleFilePath = entryNode->getAsClangModule()->moduleMapFile;
        isClang = true;
        break;
      default:
        llvm_unreachable("Unexpected dependency kind");
      }

      Diagnostics.diagnose(importLoc, diag::dependency_as_imported_by,
                           entry.ModuleName, moduleFilePath, isClang);
    }
  }

  // Emit notes for every other known location where the failed-to-resolve
  // module is imported.
  if (moduleImport.importLocations.size() > 1) {
    for (size_t i = 1; i < moduleImport.importLocations.size(); ++i) {
      auto locInfo = moduleImport.importLocations[i];
      auto importLoc = Diagnostics.SourceMgr.getLocFromExternalSource(
          locInfo.bufferIdentifier, locInfo.lineNumber, locInfo.columnNumber);
      Diagnostics.diagnose(importLoc, diag::unresolved_import_location);
    }
  }

  ReportedMissing.insert(moduleImport.importIdentifier);
}

void DependencyScannerDiagnosticReporter::diagnoseIncompatibleCandidates(
    const ScannerImportStatementInfo &moduleImport,
    const std::vector<SwiftModuleScannerQueryResult::IncompatibleCandidate>
        &candidates,
    bool moduleResolved, const ModuleDependenciesCache &cache,
    std::optional<ModuleDependencyID> dependencyOf) {
  // No incompatible candidates: nothing to diagnose here. If the query
  // also failed, the failure is diagnosed downstream.
  if (candidates.empty())
    return;

  auto isForOtherTarget = [](const auto &candidate) {
    return candidate.incompatibilityReason ==
           SwiftModuleScannerQueryResult::BUILT_FOR_INCOMPATIBLE_TARGET;
  };
  auto warn = [&](const auto &candidate) {
    Diagnostics.diagnose(SourceLoc(), diag::dependency_scan_module_incompatible,
                         candidate.path, candidate.incompatibilityReason);
  };

  // 1. The module was resolved, e.g. on a later search path. A
  // '.swiftmodule' directory lacking a variant for the current target is
  // expected on an earlier one, e.g. a macOS-only twin when building for
  // Mac Catalyst, so only warn about the other candidates.
  if (moduleResolved) {
    for (const auto &candidate : candidates)
      if (!isForOtherTarget(candidate))
        warn(candidate);
    return;
  }

  // 2. The query failed and every candidate only lacks a variant for the
  // current target. Warn to explain why no Swift module was used.
  // FIXME: There are known cases where clients are relying on
  // loading the underlying Clang module in the presence of a Swift
  // module which is lacking the required target-specific variant,
  // such as MacCatalyst. Eventually, we should pursue making this
  // an error as well.
  if (llvm::all_of(candidates, isForOtherTarget)) {
    for (const auto &candidate : candidates)
      warn(candidate);
    return;
  }

  // 3. The query failed and some candidate is incompatible for another
  // reason, e.g. malformed or built by a different compiler: an error.
  diagnoseModuleNotFoundFailure(moduleImport, cache, dependencyOf,
                                /* resolvingSerializedSearchPath */ std::nullopt,
                                candidates);
}

DependencyScannerDiagnosticReporter::DependencyScannerDiagnosticReporter(
    DiagnosticEngine &Diagnostics, bool EmitScanRemarks)
    : Diagnostics(Diagnostics), EmitScanRemarks(EmitScanRemarks) {
  if (EmitScanRemarks)
    ScanMetrics = std::make_unique<ScannerMetrics>();
}

void DependencyScannerDiagnosticReporter::registerSwiftModuleQuery() {
  if (!EmitScanRemarks)
    return;
  assert(ScanMetrics);
  ScanMetrics->SwiftModuleQueries++;
}

void DependencyScannerDiagnosticReporter::registerNamedClangModuleQuery() {
  if (!EmitScanRemarks)
    return;
  assert(ScanMetrics);
  ScanMetrics->NamedClangModuleQueries++;
}

void DependencyScannerDiagnosticReporter::registerNamedClangDependency() {
  if (!EmitScanRemarks)
    return;
  assert(ScanMetrics);
  ScanMetrics->RecordedNamedClangModuleDependencies++;
}

void DependencyScannerDiagnosticReporter::emitScanMetrics(
    const ModuleDependenciesCache &cache) const {
  if (!EmitScanRemarks || !ScanMetrics)
    return;

  Diagnostics.diagnose(SourceLoc(), diag::dependency_scan_number_swift_queries,
                       ScanMetrics->SwiftModuleQueries);
  Diagnostics.diagnose(SourceLoc(),
                       diag::dependency_scan_number_named_clang_queries,
                       ScanMetrics->NamedClangModuleQueries);
  Diagnostics.diagnose(SourceLoc(),
                       diag::dependency_scan_number_named_clang_dependencies,
                       ScanMetrics->RecordedNamedClangModuleDependencies);
  Diagnostics.diagnose(SourceLoc(),
                       diag::dependency_scan_number_swift_dependencies,
                       cache.numberOfSwiftDependencies());
  Diagnostics.diagnose(SourceLoc(),
                       diag::dependency_scan_number_clang_dependencies,
                       cache.numberOfClangDependencies());
}

std::optional<std::pair<ModuleDependencyID, std::string>>
ModuleDependencyScanner::attemptToFindResolvingSerializedSearchPath(
    const ScannerImportStatementInfo &moduleImport) {
  std::set<ModuleDependencyID> binarySwiftModuleDepIDs =
      collectBinarySwiftDeps(DependencyCache);

  std::optional<std::pair<ModuleDependencyID, std::string>> result;
  for (const auto &binaryDepID : binarySwiftModuleDepIDs) {
    auto binaryModInfo = DependencyCache.findKnownDependency(binaryDepID)
                             .getAsSwiftBinaryModule();
    assert(binaryModInfo);
    if (binaryModInfo->serializedSearchPaths.empty())
      continue;

    // Note: this will permanently mutate this worker with additional search
    // paths. That's fine because we are diagnosing a scan failure here, but
    // worth being aware of.
    result = withDependencyScanningWorker(
        [&](ModuleDependencyScanningWorker *ScanningWorker)
            -> std::optional<std::pair<ModuleDependencyID, std::string>> {
          for (const auto &sp : binaryModInfo->serializedSearchPaths)
            ScanningWorker->workerASTContext->addSearchPath(
                sp.Path, sp.IsFramework, sp.IsSystem);

          auto importIdentifier =
              getModuleImportIdentifier(moduleImport.importIdentifier);
          SwiftModuleScannerQueryResult swiftResult =
              ScanningWorker->scanFilesystemForSwiftModuleDependency(
                  importIdentifier, /* isTestableImport */ false);
          if (swiftResult.foundDependencyInfo)
            return std::make_pair(
                binaryDepID,
                swiftResult.foundDependencyInfo->getModuleDefiningPath());

          auto clangResult =
              ScanningWorker->scanFilesystemForClangModuleDependency(
                  importIdentifier,
                  [this](const auto &cd, auto mok) -> std::string {
                    return clangModuleOutputPathLookup(cd, mok);
                  }, {});
          if (clangResult && !clangResult->ModuleGraph.empty())
            return std::make_pair(
                binaryDepID, clangResult->ModuleGraph[0].ClangModuleMapFile);
          return std::nullopt;
        });
    if (result)
      break;
  }

  return result;
}
