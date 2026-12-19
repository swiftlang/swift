//===--- FrontendTool.cpp - Swift Compiler Frontend -----------------------===//
//
// This source file is part of the Swift.org open source project
//
// Copyright (c) 2014 - 2025 Apple Inc. and the Swift project authors
// Licensed under Apache License v2.0 with Runtime Library Exception
//
// See https://swift.org/LICENSE.txt for license information
// See https://swift.org/CONTRIBUTORS.txt for the list of Swift project authors
//
//===----------------------------------------------------------------------===//
///
/// \file
/// This is the entry point to the swift -frontend functionality, which
/// implements the core compiler functionality along with a number of additional
/// tools for demonstration and testing purposes.
///
/// This is separate from the rest of libFrontend to reduce the dependencies
/// required by that library.
///
//===----------------------------------------------------------------------===//

#include "swift/FrontendTool/FrontendTool.h"
#include "TBD.h"
#include "swift/AST/ASTBridging.h"
#include "swift/AST/ASTDumper.h"
#include "swift/AST/ASTMangler.h"
#include "swift/AST/AvailabilityScope.h"
#include "swift/AST/DiagnosticConsumer.h"
#include "swift/AST/DiagnosticsFrontend.h"
#include "swift/AST/DiagnosticsSema.h"
#include "swift/AST/FileSystem.h"
#include "swift/AST/FineGrainedDependencies.h"
#include "swift/AST/FineGrainedDependencyFormat.h"
#include "swift/AST/GenericSignature.h"
#include "swift/AST/IRGenOptions.h"
#include "swift/AST/IRGenRequests.h"
#include "swift/AST/NameLookup.h"
#include "swift/AST/TBDGenRequests.h"
#include "swift/Basic/Assertions.h"
#include "swift/Basic/BasicBridging.h"
#include "swift/Basic/Defer.h"
#include "swift/Basic/Edit.h"
#include "swift/Basic/FileSystem.h"
#include "swift/Basic/LLVMInitialize.h"
#include "swift/Basic/OutputFileMap.h"
#include "swift/Basic/Platform.h"
#include "swift/Basic/PrettyStackTrace.h"
#include "swift/Basic/SourceManager.h"
#include "swift/Basic/Statistic.h"
#include "swift/Basic/SupportedFeatures.h"
#include "swift/Basic/TargetInfo.h"
#include "swift/Basic/Version.h"
#include "swift/Bridging/ASTGen.h"
#include "swift/ConstExtract/ConstExtract.h"
#include "swift/DependencyScan/ScanDependencies.h"
#include "swift/Frontend/CachedDiagnostics.h"
#include "swift/Frontend/CachingUtils.h"
#include "swift/Frontend/CompileJobCacheKey.h"
#include "swift/Frontend/DiagnosticHelper.h"
#include "swift/Frontend/Frontend.h"
#include "swift/Frontend/MakeStyleDependencies.h"
#include "swift/Frontend/ModuleInterfaceLoader.h"
#include "swift/Frontend/ModuleInterfaceSupport.h"
#include "swift/FrontendTool/Dependencies.h"
#include "swift/IRGen/TBDGen.h"
#if SWIFT_BUILD_IMMEDIATE_MODE
#include "swift/Immediate/Immediate.h"
#endif
#include "swift/Index/IndexRecord.h"
#include "swift/Migrator/FixitFilter.h"
#include "swift/Migrator/Migrator.h"
#include "swift/Option/Options.h"
#include "swift/PrintAsClang/PrintAsClang.h"
#include "swift/SILOptimizer/PassManager/Passes.h"
#include "swift/Serialization/SerializationOptions.h"
#include "swift/Serialization/SerializedModuleLoader.h"
#include "swift/Subsystems.h"
#include "swift/SymbolGraphGen/SymbolGraphGen.h"
#include "swift/SymbolGraphGen/SymbolGraphOptions.h"

#include "clang/Lex/Preprocessor.h"

#include "llvm/ADT/IntrusiveRefCntPtr.h"
#include "llvm/ADT/STLExtras.h"
#include "llvm/ADT/Statistic.h"
#include "llvm/ADT/StringExtras.h"
#include "llvm/ADT/StringMap.h"
#include "llvm/CAS/BuiltinUnifiedCASDatabases.h"
#include "llvm/IR/LLVMContext.h"
#include "llvm/IR/Module.h"
#include "llvm/IRReader/IRReader.h"
#include "llvm/Option/ArgList.h"
#include "llvm/Option/OptTable.h"
#include "llvm/Option/Option.h"
#include "llvm/Support/CommandLine.h"
#include "llvm/Support/Compression.h"
#include "llvm/Support/Error.h"
#include "llvm/Support/ErrorHandling.h"
#include "llvm/Support/FileSystem.h"
#include "llvm/Support/IOSandbox.h"
#include "llvm/Support/JSON.h"
#include "llvm/Support/LineIterator.h"
#include "llvm/Support/Path.h"
#include "llvm/Support/Process.h"
#include "llvm/Support/VirtualOutputBackend.h"
#include "llvm/Support/VirtualOutputBackends.h"
#include "llvm/Support/raw_ostream.h"

#if __has_include(<unistd.h>)
#include <unistd.h>
#elif defined(_WIN32)
#include <process.h>
#endif
#include <algorithm>
#include <memory>
#include <unordered_set>
#include <utility>

using namespace swift;

static llvm::cl::opt<std::string> SaveSIL(
    "save-sil", llvm::cl::Hidden,
    llvm::cl::desc("Save SIL to a file after SIL optimizations"));

static std::vector<std::string>
collectSupplementaryOutputPaths(ArrayRef<const char *> Args,
                                options::ID OptionID);

static std::string displayName(StringRef MainExecutablePath) {
  std::string Name = llvm::sys::path::stem(MainExecutablePath).str();
  Name += " -frontend";
  return Name;
}

static void emitMakeDependenciesIfNeeded(CompilerInstance &instance) {
  instance.getInvocation()
      .getFrontendOptions()
      .InputsAndOutputs.forEachInputProducingSupplementaryOutput(
          [&](const InputFile &f) -> bool {
            return swift::emitMakeDependenciesIfNeeded(instance, f);
          });
}

static void
emitLoadedModuleTraceForAllPrimariesIfNeeded(ModuleDecl *mainModule,
                                             DependencyTracker *depTracker,
                                             const FrontendOptions &opts) {
  opts.InputsAndOutputs.forEachInputProducingSupplementaryOutput(
      [&](const InputFile &input) -> bool {
        return swift::emitLoadedModuleTraceIfNeeded(mainModule, depTracker,
                                                    opts, input);
      });
}

/// Writes SIL out to the given file.
static bool writeSIL(SILModule &SM, ModuleDecl *M, const SILOptions &Opts,
                     StringRef OutputFilename,
                     llvm::vfs::OutputBackend &Backend) {
  return withOutputPath(M->getDiags(), Backend, OutputFilename,
                        [&](raw_ostream &out) -> bool {
                          SM.print(out, M, Opts);
                          return M->getASTContext().hadError();
                        });
}

static bool writeSIL(SILModule &SM, const PrimarySpecificPaths &PSPs,
                     CompilerInstance &Instance,
                     const SILOptions &Opts) {
  return writeSIL(SM, Instance.getMainModule(), Opts,
                  PSPs.OutputFilename, Instance.getOutputBackend());
}

/// Prints the Objective-C "generated header" interface for \p M to \p
/// outputPath.
/// Print the exposed "generated header" interface for \p M to \p
/// outputPath.
///
/// ...unless \p outputPath is empty, in which case it does nothing.
///
/// \returns true if there were any errors
///
/// \see swift::printAsClangHeader
static bool printAsClangHeaderIfNeeded(llvm::vfs::OutputBackend &outputBackend,
    StringRef outputPath, ModuleDecl *M, StringRef bridgingHeader,
    const FrontendOptions &frontendOpts, const IRGenOptions &irGenOpts,
    clang::HeaderSearch &clangHeaderSearchInfo) {
  if (outputPath.empty())
    return false;
  return withOutputPath(
      M->getDiags(), outputBackend, outputPath, [&](raw_ostream &out) -> bool {
        return printAsClangHeader(out, M, bridgingHeader, frontendOpts,
                                  irGenOpts, clangHeaderSearchInfo);
      });
}

/// Prints the stable module interface for \p M to \p outputPath.
///
/// ...unless \p outputPath is empty, in which case it does nothing.
///
/// \returns true if there were any errors
///
/// \see swift::emitSwiftInterface
static bool
printModuleInterfaceIfNeeded(llvm::vfs::OutputBackend &outputBackend,
                             StringRef outputPath,
                             ModuleInterfaceOptions const &Opts,
                             LangOptions const &LangOpts,
                             ModuleDecl *M) {
  if (outputPath.empty())
    return false;

  DiagnosticEngine &diags = M->getDiags();
  if (!LangOpts.isLanguageModeAtLeast(LanguageMode::v5)) {
    assert(LangOpts.isLanguageModeAtLeast(LanguageMode::v4));
    diags.diagnose(
        SourceLoc(), diag::warn_unsupported_module_interface_swift_version,
        LangOpts.isLanguageModeAtLeast(LanguageMode::v4_2) ? "4.2" : "4");
  }
  if (M->getResilienceStrategy() != ResilienceStrategy::Resilient) {
    diags.diagnose(SourceLoc(),
                   diag::warn_unsupported_module_interface_library_evolution);
  }
  return withOutputPath(diags, outputBackend, outputPath,
                        [M, Opts](raw_ostream &out) -> bool {
                          return swift::emitSwiftInterface(out, Opts, M);
                        });
}

// This is a separate function so that it shows up in stack traces.
LLVM_ATTRIBUTE_NOINLINE
static void debugFailWithAssertion() {
  // Per the user's request, this assertion should always fail in
  // builds with assertions enabled.

  // This should not be converted to llvm_unreachable, as those are
  // treated as optimization hints in builds where they turn into
  // __builtin_unreachable().
  assert((0) && "This is an assertion!");
}

// This is a separate function so that it shows up in stack traces.
LLVM_ATTRIBUTE_NOINLINE
static void debugFailWithCrash() {
  LLVM_BUILTIN_TRAP;
}

static void countStatsOfSourceFile(UnifiedStatsReporter &Stats,
                                   const CompilerInstance &Instance,
                                   SourceFile *SF) {
  auto &C = Stats.getFrontendCounters();
  auto &SM = Instance.getSourceMgr();
  C.NumDecls += SF->getTopLevelDecls().size();
  C.NumLocalTypeDecls += SF->getLocalTypeDecls().size();
  C.NumObjCMethods += SF->ObjCMethods.size();

  SmallVector<OperatorDecl *, 2> operators;
  SF->getOperatorDecls(operators);
  C.NumOperators += operators.size();

  SmallVector<PrecedenceGroupDecl *, 2> groups;
  SF->getPrecedenceGroups(groups);
  C.NumPrecedenceGroups += groups.size();

  C.NumSourceLines +=
    SM.getEntireTextForBuffer(SF->getBufferID()).count('\n');
}

/// Emit the per-module Clang memory breakdown as a dedicated JSON file in the
/// stats output directory. The fixed FRONTEND_STATISTIC schema can only hold
/// aggregate scalars, so the variable-length per-module data goes here. This is
/// best-effort: a failure to write must not fail the compilation.
///
/// The driver forwards a single -stats-output-dir to every frontend job, so the
/// filename is made unique per job (module name + pid) to avoid clobbering in
/// multi-file / batch builds. The name deliberately does not match the
/// `stats-*.json` pattern that process-stats-dir.py loads, so it is ignored
/// there.
static void writeClangModuleMemoryJSON(
    StringRef statsDir, StringRef moduleName,
    const ClangImporter::ClangMemoryStats &stats) {
  SmallString<256> fileName;
  llvm::raw_svector_ostream(fileName)
      << "clang-module-memory-" << moduleName << "-"
      << llvm::sys::Process::getProcessId() << ".json";
  SmallString<256> path(statsDir);
  llvm::sys::path::append(path, fileName);
  std::error_code EC;
  llvm::raw_fd_ostream out(path, EC, llvm::sys::fs::OF_Text);
  if (EC)
    return;

  llvm::json::OStream J(out, /*IndentSize=*/2);
  J.object([&] {
    J.attribute("clangASTContextBytes", stats.astContextBytes);
    J.attribute("moduleBufferBytesMMap", stats.moduleBufferMMapBytes);
    J.attribute("moduleBufferBytesMalloc", stats.moduleBufferMallocBytes);
    J.attribute("numLoadedModules", stats.numLoadedModules);
    J.attribute("numMaterializedDecls", stats.numMaterializedDecls);
    J.attributeArray("modules", [&] {
      for (const auto &m : stats.perModule) {
        J.object([&] {
          J.attribute("module", m.moduleName);
          J.attribute("inMemoryBufferBytes", m.inMemoryBufferBytes);
          J.attribute("bufferKind", m.bufferIsMMapped ? "mmap" : "malloc");
          J.attribute("onDiskDecls", m.onDiskDecls);
          J.attribute("onDiskTypes", m.onDiskTypes);
          J.attribute("onDiskIdentifiers", m.onDiskIdentifiers);
          J.attribute("onDiskMacros", m.onDiskMacros);
          J.attribute("materializedDecls", m.materializedDecls);
        });
      }
    });
  });
}

static void countASTStats(UnifiedStatsReporter &Stats,
                          CompilerInstance& Instance) {
  auto &C = Stats.getFrontendCounters();
  auto &SM = Instance.getSourceMgr();
  C.NumSourceBuffers = SM.getLLVMSourceMgr().getNumBuffers();
  C.NumLinkLibraries = Instance.getLinkLibraries().size();

  auto const &AST = Instance.getASTContext();
  C.NumLoadedModules = AST.getNumLoadedModules();

  // Memory metrics. Swift ASTContext bytes (all arenas), and the Clang
  // importer's aggregate + per-module memory. Snapshots taken here at
  // end-of-pipeline while both ASTContexts and the importer are still alive.
  C.SwiftASTContextBytes = AST.getTotalMemory();
  auto *clangImporter =
      static_cast<ClangImporter *>(AST.getClangModuleLoader());
  if (clangImporter && Stats.isCollectingSubsystem("ClangImporter")) {
    auto clangStats = clangImporter->getClangMemoryStats();
    C.ClangASTContextBytes = clangStats.astContextBytes;
    C.ClangModuleBufferBytesMMap = clangStats.moduleBufferMMapBytes;
    C.ClangModuleBufferBytesMalloc = clangStats.moduleBufferMallocBytes;
    C.NumLoadedClangModules = clangStats.numLoadedModules;
    C.NumMaterializedClangDecls = clangStats.numMaterializedDecls;
    // Convenience sum; mmap buffers excluded (file-backed, not necessarily
    // resident).
    C.ClangTotalBytes =
        clangStats.astContextBytes + clangStats.moduleBufferMallocBytes;

    // The incremental build statistics are all in the stats file, so they
    // don't add a file of their own.
    const auto &FEOpts = Instance.getInvocation().getFrontendOptions();
    if (!FEOpts.StatsOutputDir.empty() && !FEOpts.IncrementalBuildStats)
      writeClangModuleMemoryJSON(FEOpts.StatsOutputDir, FEOpts.ModuleName,
                                 clangStats);
  }

  if (auto *D = Instance.getDependencyTracker()) {
    C.NumDependencies = D->getDependencies().size();
    C.NumIncrementalDependencies = D->getIncrementalDependencies().size();
    C.NumMacroPluginDependencies = D->getMacroPluginDependencies().size();
  }

  // The rest walks every primary file's references and declarations, so skip
  // it when no AST counter is collected.
  if (!Stats.isCollectingSubsystem("AST"))
    return;

  for (auto SF : Instance.getPrimarySourceFiles()) {
    auto &Ctx = SF->getASTContext();
    Ctx.evaluator.enumerateReferencesInFile(SF, [&C](const auto &ref) {
    using NodeKind = evaluator::DependencyCollector::Reference::Kind;
      switch (ref.kind) {
      case NodeKind::Empty:
      case NodeKind::Tombstone:
        llvm_unreachable("Cannot enumerate dead dependency!");
      case NodeKind::TopLevel:
        C.NumReferencedTopLevelNames += 1;
        return;
      case NodeKind::Dynamic:
        C.NumReferencedDynamicNames += 1;
        return;
      case NodeKind::PotentialMember:
      case NodeKind::UsedMember:
        C.NumReferencedMemberNames += 1;
        return;
      }
    });
  }

  // The incremental build statistics need only the referenced names.
  if (Stats.isCollectingIncrementalBuildStatsOnly())
    return;

  if (!Instance.getPrimarySourceFiles().empty()) {
    for (auto SF : Instance.getPrimarySourceFiles())
      countStatsOfSourceFile(Stats, Instance, SF);
  } else if (auto *M = Instance.getMainModule()) {
    // No primary source file, but a main module; this is WMO-mode
    for (auto *F : M->getFiles()) {
      if (auto *SF = dyn_cast<SourceFile>(F)) {
        countStatsOfSourceFile(Stats, Instance, SF);
      }
    }
  }
}

static void countStatsPostSILGen(UnifiedStatsReporter &Stats,
                                 const SILModule& Module) {
  auto &C = Stats.getFrontendCounters();
  // FIXME: calculate these in constant time, via the dense maps.
  C.NumSILGenFunctions += Module.getFunctionList().size();
  C.NumSILGenVtables += Module.getVTables().size();
  C.NumSILGenWitnessTables += Module.getWitnessTableList().size();
  C.NumSILGenDefaultWitnessTables += Module.getDefaultWitnessTableList().size();
  C.NumSILGenGlobalVariables += Module.getSILGlobalList().size();
}

static bool precompileBridgingHeader(const CompilerInstance &Instance) {
  const auto &Invocation = Instance.getInvocation();
  const auto &opts = Invocation.getFrontendOptions();
  auto clangImporter = static_cast<ClangImporter *>(
      Instance.getASTContext().getClangModuleLoader());
  auto &ImporterOpts = Invocation.getClangImporterOptions();
  auto &PCHOutDir = ImporterOpts.PrecompiledHeaderOutputDir;
  if (!PCHOutDir.empty()) {
    // Create or validate a persistent PCH.
    auto SwiftPCHHash = Invocation.getPCHHash();
    auto PCH = clangImporter->getOrCreatePCH(ImporterOpts, SwiftPCHHash,
                                             /*cached=*/false);
    return !PCH.has_value();
  }
  return clangImporter->emitBridgingPCH(
      opts.InputsAndOutputs.getFilenameOfFirstInput(),
      opts.InputsAndOutputs.getSingleOutputFilename(), /*cached=*/false);
}

static bool precompileClangModule(const CompilerInstance &Instance) {
  const auto &opts = Instance.getInvocation().getFrontendOptions();
  auto clangImporter = static_cast<ClangImporter *>(
      Instance.getASTContext().getClangModuleLoader());
  return clangImporter->emitPrecompiledModule(
      opts.InputsAndOutputs.getFilenameOfFirstInput(), opts.ModuleName,
      opts.InputsAndOutputs.getSingleOutputFilename());
}

static bool dumpPrecompiledClangModule(const CompilerInstance &Instance) {
  const auto &opts = Instance.getInvocation().getFrontendOptions();
  auto clangImporter = static_cast<ClangImporter *>(
      Instance.getASTContext().getClangModuleLoader());
  return clangImporter->dumpPrecompiledModule(
      opts.InputsAndOutputs.getFilenameOfFirstInput(),
      opts.InputsAndOutputs.getSingleOutputFilename());
}

static bool printPolyglotAST(CompilerInstance &Instance) {
  const auto &Invocation = Instance.getInvocation();
  const auto &opts = Invocation.getFrontendOptions();
  auto &Context = Instance.getASTContext();
  auto *clangImporter = static_cast<ClangImporter *>(
      Context.getClangModuleLoader());
  for (auto unloadedImport :
       Instance.getMainModule()->getImplicitImportInfo().AdditionalUnloadedImports) {
    (void)Context.getModule(unloadedImport.module.getModulePath());
  }

  // The first input file is the target header or implementation file.
  StringRef headerPath = opts.InputsAndOutputs.getFilenameOfFirstInput();
  clangImporter->importBridgingHeader(headerPath, Instance.getMainModule(),
                                      /*diagLoc=*/{},
                                      /*trackParsedSymbols=*/true);

  std::string outputPath = opts.InputsAndOutputs.getSingleOutputFilename();
  std::error_code EC;
  llvm::raw_fd_ostream out(outputPath, EC, llvm::sys::fs::OF_None);
  if (out.has_error() || EC) {
    Context.Diags.diagnose(SourceLoc(), diag::error_opening_output, outputPath,
                           EC.message());
    out.clear_error();
    return true;
  }

  clangImporter->printPolyglotAST(headerPath, out);
  return Context.hadError();
}

static bool buildModuleFromInterface(CompilerInstance &Instance) {
  const auto &Invocation = Instance.getInvocation();
  const FrontendOptions &FEOpts = Invocation.getFrontendOptions();
  assert(FEOpts.InputsAndOutputs.hasSingleInput());
  StringRef InputPath = FEOpts.InputsAndOutputs.getFilenameOfFirstInput();
  StringRef PrebuiltCachePath = FEOpts.PrebuiltModuleCachePath;
  ModuleInterfaceLoaderOptions LoaderOpts(FEOpts,
                                          /*inheritDebuggingOpts=*/true);
  StringRef ABIPath = Instance.getPrimarySpecificPathsForAtMostOnePrimary()
                          .SupplementaryOutputs.ABIDescriptorOutputPath;
  bool IgnoreAdjacentModules = Instance.hasASTContext() &&
                               Instance.getASTContext().IgnoreAdjacentModules;

  // When building explicit module dependencies, they are
  // discovered by dependency scanner and the swiftmodule is already rebuilt
  // ignoring candidate module. There is no need to serialized dependencies for
  // validation purpose because the build system (swift-driver) is then
  // responsible for checking whether inputs are up-to-date.
  bool ShouldSerializeDeps = !FEOpts.ExplicitInterfaceBuild;

  // If an explicit interface build was requested, bypass the creation of a new
  // sub-instance from the interface which will build it in a separate thread,
  // and isntead directly use the current \c Instance for compilation.
  //
  // FIXME: -typecheck-module-from-interface is the exception here because
  // currently we need to ensure it still reads the flags written out
  // in the .swiftinterface file itself. Instead, creation of that
  // job should incorporate those flags.
  if (FEOpts.ExplicitInterfaceBuild && !(FEOpts.isTypeCheckAction()))
    return ModuleInterfaceLoader::buildExplicitSwiftModuleFromSwiftInterface(
        Instance, Invocation.getClangModuleCachePath(),
        FEOpts.BackupModuleInterfaceDir, PrebuiltCachePath, ABIPath, InputPath,
        Invocation.getOutputFilename(), ShouldSerializeDeps,
        Invocation.getSearchPathOptions().CandidateCompiledModules);

  return ModuleInterfaceLoader::buildSwiftModuleFromSwiftInterface(
      Instance.getSourceMgr(), Instance.getDiags(),
      Invocation.getSearchPathOptions(), Invocation.getLangOptions(),
      Invocation.getClangImporterOptions(), Invocation.getCASOptions(),
      Invocation.getSILOptions(),
      Invocation.getClangModuleCachePath(), PrebuiltCachePath,
      FEOpts.BackupModuleInterfaceDir, Invocation.getModuleName(), InputPath,
      Invocation.getOutputFilename(), ABIPath, FEOpts.CacheReplayPrefixMap,
      FEOpts.SerializeModuleInterfaceDependencyHashes,
      FEOpts.shouldTrackSystemDependencies(), LoaderOpts,
      IgnoreAdjacentModules);
}

static bool compileLLVMIR(CompilerInstance &Instance) {
  const auto &Invocation = Instance.getInvocation();
  const auto &inputsAndOutputs =
      Invocation.getFrontendOptions().InputsAndOutputs;
  // Load in bitcode file.
  assert(inputsAndOutputs.hasSingleInput() &&
         "We expect a single input for bitcode input!");
  llvm::ErrorOr<std::unique_ptr<llvm::MemoryBuffer>> FileBufOrErr =
      swift::vfs::getFileOrSTDIN(Instance.getFileSystem(),
                                 inputsAndOutputs.getFilenameOfFirstInput());

  if (!FileBufOrErr) {
    Instance.getDiags().diagnose(SourceLoc(), diag::error_open_input_file,
                                 inputsAndOutputs.getFilenameOfFirstInput(),
                                 FileBufOrErr.getError().message());
    return true;
  }
  llvm::MemoryBuffer *MainFile = FileBufOrErr.get().get();

  llvm::SMDiagnostic Err;
  auto LLVMContext = std::make_unique<llvm::LLVMContext>();
  std::unique_ptr<llvm::Module> Module =
      llvm::parseIR(MainFile->getMemBufferRef(), Err, *LLVMContext.get());
  if (!Module) {
    // TODO: Translate from the diagnostic info to the SourceManager location
    // if available.
    Instance.getDiags().diagnose(SourceLoc(), diag::error_parse_input_file,
                                 inputsAndOutputs.getFilenameOfFirstInput(),
                                 Err.getMessage());
    return true;
  }
  return performLLVM(Invocation.getIRGenOptions(), Instance.getASTContext(),
                     Module.get(), inputsAndOutputs.getSingleOutputFilename());
}

static void verifyGenericSignaturesIfNeeded(const FrontendOptions &opts,
                                            ASTContext &Context) {
  auto verifyGenericSignaturesInModule = opts.VerifyGenericSignaturesInModule;
  if (verifyGenericSignaturesInModule.empty())
    return;
  if (auto module = Context.getModuleByName(verifyGenericSignaturesInModule))
    swift::validateGenericSignaturesInModule(module);
}

static bool dumpAndPrintScopeMap(const CompilerInstance &Instance,
                                 SourceFile &SF) {
  // Not const because may require reexpansion
  ASTScope &scope = SF.getScope();

  const auto &opts = Instance.getInvocation().getFrontendOptions();
  if (opts.DumpScopeMapLocations.empty()) {
    llvm::errs() << "***Complete scope map***\n";
    scope.buildFullyExpandedTree();
    scope.print(llvm::errs());
    return Instance.getASTContext().hadError();
  }
  // Probe each of the locations, and dump what we find.
  for (auto lineColumn : opts.DumpScopeMapLocations) {
    scope.buildFullyExpandedTree();
    scope.dumpOneScopeMapLocation(lineColumn);
  }
  return Instance.getASTContext().hadError();
}

/// Dumps the AST of all available primary source files. If corresponding output
/// files were specified, use them; otherwise, dump the AST to stdout.
static bool dumpAST(CompilerInstance &Instance,
                    ASTDumpMemberLoading memberLoading) {
  const FrontendOptions &opts = Instance.getInvocation().getFrontendOptions();
  auto dumpAST = [&](SourceFile *SF, llvm::raw_ostream &out) {
    switch (opts.DumpASTFormat) {
    case FrontendOptions::ASTFormat::Default:
      SF->dump(out, memberLoading);
      break;
    case FrontendOptions::ASTFormat::DefaultWithDeclContext:
      swift::dumpDeclContextHierarchy(out, *SF);
      SF->dump(out, memberLoading);
      break;
    case FrontendOptions::ASTFormat::JSON:
      SF->dumpJSON(out, memberLoading);
      break;
    case FrontendOptions::ASTFormat::JSONZlib:
      std::string jsonText;
      llvm::raw_string_ostream jsonTextStream(jsonText);
      SF->dumpJSON(jsonTextStream, memberLoading);

      SmallVector<uint8_t, 0> compressed;
      llvm::compression::zlib::compress(llvm::arrayRefFromStringRef(jsonText),
                                        compressed);
      out << llvm::toStringRef(compressed);
      break;
    }
  };

  auto primaryFiles = Instance.getPrimarySourceFiles();
  if (!primaryFiles.empty()) {
    for (SourceFile *sourceFile: primaryFiles) {
      auto PSPs = Instance.getPrimarySpecificPathsForSourceFile(*sourceFile);
      auto OutputFilename = PSPs.OutputFilename;
      if (withOutputPath(Instance.getASTContext().Diags,
                         Instance.getOutputBackend(), OutputFilename,
                         [&](llvm::raw_ostream &out) -> bool {
                           dumpAST(sourceFile, out);
                           return false;
                         }))
        return true;
    }
  } else {
    // Some invocations don't have primary files. In that case, we default to
    // looking for the main file and dumping it to `stdout`.
    auto &SF = Instance.getPrimaryOrMainSourceFile();
    dumpAST(&SF, llvm::outs());
  }
  return Instance.getASTContext().hadError();
}

static bool emitReferenceDependencies(CompilerInstance &Instance,
                                      SourceFile *const SF,
                                      StringRef outputPath) {
  const auto alsoEmitDotFile = Instance.getInvocation()
                                   .getLangOptions()
                                   .EmitFineGrainedDependencySourcefileDotFiles;

#ifndef NDEBUG
  // Before writing to the dependencies file path, preserve any previous file
  // that may have been there. No error handling -- this is just a nicety, it
  // doesn't matter if it fails.
  llvm::sys::fs::rename(outputPath, outputPath + "~");
#endif

  using SourceFileDepGraph = fine_grained_dependencies::SourceFileDepGraph;
  return fine_grained_dependencies::withReferenceDependencies(
      SF, *Instance.getDependencyTracker(), Instance.getOutputBackend(),
      outputPath, alsoEmitDotFile, [&](SourceFileDepGraph &&g) -> bool {
        const bool hadError =
            fine_grained_dependencies::writeFineGrainedDependencyGraphToPath(
                Instance.getDiags(), Instance.getOutputBackend(), outputPath,
                g);

        // If path is stdout, cannot read it back, so check for "-"
        DEBUG_ASSERT(outputPath == "-" ||
                     g.verifyReadsWhatIsWritten(outputPath,
                                                Instance.getBaseFileSystem()));

        if (alsoEmitDotFile)
          g.emitDotFile(Instance.getOutputBackend(), outputPath,
                        Instance.getDiags());
        return hadError;
      });
}

static void emitSwiftdepsForAllPrimaryInputsIfNeeded(
    CompilerInstance &Instance) {
  const auto &Invocation = Instance.getInvocation();
  if (Invocation.getFrontendOptions()
          .InputsAndOutputs.hasReferenceDependenciesFilePath() &&
      Instance.getPrimarySourceFiles().empty()) {
    Instance.getDiags().diagnose(
        SourceLoc(), diag::emit_reference_dependencies_without_primary_file);
    return;
  }

  // Do not write out swiftdeps for any primaries if we've encountered an
  // error. Without this, the driver will attempt to integrate swiftdeps
  // from broken swift files. One way this could go wrong is if a primary that
  // fails to build in an early wave has dependents in a later wave. The
  // driver will not schedule those later dependents after this batch exits,
  // so they will have no opportunity to bring their swiftdeps files up to
  // date. With this early exit, the driver sees the same priors in the
  // swiftdeps files from before errors were introduced into the batch, and
  // integration therefore always hops from "known good" to "known good" states.
  //
  // FIXME: It seems more appropriate for the driver to notice the early-exit
  // and react by always enqueuing the jobs it dropped in the other waves.
  //
  // We will output a module if allowing errors, so ignore that case.
  if (Instance.getDiags().hadAnyError() &&
      !Invocation.getFrontendOptions().AllowModuleWithCompilerErrors)
    return;

  for (auto *SF : Instance.getPrimarySourceFiles()) {
    const std::string &referenceDependenciesFilePath =
        Invocation.getReferenceDependenciesFilePathForPrimary(
            SF->getFilename());
    if (referenceDependenciesFilePath.empty()) {
      continue;
    }

    emitReferenceDependencies(Instance, SF, referenceDependenciesFilePath);
  }
}

/// Write const values JSON to disk (and store into CAS when caching is
/// enabled). When CAS is active, compact JSON is stored to CAS and
/// prefix-remapped pretty-printed JSON is written to disk. Without CAS,
/// pretty-printed JSON is written directly.
/// Returns true on error.
static bool writeConstValues(CompilerInstance &Instance,
                             const std::vector<ConstValueTypeInfo> &ConstValues,
                             StringRef ConstValuesFilePath) {
  return withOutputPath(
      Instance.getDiags(), Instance.getOutputBackend(), ConstValuesFilePath,
      [&](llvm::raw_ostream &OS) {
        if (!Instance.supportCaching()) {
          // Caching not enabled, write output directly.
          writeAsJSONToFile(ConstValues, OS);
          return false;
        }
        // Using CAS, the path need to be remapped.
        std::string Buffer;
        llvm::raw_string_ostream BufferOS(Buffer);
        writeAsJSONToFile(ConstValues, BufferOS, /*Compact=*/true);
        if (auto err =
                Instance.getCASOutputBackend().storeSupplementaryOutputFile(
                    ConstValuesFilePath, Buffer)) {
          Instance.getDiags().diagnose(SourceLoc(), diag::error_cas,
                                       "storing const values file",
                                       toString(std::move(err)));
          return true;
        }
        remapConstValuesJSON(
            Buffer, OS,
            Instance.getInvocation().getFrontendOptions().CacheReplayPrefixMap);
        return false;
      });
}

static bool emitConstValuesForWholeModuleIfNeeded(
    CompilerInstance &Instance) {
  const auto &Invocation = Instance.getInvocation();
  const auto &frontendOpts = Invocation.getFrontendOptions();
  auto constExtractProtocolListPath =
      Instance.getASTContext().SearchPathOpts.ConstGatherProtocolListFilePath;
  if (constExtractProtocolListPath.empty())
    return false;
  if (!frontendOpts.InputsAndOutputs.hasConstValuesOutputPath())
    return false;
  assert(frontendOpts.InputsAndOutputs.isWholeModule() &&
         "'emitConstValuesForWholeModule' only makes sense when the whole module can be seen");
  auto ConstValuesFilePath = frontendOpts.InputsAndOutputs
    .getPrimarySpecificPathsForAtMostOnePrimary().SupplementaryOutputs
    .ConstValuesOutputPath;

  // List of protocols whose conforming nominal types
  // we should extract compile-time-known values from
  std::unordered_set<std::string> Protocols;
  bool inputParseSuccess = parseProtocolListFromFile(
      constExtractProtocolListPath, Instance.getDiags(),
      Instance.getFileSystem(), Protocols);
  if (!inputParseSuccess)
    return true;

  return writeConstValues(
      Instance, gatherConstValuesForModule(Protocols, Instance.getMainModule()),
      ConstValuesFilePath);
}

static void emitConstValuesForAllPrimaryInputsIfNeeded(
    CompilerInstance &Instance) {
  const auto &Invocation = Instance.getInvocation();
  auto constExtractProtocolListPath =
      Instance.getASTContext().SearchPathOpts.ConstGatherProtocolListFilePath;
  if (constExtractProtocolListPath.empty())
    return;

  // List of protocols whose conforming nominal types
  // we should extract compile-time-known values from
  std::unordered_set<std::string> Protocols;
  bool inputParseSuccess = parseProtocolListFromFile(
      constExtractProtocolListPath, Instance.getDiags(),
      Instance.getFileSystem(), Protocols);
  if (!inputParseSuccess)
    return;
  for (auto *SF : Instance.getPrimarySourceFiles()) {
    const std::string &ConstValuesFilePath =
        Invocation.getConstValuesFilePathForPrimary(
            SF->getFilename());
    if (ConstValuesFilePath.empty())
      continue;

    writeConstValues(Instance, gatherConstValuesForPrimary(Protocols, SF),
                     ConstValuesFilePath);
  }
}

static bool writeModuleSemanticInfoIfNeeded(CompilerInstance &Instance) {
  const auto &Invocation = Instance.getInvocation();
  const auto &frontendOpts = Invocation.getFrontendOptions();
  if (!frontendOpts.InputsAndOutputs.hasModuleSemanticInfoOutputPath())
    return false;
  std::error_code EC;
  assert(frontendOpts.InputsAndOutputs.isWholeModule() &&
         "TBDPath only makes sense when the whole module can be seen");
  auto ModuleSemanticPath = frontendOpts.InputsAndOutputs
    .getPrimarySpecificPathsForAtMostOnePrimary().SupplementaryOutputs
    .ModuleSemanticInfoOutputPath;

  return withOutputPath(Instance.getDiags(), Instance.getOutputBackend(),
                        ModuleSemanticPath, [&](llvm::raw_ostream &OS) {
                          OS << "{}\n";
                          return false;
                        });
}

static bool writeTBDIfNeeded(CompilerInstance &Instance) {
  const auto &Invocation = Instance.getInvocation();
  const auto &frontendOpts = Invocation.getFrontendOptions();
  const auto &tbdOpts = Invocation.getTBDGenOptions();
  if (!frontendOpts.InputsAndOutputs.hasTBDPath())
    return false;

  if (!frontendOpts.InputsAndOutputs.isWholeModule()) {
    Instance.getDiags().diagnose(SourceLoc(),
                                 diag::tbd_only_supported_in_whole_module);
    return false;
  }

  // In Embedded Swift, the SIL optimizer decides which symbols the module
  // defines, so the TBD file is written from the SIL once it has run
  // cross-module optimization. See performCompileStepsPostSILGenImpl.
  if (Invocation.getLangOptions().hasFeature(Feature::Embedded)) {
    auto action = frontendOpts.RequestedAction;
    if (!FrontendOptions::doesActionGenerateSIL(action) ||
        action == FrontendOptions::ActionType::EmitSILGen ||
        action == FrontendOptions::ActionType::EmitSILGenOSSA ||
        action == FrontendOptions::ActionType::EmitSIBGen) {
      Instance.getDiags().diagnose(
          SourceLoc(), diag::tbd_embedded_requires_sil_optimization);
      return true;
    }
    return false;
  }

  if (Invocation.getSILOptions().CMOMode ==
      CrossModuleOptimizationMode::Aggressive) {
    Instance.getDiags().diagnose(SourceLoc(),
                                 diag::tbd_not_supported_with_cmo);
    return false;
  }

  const std::string &TBDPath = Invocation.getTBDPathForWholeModule();

  return writeTBD(Instance.getMainModule(), TBDPath,
                  Instance.getOutputBackend(), tbdOpts);
}

static bool writeAPIDescriptor(ModuleDecl *M, StringRef OutputPath,
                               llvm::vfs::OutputBackend &Backend,
                               const TBDGenOptions &TBDOpts) {
  return withOutputPath(
      M->getDiags(), Backend, OutputPath, [&](raw_ostream &OS) -> bool {
        writeAPIJSONFile(M, OS, TBDOpts, /*PrettyPrinted=*/false);
        return false;
      });
}

static bool writeAPIDescriptorIfNeeded(CompilerInstance &Instance) {
  const auto &Invocation = Instance.getInvocation();
  const auto &frontendOpts = Invocation.getFrontendOptions();
  if (!frontendOpts.InputsAndOutputs.hasAPIDescriptorOutputPath())
    return false;

  if (!frontendOpts.InputsAndOutputs.isWholeModule()) {
    Instance.getDiags().diagnose(
        SourceLoc(), diag::api_descriptor_only_supported_in_whole_module);
    return false;
  }

  const std::string &APIDescriptorPath =
      Invocation.getAPIDescriptorPathForWholeModule();

  const auto &TBDOpts = Invocation.getTBDGenOptions();

  return writeAPIDescriptor(Instance.getMainModule(), APIDescriptorPath,
                            Instance.getOutputBackend(), TBDOpts);
}

static bool performCompileStepsPostSILGen(
    CompilerInstance &Instance, std::unique_ptr<SILModule> SM,
    ModuleOrSourceFile MSF, const PrimarySpecificPaths &PSPs, int &ReturnValue,
    FrontendObserver *observer, ArrayRef<const char *> CommandLineArgs,
    ArrayRef<PrimarySpecificPaths> auxPSPs = {});

bool swift::performCompileStepsPostSema(
    CompilerInstance &Instance, int &ReturnValue, FrontendObserver *observer,
    ArrayRef<const char *> CommandLineArgs) {
  const auto &Invocation = Instance.getInvocation();
  const FrontendOptions &opts = Invocation.getFrontendOptions();

  auto getSILOptions = [&](const PrimarySpecificPaths &PSPs,
                           const std::vector<PrimarySpecificPaths> &auxPSPs) -> SILOptions {
    SILOptions SILOpts = Invocation.getSILOptions();
    if (SILOpts.OptRecordFile.empty()) {
      // Check if the record file path was passed via supplemental outputs.
      SILOpts.OptRecordFile = SILOpts.OptRecordFormat ==
        llvm::remarks::Format::YAML ?
          PSPs.SupplementaryOutputs.YAMLOptRecordPath :
          PSPs.SupplementaryOutputs.BitstreamOptRecordPath;
    }

    auto populateOptRecordPathsFromCmdLine = [&]() {
      auto optRecordPaths = collectSupplementaryOutputPaths(
          CommandLineArgs, options::OPT_save_optimization_record_path);
      if (!optRecordPaths.empty()) {
        // Set the first path. With multiple paths, CompilerInvocation leaves
        // OptRecordFile empty, so we populate it here along with aux paths.
        SILOpts.OptRecordFile = optRecordPaths[0];
        if (optRecordPaths.size() > 1) {
          SILOpts.AuxOptRecordFiles.assign(optRecordPaths.begin() + 1,
                                           optRecordPaths.end());
        }
      }
    };

    if (!auxPSPs.empty()) {
      assert(SILOpts.AuxOptRecordFiles.empty());
      // Check if ALL auxPSPs have optimization record paths populated
      bool allHaveOptRecordPaths = true;
      for (const auto &auxFile: auxPSPs) {
        bool hasPath = SILOpts.OptRecordFormat == llvm::remarks::Format::YAML ?
          !auxFile.SupplementaryOutputs.YAMLOptRecordPath.empty() :
          !auxFile.SupplementaryOutputs.BitstreamOptRecordPath.empty();
        if (!hasPath) {
          allHaveOptRecordPaths = false;
          break;
        }
      }

      if (allHaveOptRecordPaths) {
        for (const auto &auxFile: auxPSPs) {
          SILOpts.AuxOptRecordFiles.push_back(
            SILOpts.OptRecordFormat == llvm::remarks::Format::YAML ?
            auxFile.SupplementaryOutputs.YAMLOptRecordPath :
            auxFile.SupplementaryOutputs.BitstreamOptRecordPath);
        }
      } else {
        populateOptRecordPathsFromCmdLine();
      }
    } else {
      assert(SILOpts.AuxOptRecordFiles.empty());
      populateOptRecordPathsFromCmdLine();
    }
    return SILOpts;
  };

  auto *mod = Instance.getMainModule();
  if (!opts.InputsAndOutputs.hasPrimaryInputs()) {
    // If there are no primary inputs the compiler is in WMO mode and builds one
    // SILModule for the entire module.
    const PrimarySpecificPaths PSPs =
        Instance.getPrimarySpecificPathsForWholeModuleOptimizationMode();

    std::vector<PrimarySpecificPaths> auxPSPs;
    for (unsigned i = 1; i < opts.InputsAndOutputs.inputCount(); ++i) {
      auto &auxPSP =
        opts.InputsAndOutputs.getPrimarySpecificPathsForRemaining(i);
      auxPSPs.push_back(auxPSP);
    }

    SILOptions SILOpts = getSILOptions(PSPs, auxPSPs);
    IRGenOptions irgenOpts = Invocation.getIRGenOptions();
    auto SM = performASTLowering(mod, Instance.getSILTypes(), SILOpts,
                                 &irgenOpts);
    return performCompileStepsPostSILGen(Instance, std::move(SM), mod, PSPs,
                                         ReturnValue, observer,
                                         CommandLineArgs, auxPSPs);
  }


  std::vector<PrimarySpecificPaths> emptyAuxPSPs;
  // If there are primary source files, build a separate SILModule for
  // each source file, and run the remaining SILOpt-Serialize-IRGen-LLVM
  // once for each such input.
  if (!Instance.getPrimarySourceFiles().empty()) {
    bool result = false;
    for (auto *PrimaryFile : Instance.getPrimarySourceFiles()) {
      const PrimarySpecificPaths PSPs =
          Instance.getPrimarySpecificPathsForSourceFile(*PrimaryFile);
      SILOptions SILOpts = getSILOptions(PSPs, emptyAuxPSPs);
    IRGenOptions irgenOpts = Invocation.getIRGenOptions();
      auto SM = performASTLowering(*PrimaryFile, Instance.getSILTypes(),
                                   SILOpts, &irgenOpts);
      result |= performCompileStepsPostSILGen(Instance, std::move(SM),
                                              PrimaryFile, PSPs, ReturnValue,
                                              observer, CommandLineArgs);
    }

    return result;
  }

  // If there are primary inputs but no primary _source files_, there might be
  // a primary serialized input.
  bool result = false;
  for (FileUnit *fileUnit : mod->getFiles()) {
    if (auto SASTF = dyn_cast<SerializedASTFile>(fileUnit))
      if (opts.InputsAndOutputs.isInputPrimary(SASTF->getFilename())) {
        const PrimarySpecificPaths &PSPs =
            Instance.getPrimarySpecificPathsForPrimary(SASTF->getFilename());
        SILOptions SILOpts = getSILOptions(PSPs, emptyAuxPSPs);
        auto SM = performASTLowering(*SASTF, Instance.getSILTypes(), SILOpts);
        result |= performCompileStepsPostSILGen(Instance, std::move(SM), mod,
                                                PSPs, ReturnValue, observer,
                                                CommandLineArgs);
      }
  }

  return result;
}

static void emitIndexDataForSourceFile(SourceFile *PrimarySourceFile,
                                       const CompilerInstance &Instance);

/// Emits index data for all primary inputs, or the main module.
static void emitIndexData(const CompilerInstance &Instance) {
  llvm::PrettyStackTraceFormat trace("While emitting index data");
  if (Instance.getPrimarySourceFiles().empty()) {
    emitIndexDataForSourceFile(nullptr, Instance);
  } else {
    for (SourceFile *SF : Instance.getPrimarySourceFiles())
      emitIndexDataForSourceFile(SF, Instance);
  }
}

/// Emits all "one-per-module" supplementary outputs that don't depend on
/// anything past type-checking.
static bool emitAnyWholeModulePostTypeCheckSupplementaryOutputs(
    CompilerInstance &Instance) {
  const auto &Context = Instance.getASTContext();
  const auto &Invocation = Instance.getInvocation();
  const FrontendOptions &opts = Invocation.getFrontendOptions();

  // FIXME: Whole-module outputs with a non-whole-module action ought to
  // be disallowed, but the driver implements -index-file mode by generating a
  // regular whole-module frontend command line and modifying it to index just
  // one file (by making it a primary) instead of all of them. If that
  // invocation also has flags to emit whole-module supplementary outputs, the
  // compiler can crash trying to access information for non-type-checked
  // declarations in the non-primary files. For now, prevent those crashes by
  // guarding the emission of whole-module supplementary outputs.
  if (!opts.InputsAndOutputs.isWholeModule())
    return false;

  // Record whether we failed to emit any of these outputs, but keep going; one
  // failure does not mean skipping the rest.
  bool hadAnyError = false;

  if ((!Context.hadError() || opts.AllowModuleWithCompilerErrors) &&
      opts.InputsAndOutputs.hasClangHeaderOutputPath()) {
    std::string BridgingHeaderPathForPrint = Instance.getBridgingHeaderPath();
    if (!BridgingHeaderPathForPrint.empty()) {
      if (opts.BridgingHeaderDirForPrint.has_value()) {
        // User specified preferred directory for including, use that dir.
        llvm::SmallString<32> Buffer(*opts.BridgingHeaderDirForPrint);
        llvm::sys::path::append(Buffer,
          llvm::sys::path::filename(BridgingHeaderPathForPrint));
        BridgingHeaderPathForPrint = (std::string)Buffer;
      }
    }
    hadAnyError |= printAsClangHeaderIfNeeded(
        Instance.getOutputBackend(),
        Invocation.getClangHeaderOutputPathForAtMostOnePrimary(),
        Instance.getMainModule(), BridgingHeaderPathForPrint, opts,
        Invocation.getIRGenOptions(),
        Context.getClangModuleLoader()
            ->getClangPreprocessor()
            .getHeaderSearchInfo());
  }

  // Only want the header if there's been any errors, ie. there's not much
  // point outputting a swiftinterface for an invalid module
  if (Context.hadError())
    return hadAnyError;

  if (opts.InputsAndOutputs.hasModuleInterfaceOutputPath()) {
    hadAnyError |= printModuleInterfaceIfNeeded(
        Instance.getOutputBackend(),
        Invocation.getModuleInterfaceOutputPathForWholeModule(),
        Invocation.getModuleInterfaceOptions(),
        Invocation.getLangOptions(),
        Instance.getMainModule());
  }

  if (opts.InputsAndOutputs.hasPrivateModuleInterfaceOutputPath()) {
    // Copy the settings from the module interface to add SPI printing.
    ModuleInterfaceOptions privOpts = Invocation.getModuleInterfaceOptions();
    privOpts.setInterfaceMode(PrintOptions::InterfaceMode::Private);

    hadAnyError |= printModuleInterfaceIfNeeded(
        Instance.getOutputBackend(),
        Invocation.getPrivateModuleInterfaceOutputPathForWholeModule(),
        privOpts,
        Invocation.getLangOptions(),
        Instance.getMainModule());
  }
  if (opts.InputsAndOutputs.hasPackageModuleInterfaceOutputPath()) {
    // Copy the settings from the module interface to add package decl printing.
    ModuleInterfaceOptions pkgOpts = Invocation.getModuleInterfaceOptions();
    pkgOpts.setInterfaceMode(PrintOptions::InterfaceMode::Package);

    hadAnyError |= printModuleInterfaceIfNeeded(
        Instance.getOutputBackend(),
        Invocation.getPackageModuleInterfaceOutputPathForWholeModule(),
        pkgOpts,
        Invocation.getLangOptions(),
        Instance.getMainModule());
  }

  {
    hadAnyError |= writeTBDIfNeeded(Instance);
  }

  {
    hadAnyError |= writeAPIDescriptorIfNeeded(Instance);
  }

  {
    hadAnyError |= writeModuleSemanticInfoIfNeeded(Instance);
  }

  {
    hadAnyError |= emitConstValuesForWholeModuleIfNeeded(Instance);
  }
  return hadAnyError;
}

static void dumpAPIIfNeeded(const CompilerInstance &Instance) {
  using namespace llvm::sys;
  const auto &Invocation = Instance.getInvocation();
  StringRef OutDir = Invocation.getFrontendOptions().DumpAPIPath;
  if (OutDir.empty())
    return;

  auto getOutPath = [&](SourceFile *SF) -> std::string {
    SmallString<256> Path = OutDir;
    StringRef Filename = SF->getFilename();
    path::append(Path, path::filename(Filename));
    return std::string(Path.str());
  };

  std::unordered_set<std::string> Filenames;

  auto dumpFile = [&](SourceFile *SF) -> bool {
    SmallString<512> TempBuf;
    llvm::raw_svector_ostream TempOS(TempBuf);

    PrintOptions PO = PrintOptions::printInterface(
        Invocation.getFrontendOptions().PrintFullConvention);
    PO.PrintOriginalSourceText = true;
    PO.Indent = 2;
    PO.PrintAccess = false;
    PO.SkipUnderscoredSystemProtocols = true;
    SF->print(TempOS, PO);
    if (TempOS.str().trim().empty())
      return false; // nothing to show.

    std::string OutPath = getOutPath(SF);
    bool WasInserted = Filenames.insert(OutPath).second;
    if (!WasInserted) {
      llvm::errs() << "multiple source files ended up with the same dump API "
                      "filename to write to: " << OutPath << '\n';
      return true;
    }

    std::error_code EC;
    llvm::raw_fd_ostream OS(OutPath, EC, fs::FA_Read | fs::FA_Write);
    if (EC) {
      llvm::errs() << "error opening file '" << OutPath << "': "
                   << EC.message() << '\n';
      return true;
    }

    OS << TempOS.str();
    return false;
  };

  std::error_code EC = fs::create_directories(OutDir);
  if (EC) {
    llvm::errs() << "error creating directory '" << OutDir << "': "
                 << EC.message() << '\n';
    return;
  }

  for (auto *FU : Instance.getMainModule()->getFiles()) {
    if (auto *SF = dyn_cast<SourceFile>(FU))
      if (dumpFile(SF))
        return;
  }
}

static bool shouldEmitIndexData(const CompilerInvocation &Invocation) {
  const auto &opts = Invocation.getFrontendOptions();
  auto action = opts.RequestedAction;

  if (action == FrontendOptions::ActionType::CompileModuleFromInterface &&
      opts.ExplicitInterfaceBuild) {
    return true;
  }

  // FIXME: This predicate matches the status quo, but there's no reason
  // indexing cannot run for actions that do not require stdlib e.g. to better
  // facilitate tests.
  return FrontendOptions::doesActionRequireSwiftStandardLibrary(action);
}

static void emitSymbolGraph(const CompilerInstance &Instance) {
  llvm::PrettyStackTraceFormat trace("While emitting symbol graph");
  symbolgraphgen::emitSymbolGraphForModule(
      Instance.getMainModule(),
      Instance.getInvocation().getSymbolGraphOptions());
}

static bool shouldEmitSymbolGraph(const CompilerInvocation &Invocation) {
  const auto &opts = Invocation.getFrontendOptions();
  if (Invocation.getSymbolGraphOptions().OutputDir.empty())
    return false;
  // Only actions that typecheck the whole module can produce a symbol graph.
  if (!FrontendOptions::doesActionTypeCheckWholeModule(opts.RequestedAction))
    return false;
  // For module-emitting actions, the symbol graph is produced as part of
  // serialization instead.
  if (opts.InputsAndOutputs.hasModuleOutputPath())
    return false;
  return opts.InputsAndOutputs.isWholeModule();
}

/// Perform any actions that must have access to the ASTContext, and need to be
/// delayed until the Swift compile pipeline has finished. This may be called
/// before or after LLVM depending on when the ASTContext gets freed.
static void performEndOfPipelineActions(CompilerInstance &Instance) {
  assert(Instance.hasASTContext());
  auto &ctx = Instance.getASTContext();
  const auto &Invocation = Instance.getInvocation();
  const auto &opts = Invocation.getFrontendOptions();

  // Report AST stats if needed.
  if (auto *stats = ctx.Stats)
    countASTStats(*stats, Instance);

  // Report mangling stats if there was no error.
  if (!ctx.hadError())
    Mangle::printManglingStats();

  Instance.emitEndOfPipelineDebuggingOutput();

  // Make sure we didn't load a module during a parse-only invocation, unless
  // it's -emit-imported-modules, which can load modules.
  auto action = opts.RequestedAction;
  if (FrontendOptions::shouldActionOnlyParse(action) &&
      !ctx.getLoadedModules().empty() &&
      action != FrontendOptions::ActionType::EmitImportedModules) {
    assert(ctx.getNumLoadedModules() == 1 &&
           "Loaded a module during parse-only");
    assert(ctx.getLoadedModules().begin()->second == Instance.getMainModule());
  }

  if (!opts.AllowModuleWithCompilerErrors) {
    // Verify the AST for all the modules we've loaded.
    ctx.verifyAllLoadedModules();

    // Verify generic signatures if we've been asked to.
    verifyGenericSignaturesIfNeeded(Invocation.getFrontendOptions(), ctx);
  }

  // Emit any additional outputs that we only need for a successful compilation.
  // We don't want to unnecessarily delay getting any errors back to the user.
  if (!ctx.hadError()) {
    emitLoadedModuleTraceForAllPrimariesIfNeeded(
        Instance.getMainModule(), Instance.getDependencyTracker(), opts);

    dumpAPIIfNeeded(Instance);
    swift::emitFineModuleTraceIfNeeded(Instance, opts);
  }

  // Contains the hadError checks internally, we still want to output the
  // Objective-C header when there's errors and currently allowing them
  emitAnyWholeModulePostTypeCheckSupplementaryOutputs(Instance);

  // Verify reference dependencies of the current compilation job. Note this
  // must be run *before* verifying diagnostics so that the former can be tested
  // via the latter.
  if (opts.EnableIncrementalDependencyVerifier) {
    if (!Instance.getPrimarySourceFiles().empty()) {
      swift::verifyDependencies(Instance.getSourceMgr(),
                                Instance.getPrimarySourceFiles());
    } else {
      swift::verifyDependencies(Instance.getSourceMgr(),
                                Instance.getMainModule()->getFiles());
    }
  }

  if (Invocation.getLangOptions()
          .EnableExperimentalEagerClangModuleDiagnostics) {

    // A consumer meant to import all visible declarations.
    class EagerConsumer : public VisibleDeclConsumer {
    public:
      virtual void
      foundDecl(ValueDecl *VD, DeclVisibilityKind Reason,
                DynamicLookupInfo dynamicLookupInfo = {}) override {
        if (auto *IDC = dyn_cast<IterableDeclContext>(VD)) {
          (void)IDC->getMembers();
        }
      }
    };

    EagerConsumer consumer;
    for (auto module : ctx.getLoadedModules()) {
      // None of the passed parameter have an effect, we just need to trigger
      // imports.
      module.second->lookupVisibleDecls(/*Access Path*/ {}, consumer,
                                        NLKind::QualifiedLookup);
    }
  }

  if (shouldEmitIndexData(Invocation)) {
    emitIndexData(Instance);
  }

  if (!ctx.hadError() && shouldEmitSymbolGraph(Invocation)) {
    emitSymbolGraph(Instance);
  }

  // Emit Swiftdeps for every file in the batch.
  emitSwiftdepsForAllPrimaryInputsIfNeeded(Instance);

  // Emit Make-style dependencies.
  emitMakeDependenciesIfNeeded(Instance);

  // Emit extracted constant values for every file in the batch
  emitConstValuesForAllPrimaryInputsIfNeeded(Instance);

  // Make sure we emitted an error if we encountered an invalid conformance.
  // This is important since `ASTContext::hadError` accounts for delayed
  // conformance diags, so we need to ensure we don't exit with a non-zero exit
  // code without emitting any error.
  ASSERT(ctx.Diags.hadAnyError() || !ctx.hasDelayedConformanceErrors() &&
         "Encountered invalid conformance without emitting error?");
}

static bool printSwiftVersion(const CompilerInvocation &Invocation) {
  llvm::outs() << version::getSwiftFullVersion(
                      version::Version::getCurrentLanguageVersion())
               << '\n';
  llvm::outs() << "Target: " << Invocation.getLangOptions().Target.str()
               << '\n';
  if (!llvm::cl::getCompilerBuildConfig().empty())
    llvm::cl::printBuildConfig(llvm::outs());
  return false;
}

static void printSingleFrontendOpt(llvm::opt::OptTable &table, options::ID id,
                                   llvm::raw_ostream &OS) {
  if (table.getOption(id).hasFlag(options::FrontendOption) ||
      table.getOption(id).hasFlag(options::AutolinkExtractOption) ||
      table.getOption(id).hasFlag(options::ModuleWrapOption) ||
      table.getOption(id).hasFlag(options::SwiftSymbolGraphExtractOption) ||
      table.getOption(id).hasFlag(options::SwiftSynthesizeInterfaceOption) ||
      table.getOption(id).hasFlag(options::SwiftAPIDigesterOption)) {
    auto name = StringRef(table.getOptionName(id));
    if (!name.empty()) {
      OS << "    \"" << name << "\",\n";
    }
  }
}

static bool printSwiftArguments(CompilerInstance &instance) {
  ASTContext &context = instance.getASTContext();
  const CompilerInvocation &invocation = instance.getInvocation();
  const FrontendOptions &opts = invocation.getFrontendOptions();
  std::string path = opts.InputsAndOutputs.getSingleOutputFilename();
  std::error_code EC;
  llvm::raw_fd_ostream out(path, EC, llvm::sys::fs::OF_None);

  if (out.has_error() || EC) {
    context.Diags.diagnose(SourceLoc(), diag::error_opening_output, path,
                           EC.message());
    out.clear_error();
    return true;
  }
  std::unique_ptr<llvm::opt::OptTable> table = createSwiftOptTable();

  out << "{\n";
  SWIFT_DEFER {
    out << "}\n";
  };
  out << "  \"SupportedArguments\": [\n";
#define OPTION(...)                                                            \
  printSingleFrontendOpt(*table,                                               \
                         swift::options::LLVM_MAKE_OPT_ID(__VA_ARGS__), out);
#include "swift/Option/Options.inc"
#undef OPTION
  out << "    \"LastOption\"\n";
  out << "  ],\n";
  out << "  \"SupportedFeatures\": [\n";
  // Print supported feature names here.
  out << "    \"LastFeature\"\n";
  out << "  ]\n";
  return false;
}

static bool
withSemanticAnalysis(CompilerInstance &Instance, FrontendObserver *observer,
                     llvm::function_ref<bool(CompilerInstance &)> cont,
                     bool runDespiteErrors = false) {
  const auto &Invocation = Instance.getInvocation();
  const auto &opts = Invocation.getFrontendOptions();
  assert(!FrontendOptions::shouldActionOnlyParse(opts.RequestedAction) &&
         "Action may only parse, but has requested semantic analysis!");

  Instance.performSema();
  if (observer)
    observer->performedSemanticAnalysis(Instance);

  switch (opts.CrashMode) {
  case FrontendOptions::DebugCrashMode::AssertAfterTypeChecking:
    debugFailWithAssertion();
    return true;
  case FrontendOptions::DebugCrashMode::CrashAfterTypeChecking:
    debugFailWithCrash();
    return true;
  case FrontendOptions::DebugCrashMode::None:
    break;
  }

  (void)migrator::updateCodeAndEmitRemapIfNeeded(&Instance);

  bool hadError = Instance.getASTContext().hadError()
                      && !opts.AllowModuleWithCompilerErrors;
  if (hadError && !runDespiteErrors)
    return true;

  return cont(Instance) || hadError;
}

static bool performScanDependencies(CompilerInstance &Instance) {
  if (Instance.getInvocation().getFrontendOptions().ImportPrescan)
    return dependencies::prescanDependencies(Instance);
  else
    return dependencies::scanDependencies(Instance);
}

static bool performParseOnly(ModuleDecl &MainModule) {
  // A -parse invocation only cares about the side effects of parsing, so
  // force the parsing of all the source files.
  for (auto *file : MainModule.getFiles()) {
    if (auto *SF = dyn_cast<SourceFile>(file))
      (void)SF->getTopLevelDecls();
  }
  return MainModule.getASTContext().hadError();
}

static bool performAction(CompilerInstance &Instance, int &ReturnValue,
                          FrontendObserver *observer,
                          ArrayRef<const char *> CommandLineArgs) {
  const auto &opts = Instance.getInvocation().getFrontendOptions();
  switch (Instance.getInvocation().getFrontendOptions().RequestedAction) {
  // MARK: Trivial Actions
  case FrontendOptions::ActionType::NoneAction:
    return Instance.getASTContext().hadError();
  case FrontendOptions::ActionType::PrintVersion:
    return printSwiftVersion(Instance.getInvocation());
  case FrontendOptions::ActionType::PrintArguments:
    return printSwiftArguments(Instance);
  case FrontendOptions::ActionType::REPL:
    llvm::report_fatal_error("Compiler-internal integrated REPL has been "
                             "removed; use the LLDB-enhanced REPL instead.");

  // MARK: Actions for Clang and Clang Modules
  case FrontendOptions::ActionType::EmitPCH:
    return precompileBridgingHeader(Instance);
  case FrontendOptions::ActionType::EmitPCM:
    return precompileClangModule(Instance);
  case FrontendOptions::ActionType::DumpPCM:
    return dumpPrecompiledClangModule(Instance);
  case FrontendOptions::ActionType::EmitPolyglotAST:
    return printPolyglotAST(Instance);

  // MARK: Module Interface Actions
  case FrontendOptions::ActionType::CompileModuleFromInterface:
  case FrontendOptions::ActionType::TypecheckModuleFromInterface:
    return buildModuleFromInterface(Instance);

  // MARK: Actions that Dump
  case FrontendOptions::ActionType::DumpParse:
    return dumpAST(Instance, ASTDumpMemberLoading::Parsed);
  case FrontendOptions::ActionType::DumpAST:
    return withSemanticAnalysis(
        Instance, observer,
        [](CompilerInstance &Instance) {
          return dumpAST(Instance, ASTDumpMemberLoading::TypeChecked);
        },
        /*runDespiteErrors=*/true);
  case FrontendOptions::ActionType::PrintAST:
    return withSemanticAnalysis(
        Instance, observer, [](CompilerInstance &Instance) {
          Instance.getPrimaryOrMainSourceFile().print(
              llvm::outs(), PrintOptions::printEverything());
          return Instance.getASTContext().hadError();
        });
  case FrontendOptions::ActionType::PrintASTDecl:
    return withSemanticAnalysis(
        Instance, observer, [](CompilerInstance &Instance) {
          Instance.getPrimaryOrMainSourceFile().print(
              llvm::outs(), PrintOptions::printDeclarations());
          return Instance.getASTContext().hadError();
        });
  case FrontendOptions::ActionType::DumpScopeMaps:
    return withSemanticAnalysis(
        Instance, observer,
        [](CompilerInstance &Instance) {
          return dumpAndPrintScopeMap(Instance,
                                      Instance.getPrimaryOrMainSourceFile());
        },
        /*runDespiteErrors=*/true);
  case FrontendOptions::ActionType::DumpInterfaceHash:
    Instance.getPrimaryOrMainSourceFile().dumpInterfaceHash(llvm::errs());
    return Instance.getASTContext().hadError();
  case FrontendOptions::ActionType::EmitImportedModules:
    return emitImportedModules(Instance.getMainModule(), opts,
                               Instance.getOutputBackend());

  // MARK: Dependency Scanning Actions
  case FrontendOptions::ActionType::ScanDependencies:
    return performScanDependencies(Instance);

  // MARK: General Compilation Actions
  case FrontendOptions::ActionType::Parse:
    return performParseOnly(*Instance.getMainModule());
  case FrontendOptions::ActionType::ResolveImports:
    return Instance.performParseAndResolveImportsOnly();
  case FrontendOptions::ActionType::Typecheck:
    return withSemanticAnalysis(Instance, observer,
                                [](CompilerInstance &Instance) {
                                  return Instance.getASTContext().hadError();
                                });
  case FrontendOptions::ActionType::Immediate: {
#if SWIFT_BUILD_IMMEDIATE_MODE
    const auto &Ctx = Instance.getASTContext();
    if (Ctx.LangOpts.hasFeature(Feature::LazyImmediate)) {
      ReturnValue = RunImmediatelyFromAST(Instance);
      return Ctx.hadError();
    }
#endif
    return withSemanticAnalysis(
        Instance, observer, [&](CompilerInstance &Instance) {
          assert(FrontendOptions::doesActionGenerateSIL(opts.RequestedAction) &&
                 "All actions not requiring SILGen must have been handled!");
          return performCompileStepsPostSema(Instance, ReturnValue, observer,
                                             CommandLineArgs);
        });
  }
  case FrontendOptions::ActionType::EmitSILGen:
  case FrontendOptions::ActionType::EmitSILGenOSSA:
  case FrontendOptions::ActionType::EmitSIBGen:
  case FrontendOptions::ActionType::EmitSIL:
  case FrontendOptions::ActionType::EmitLoweredSIL:
  case FrontendOptions::ActionType::EmitSIB:
  case FrontendOptions::ActionType::EmitModuleOnly:
  case FrontendOptions::ActionType::MergeModules:
  case FrontendOptions::ActionType::EmitAssembly:
  case FrontendOptions::ActionType::EmitIRGen:
  case FrontendOptions::ActionType::EmitIR:
  case FrontendOptions::ActionType::EmitBC:
  case FrontendOptions::ActionType::EmitObject:
  case FrontendOptions::ActionType::DumpTypeInfo:
    return withSemanticAnalysis(
        Instance, observer, [&](CompilerInstance &Instance) {
          assert(FrontendOptions::doesActionGenerateSIL(opts.RequestedAction) &&
                 "All actions not requiring SILGen must have been handled!");
          return performCompileStepsPostSema(Instance, ReturnValue, observer,
                                             CommandLineArgs);
        });
  }

  assert(false && "Unhandled case in performCompile!");
  return Instance.getASTContext().hadError();
}

/// Try replay the compiler result from cache.
///
/// Return true if all the outputs are fetched from cache. Otherwise, return
/// false and will not replay any output.
static bool tryReplayCompilerResults(CompilerInstance &Instance) {
  if (!Instance.supportCaching() ||
      Instance.getInvocation().getCASOptions().CacheSkipReplay)
    return false;

  assert(Instance.getCompilerBaseKey() &&
         "Instance is not setup correctly for replay");

  auto *CDP = Instance.getCachingDiagnosticsProcessor();
  assert(CDP && "CachingDiagnosticsProcessor needs to be setup for replay");

  // Don't capture diagnostics from replay.
  CDP->endDiagnosticCapture();

  bool replayed = replayCachedCompilerOutputs(
      Instance.getObjectStore(), Instance.getActionCache(),
      *Instance.getCompilerBaseKey(), Instance.getDiags(),
      Instance.getInvocation().getFrontendOptions(), *CDP,
      Instance.getInvocation().getCASOptions().EnableCachingRemarks,
      Instance.getInvocation().getIRGenOptions().UseCASBackend,
      Instance.getInvocation().getCASOptions().WriteOutputHashXAttr);

  // If we didn't replay successfully, re-start capture.
  if (!replayed)
    CDP->startDiagnosticCapture();

  return replayed;
}

/// Compute the location, relative to the reproducer directory, that is used to
/// store \p path inside \p subDir. The original directory structure is
/// preserved so files that share a base name don't collide. The root name, if
/// any, becomes a directory of its own, e.g. `C:\dir\file` is stored as
/// `<subDir>\C\dir\file`, since it cannot appear as-is inside a path.
static std::string getReproducerRelativePath(StringRef subDir, StringRef path) {
  llvm::SmallString<256> absolute(path);
  llvm::sys::fs::make_absolute(absolute);
  llvm::sys::path::remove_dots(absolute, /*remove_dot_dot=*/true);

  llvm::SmallString<8> rootName;
  for (char c : llvm::sys::path::root_name(absolute))
    if (c != ':' && !llvm::sys::path::is_separator(c))
      rootName.push_back(c);

  llvm::SmallString<256> relative(subDir);
  if (!rootName.empty())
    llvm::sys::path::append(relative, StringRef(rootName));
  llvm::sys::path::append(relative, llvm::sys::path::relative_path(absolute));
  return std::string(relative);
}

/// Whether an input of \p type is a source file that is worth capturing as a
/// regular file inside the reproducer, so it can be edited while reducing.
static bool isCapturableReproducerInput(file_types::ID type) {
  switch (type) {
  case file_types::TY_Swift:
  case file_types::TY_SIL:
  case file_types::TY_SIB:
  case file_types::TY_SwiftModuleInterfaceFile:
  case file_types::TY_PrivateSwiftModuleInterfaceFile:
  case file_types::TY_PackageSwiftModuleInterfaceFile:
    return true;
  default:
    return false;
  }
}

/// Whether \p opt names an output that the reproducer should redirect into its
/// own directory, so running the reproducer doesn't overwrite the outputs of
/// the original invocation.
///
/// Note this doesn't cover `-index-unit-output-path`, which names the output
/// path recorded in the index data rather than a file that gets written.
static bool isReproducerOutputOption(const llvm::opt::Option &opt) {
  switch (opt.getID()) {
  case options::OPT_o:
  case options::OPT_index_store_path:
  // The supplementary outputs that are only known to the frontend don't carry
  // the `SupplementaryOutput` flag.
  case options::OPT_dump_api_path:
  case options::OPT_emit_abi_descriptor_path:
  case options::OPT_emit_dependencies_path:
  case options::OPT_emit_fixits_path:
  case options::OPT_emit_module_doc_path:
  case options::OPT_emit_module_semantic_info_path:
  case options::OPT_emit_reference_dependencies_path:
  case options::OPT_emit_variant_abi_descriptor_path:
  case options::OPT_emit_variant_module_doc_path:
    return true;
  default:
    return opt.hasFlag(options::SupplementaryOutput) &&
           opt.hasFlag(options::ArgumentIsPath);
  }
}

/// Whether the value of \p opt is a directory rather than a file.
static bool isReproducerOutputDirOption(const llvm::opt::Option &opt) {
  return opt.matches(options::OPT_index_store_path) ||
         opt.matches(options::OPT_dump_api_path) ||
         opt.matches(options::OPT_emit_symbol_graph_dir) ||
         opt.matches(options::OPT_sil_output_dir) ||
         opt.matches(options::OPT_ir_output_dir);
}

/// Generate reproducer.
///
/// Return false if reproducer generation has error.
static bool generateReproducer(CompilerInstance &Instance,
                               ArrayRef<const char *> Args) {
  if (!Instance.supportCaching()) {
    Instance.getDiags().diagnose(SourceLoc(),
                                 diag::error_gen_reproducer_not_caching);
    return true;
  }

  // The reproducer is written to its own directory, outside of the outputs of
  // the compilation.
  auto BypassSandbox = llvm::sys::sandbox::scopedDisable();

  auto &upstream = Instance.getObjectStore();
  auto &diags = Instance.getDiags();
  auto &casOpts = Instance.getInvocation().getCASOptions();

  // Create a temp directory for reproducer.
  llvm::SmallString<256> reproDir(
      Instance.getInvocation().getFrontendOptions().GenReproducerDir);
  if (!reproDir.empty()) {
    if (!llvm::sys::fs::is_directory(reproDir)) {
      auto errCode = llvm::sys::fs::create_directory(reproDir);
      if (errCode) {
        diags.diagnose(SourceLoc(), diag::error_cannot_create_reproducer_dir,
                       reproDir, errCode.message());
        return true;
      }
    }
  } else {
    auto errCode =
        llvm::sys::fs::createUniqueDirectory("swift-reproducer", reproDir);
    if (errCode) {
      Instance.getDiags().diagnose(SourceLoc(),
                                   diag::error_cannot_create_reproducer_dir,
                                   reproDir, errCode.message());
      return true;
    }
  }

  // Create a CAS for all the inputs.
  llvm::SmallString<256> casPath(reproDir);
  llvm::sys::path::append(casPath, "cas");
  clang::CASOptions newCAS;
  newCAS.CASPath = casPath.str();
  newCAS.PluginPath = casOpts.Config.PluginPath;
  newCAS.PluginOptions = casOpts.Config.PluginOptions;
  auto db = newCAS.CASConfiguration::createDatabases();
  if (!db) {
    diags.diagnose(SourceLoc(), diag::error_cas_initialization,
                   toString(db.takeError()));
    return true;
  }

  llvm::StringMap<const char *> argsToUpdate;
  llvm::BumpPtrAllocator alloc;
  llvm::StringSaver argSaver(alloc);
  auto newArgs = Args.vec();
  bool hadError = false;

  // Everything the reproducer owns lives inside the reproducer directory and is
  // addressed relative to it, so the directory as a whole can be relocated. The
  // reproducer is meant to be run with that directory as working directory.
  auto writeReproducerFile = [&](StringRef relativePath,
                                 StringRef content) -> bool {
    llvm::SmallString<256> destPath(reproDir);
    llvm::sys::path::append(destPath, relativePath);
    auto destDir = llvm::sys::path::parent_path(destPath);
    if (auto errCode = llvm::sys::fs::create_directories(destDir)) {
      diags.diagnose(SourceLoc(), diag::error_cannot_create_reproducer_dir,
                     destDir, errCode.message());
      hadError = true;
      return true;
    }
    std::error_code errCode;
    llvm::raw_fd_ostream os(destPath, errCode, llvm::sys::fs::OF_None);
    if (errCode) {
      diags.diagnose(SourceLoc(), diag::error_cannot_write_reproducer_file,
                     destPath, errCode.message());
      hadError = true;
      return true;
    }
    os << content;
    return false;
  };

  // Input files can be provided by the CAS file system, while file lists and
  // output file maps are always read from disk.
  auto readInputFile =
      [&](StringRef path) -> std::unique_ptr<llvm::MemoryBuffer> {
    if (auto buffer =
            Instance.getSourceMgr().getFileSystem()->getBufferForFile(path))
      return std::move(*buffer);
    if (auto buffer = llvm::MemoryBuffer::getFile(path))
      return std::move(*buffer);
    return nullptr;
  };

  // Capture an input file as a regular file inside the reproducer directory so
  // it can be edited when reducing the reproducer. Returns the new path, or
  // nullptr if the file couldn't be captured.
  llvm::StringMap<const char *> capturedInputs;
  auto captureInput = [&](StringRef path) -> const char * {
    if (path.empty() || path == "-")
      return nullptr;

    auto captured = capturedInputs.find(path);
    if (captured != capturedInputs.end())
      return captured->second;

    auto buffer = readInputFile(path);
    if (!buffer) {
      diags.diagnose(SourceLoc(), diag::warn_cannot_capture_reproducer_file,
                     path, "cannot read file");
      return nullptr;
    }
    auto relativePath = getReproducerRelativePath("inputs", path);
    if (writeReproducerFile(relativePath, buffer->getBuffer()))
      return nullptr;

    auto *newPath = argSaver.save(relativePath).data();
    capturedInputs[path] = newPath;
    return newPath;
  };

  // Compute a path inside the reproducer directory for an output file and
  // create the directory it lives in.
  llvm::StringMap<std::string> redirectedOutputs;
  auto redirectOutput = [&](StringRef path, bool isDirectory) -> std::string {
    if (path.empty() || path == "-")
      return path.str();

    auto redirected = redirectedOutputs.find(path);
    if (redirected != redirectedOutputs.end())
      return redirected->second;

    auto relativePath = getReproducerRelativePath("outputs", path);
    llvm::SmallString<256> outputDir(reproDir);
    llvm::sys::path::append(
        outputDir, isDirectory ? StringRef(relativePath)
                               : llvm::sys::path::parent_path(relativePath));
    if (auto errCode = llvm::sys::fs::create_directories(outputDir)) {
      diags.diagnose(SourceLoc(), diag::error_cannot_create_reproducer_dir,
                     outputDir, errCode.message());
      hadError = true;
      return path.str();
    }
    redirectedOutputs[path] = relativePath;
    return relativePath;
  };

  // Capture all the source inputs on disk and rewrite the paths that refer to
  // them. Note the file lists that carry input paths are rewritten below.
  const auto &inputsAndOutputs =
      Instance.getInvocation().getFrontendOptions().InputsAndOutputs;
  bool capturedAllInputs = inputsAndOutputs.hasInputs();
  for (const auto &input : inputsAndOutputs.getAllInputs()) {
    const char *newPath = isCapturableReproducerInput(input.getType())
                              ? captureInput(input.getFileName())
                              : nullptr;
    if (!newPath) {
      capturedAllInputs = false;
      continue;
    }
    argsToUpdate[input.getFileName()] = newPath;
  }

  // Import all dependencies.
  auto importID = [&](StringRef str) {
    if (str.empty())
      return true;

    auto id = upstream.parseID(str);
    if (!id) {
      diags.diagnose(SourceLoc(), diag::error_invalid_cas_id, str,
                     toString(id.takeError()));
      return true;
    }
    auto ref = upstream.getReference(*id);
    if (!ref) {
      diags.diagnose(SourceLoc(), diag::error_load_input_from_cas, str);
      return true;
    }

    auto imported = db->first->importObject(upstream, *ref);
    if (!imported) {
      diags.diagnose(SourceLoc(), diag::error_cas, "import input dependency",
                     toString(imported.takeError()));
      return true;
    }

    auto newID = db->first->getID(*imported).toString();
    if (newID != str)
      argsToUpdate[str] = argSaver.save(newID).data();

    return false;
  };

  auto importKey = [&](StringRef key) -> std::optional<std::string> {
    if (key.empty())
      return std::nullopt;

    auto id = upstream.parseID(key);
    if (!id) {
      diags.diagnose(SourceLoc(), diag::error_invalid_cas_id, key,
                     toString(id.takeError()));
      return std::nullopt;
    }
    auto ref = upstream.getReference(*id);
    if (!ref) {
      diags.diagnose(SourceLoc(), diag::error_load_input_from_cas, key);
      return std::nullopt;
    }
    // Import the entire key. This also imports all the CAS objects referenced
    // by the key, e.g. the include tree for the dependency.
    auto imported = db->first->importObject(upstream, *ref);
    if (!imported) {
      diags.diagnose(SourceLoc(), diag::error_cas, "import input dependency",
                     toString(imported.takeError()));
      return std::nullopt;
    }
    // Import the value.
    auto result = Instance.getActionCache().get(*id);
    if (!result) {
      diags.diagnose(SourceLoc(), diag::error_cas, "lookup key dependency",
                     toString(result.takeError()));
      return std::nullopt;
    }
    // Missing value in the action cache, this will result in a failed lookup
    // later in the compilation so the reproducer is going to skip this entry.
    if (!*result)
      return std::nullopt;

    auto value = upstream.getReference(**result);
    if (!value)
      return std::nullopt;

    auto newValue = db->first->importObject(upstream, *value);
    if (!newValue) {
      diags.diagnose(SourceLoc(), diag::error_cas, "import value dependency",
                     toString(newValue.takeError()));
      return std::nullopt;
    }

    if (auto err = db->second->put(db->first->getID(*imported),
                                   db->first->getID(*newValue))) {
      diags.diagnose(SourceLoc(), diag::error_cas,
                     "associate key/value dependency",
                     toString(std::move(err)));
      return std::nullopt;
    }

    return db->first->getID(*imported).toString();
  };

  auto mapKey = [&](StringRef key) {
    auto imported = importKey(key);
    if (!imported)
      return true;

    if (*imported != key)
      argsToUpdate[key] = argSaver.save(*imported).data();

    return false;
  };

  importID(casOpts.ClangIncludeTree);
  importID(casOpts.ClangIncludeTreeFileList);

  // The input file is captured on disk instead, so the cache key that carries
  // its content is no longer needed. Only drop it when an include tree keeps
  // providing a CAS file system, which caching requires.
  bool dropInputFileKey = !casOpts.InputFileKey.empty() && capturedAllInputs &&
                          casOpts.HasImmutableFileSystem;
  if (!dropInputFileKey)
    mapKey(casOpts.InputFileKey);
  mapKey(casOpts.BridgingHeaderPCHCacheKey);

  // Import module dependencies.
  // If building clang/swift modules, the module dependencies are passed on
  // command-line.
  for (auto &mod : Instance.getInvocation()
                       .getSearchPathOptions()
                       .ExplicitSwiftModuleInputs)
    importKey(mod.second);

  const auto &clangArgs =
      Instance.getInvocation().getClangImporterOptions().ExtraArgs;
  for (auto xcc = clangArgs.begin(); xcc != clangArgs.end(); ++xcc) {
    if (*xcc == "-fmodule-file-cache-key") {
      // The clang module key is passed via: -fmodule-file-cache-key <PATH>
      // <KEY>.
      if (++xcc == clangArgs.end())
        continue;
      if (++xcc == clangArgs.end())
        continue;
      importKey(*xcc);
    }
  }

  // If building current module, the module dependencies are passed inside
  // explicit module map json file.
  auto &mapOpts = Instance.getInvocation()
                      .getSearchPathOptions()
                      .ExplicitSwiftModuleMapPath;
  if (!mapOpts.empty()) {
    auto mapID = upstream.parseID(mapOpts);
    if (!mapID) {
      diags.diagnose(SourceLoc(), diag::error_invalid_cas_id, mapOpts,
                     toString(mapID.takeError()));
      return true;
    }
    auto mapProxy = upstream.getProxy(*mapID);
    if (!mapProxy) {
      diags.diagnose(SourceLoc(), diag::error_cas, "load module map",
                     toString(mapProxy.takeError()));
      return true;
    }
    auto map = llvm::json::parse(mapProxy->getData());
    if (!map) {
      llvm::handleAllErrors(
          map.takeError(), [&diags, &mapOpts](const llvm::json::ParseError &E) {
            diags.diagnose(SourceLoc(),
                           diag::explicit_swift_module_map_corrupted, mapOpts,
                           E.message());
          });
      return true;
    }
    if (auto array = map->getAsArray()) {
      for (auto &entry : *array) {
        if (auto dep = entry.getAsObject()) {
          for (auto &obj : *dep) {
            if (obj.first == "moduleCacheKey" ||
                obj.first == "clangModuleCacheKey") {
              if (auto dep = obj.second.getAsString())
                importKey(*dep);
            }
          }
        }
      }
    }

    // Import explicit module map.
    auto newMapRef = db->first->storeFromString({}, mapProxy->getData());
    if (!newMapRef) {
      diags.diagnose(SourceLoc(), diag::error_cas, "store module map",
                     toString(newMapRef.takeError()));
      return true;
    }
    auto newMapArg = db->first->getID(*newMapRef).toString();
    if (newMapArg != mapOpts)
      argsToUpdate[mapOpts] = argSaver.save(newMapArg).data();
  }

  // Parse the command-line so the options carrying a file list or an output
  // path can be found and rewritten. This has to happen before any option is
  // dropped below, since the rewriting is done by argument index.
  unsigned missingIndex, missingCount;
  std::unique_ptr<llvm::opt::OptTable> optTable = createSwiftOptTable();
  llvm::opt::InputArgList parsedArgs = optTable->ParseArgs(
      Args, missingIndex, missingCount, options::FrontendOption);

  auto setArgValue = [&](const llvm::opt::Arg *arg, StringRef value) {
    unsigned index = arg->getIndex();
    if (StringRef(newArgs[index]) == arg->getSpelling()) {
      // Separate spelling, e.g. `-o file`.
      ASSERT(index + 1 < newArgs.size());
      newArgs[index + 1] = argSaver.save(value).data();
    } else {
      // Joined spelling, e.g. `-ofile`.
      newArgs[index] = argSaver.save(arg->getSpelling() + value).data();
    }
  };

  // Copy a file list into the reproducer directory, remapping each of its
  // entries, and point the command-line at the copy.
  auto captureFileList =
      [&](const llvm::opt::Arg *arg,
          llvm::function_ref<std::string(StringRef)> remapEntry) {
        StringRef path = arg->getValue();
        auto buffer = llvm::MemoryBuffer::getFile(path);
        if (!buffer) {
          diags.diagnose(SourceLoc(), diag::warn_cannot_capture_reproducer_file,
                         path, buffer.getError().message());
          return;
        }
        std::string content;
        llvm::raw_string_ostream contentOS(content);
        for (StringRef entry :
             llvm::make_range(llvm::line_iterator(**buffer), {}))
          contentOS << remapEntry(entry) << "\n";

        auto relativePath = getReproducerRelativePath("inputs", path);
        if (!writeReproducerFile(relativePath, content))
          setArgValue(arg, relativePath);
      };

  for (const auto *arg : parsedArgs.filtered(options::OPT_filelist,
                                             options::OPT_primary_filelist))
    captureFileList(arg, [&](StringRef entry) {
      auto captured = capturedInputs.find(entry);
      return captured == capturedInputs.end() ? entry.str()
                                              : std::string(captured->second);
    });

  for (const auto *arg : parsedArgs.filtered(options::OPT_output_filelist))
    captureFileList(arg, [&](StringRef entry) {
      return redirectOutput(entry, /*isDirectory=*/false);
    });

  // The index unit output paths only name the outputs in the index data, so
  // they are copied over as they are.
  for (const auto *arg :
       parsedArgs.filtered(options::OPT_index_unit_output_path_filelist))
    captureFileList(arg, [](StringRef entry) { return entry.str(); });

  // Redirect the outputs that are named directly on the command-line.
  for (const auto *arg : parsedArgs) {
    const auto &opt = arg->getOption();
    if (!isReproducerOutputOption(opt) || arg->getNumValues() != 1)
      continue;
    setArgValue(
        arg, redirectOutput(arg->getValue(), isReproducerOutputDirOption(opt)));
  }

  // The supplementary output file map is keyed by the input files and points at
  // the outputs, so it needs both halves of the rewriting.
  if (const auto *arg =
          parsedArgs.getLastArg(options::OPT_supplementary_output_file_map)) {
    StringRef path = arg->getValue();
    auto outputFileMap =
        OutputFileMap::loadFromPath(path, /*workingDirectory=*/"");
    if (!outputFileMap) {
      diags.diagnose(SourceLoc(), diag::warn_cannot_capture_reproducer_file,
                     path, toString(outputFileMap.takeError()));
    } else {
      OutputFileMap newOutputFileMap;
      std::vector<std::string> newInputs;
      auto addEntry = [&](StringRef input) {
        auto captured = capturedInputs.find(input);
        newInputs.push_back(captured == capturedInputs.end()
                                ? input.str()
                                : std::string(captured->second));
        const auto *outputs = outputFileMap->getOutputMapForInput(input);
        // Leave inputs without any output out of the new map; they are written
        // back as an empty entry.
        if (!outputs || outputs->empty())
          return;
        auto &newOutputs =
            newOutputFileMap.getOrCreateOutputMapForInput(newInputs.back());
        for (const auto &output : *outputs)
          newOutputs[output.first] =
              redirectOutput(output.second, /*isDirectory=*/false);
      };
      for (const auto &input : inputsAndOutputs.getAllInputs())
        addEntry(input.getFileName());
      // A map can also carry a single entry for the entire compilation.
      if (outputFileMap->getOutputMapForSingleOutput())
        addEntry(StringRef());

      std::vector<StringRef> newInputRefs(newInputs.begin(), newInputs.end());
      std::string content;
      llvm::raw_string_ostream contentOS(content);
      newOutputFileMap.write(contentOS, newInputRefs);

      auto relativePath = getReproducerRelativePath("inputs", path);
      if (!writeReproducerFile(relativePath, content))
        setArgValue(arg, relativePath);
    }
  }

  // Finish capturing inputs. If there are errors, error out before handling
  // command-line arguments.
  if (hadError)
    return true;

  // `-debug-module-self-key` embeds the cache key of the compilation into the
  // debug info, which requires caching. Pass the key of the original
  // compilation explicitly instead so the reproducer emits the same debug info.
  // The key is a CAS ID on the command-line, so it is imported into the CAS of
  // the reproducer as well.
  std::string debugModuleKey;
  if (Instance.getInvocation().getIRGenOptions().DebugModuleSelfKey) {
    if (auto baseKey = Instance.getCompilerBaseKey()) {
      auto key = createCompileJobCacheKeyForOutput(upstream, *baseKey, 0);
      if (!key) {
        diags.diagnose(SourceLoc(), diag::error_cas,
                       "compute debug module cache key",
                       toString(key.takeError()));
        return true;
      }
      auto imported = db->first->importObject(upstream, *key);
      if (!imported) {
        diags.diagnose(SourceLoc(), diag::error_cas,
                       "import debug module cache key",
                       toString(imported.takeError()));
        return true;
      }
      debugModuleKey = db->first->getID(*imported).toString();
    }
  }

  // Drop all the options that no longer applies.
  auto dropArg = [&newArgs](StringRef arg, bool hasArg = true) {
    for (auto it = newArgs.begin(); it != newArgs.end();) {
      if (arg != *it) {
        ++it;
        continue;
      }
      it = newArgs.erase(it);
      if (hasArg && it != newArgs.end())
        it = newArgs.erase(it);
    }
  };
  dropArg("-cas-path");
  dropArg("-cas-plugin-path");
  dropArg("-cas-plugin-option");
  dropArg("-gen-reproducer", false);
  dropArg("-gen-reproducer-dir");
  if (dropInputFileKey)
    dropArg("-input-file-key");
  // The input files are read from disk, so their content no longer contributes
  // to the cache key and the compilation can't be cached.
  dropArg("-cache-compile-job", false);
  dropArg("-debug-module-self-key", false);

  // Now upgrade the entire command-line.
  for (auto &arg : newArgs) {
    if (argsToUpdate.count(arg))
      arg = argsToUpdate[arg];
  }

  // Add the configuration for the new CAS options. The CAS lives inside the
  // reproducer directory, like everything else the reproducer owns, so the
  // reproducer needs to run with that directory as working directory.
  newArgs.push_back("-cas-path");
  newArgs.push_back("cas");
  if (!newCAS.PluginPath.empty()) {
    newArgs.push_back("-cas-plugin-path");
    newArgs.push_back(newCAS.PluginPath.c_str());
    for (auto Opt : newCAS.PluginOptions) {
      newArgs.push_back("-cas-plugin-option");
      newArgs.push_back(
          argSaver.save(llvm::Twine(Opt.first) + "=" + Opt.second).data());
    }
  }
  // The captured inputs are regular files on disk, which the CAS file system
  // built from the include tree doesn't know about. The module dependencies
  // are still loaded from the CAS, which caching used to take care of.
  newArgs.push_back("-cas-fs-input-overlay");
  newArgs.push_back("-module-import-from-cas");
  if (!debugModuleKey.empty()) {
    newArgs.push_back("-debug-module-path");
    newArgs.push_back(debugModuleKey.c_str());
  }

  // Write shell script.
  llvm::SmallString<256> scriptPath(reproDir);
  llvm::sys::path::append(scriptPath, "reproduce.sh");

  std::error_code ec;
  llvm::raw_fd_ostream scriptOS(scriptPath, ec, llvm::sys::fs::CD_CreateNew,
                                llvm::sys::fs::FA_Write,
                                llvm::sys::fs::OF_Text);
  if (ec) {
    diags.diagnose(SourceLoc(), diag::error_cannot_write_reproducer_file,
                   scriptPath, ec.message());
    return true;
  }

  for (auto &arg : newArgs)
    scriptOS << "\"" << arg << "\" ";

  diags.diagnose(SourceLoc(), diag::note_reproducer, reproDir);
  return false;
}

/// Performs the compile requested by the user.
/// \param Instance Will be reset after performIRGeneration when the verifier
///                 mode is NoVerify and there were no errors.
/// \returns true on error
static bool performCompile(CompilerInstance &Instance, int &ReturnValue,
                           FrontendObserver *observer,
                           ArrayRef<const char *> CommandLineArgs) {
  const auto &Invocation = Instance.getInvocation();
  const auto &opts = Invocation.getFrontendOptions();
  const FrontendOptions::ActionType Action = opts.RequestedAction;

  if (tryReplayCompilerResults(Instance))
    return false;

  // To compile LLVM IR, just pass it off unmodified.
  if (opts.InputsAndOutputs.shouldTreatAsLLVM())
    return compileLLVMIR(Instance);

  assert([&]() -> bool {
    if (FrontendOptions::shouldActionOnlyParse(Action)) {
      // Parsing gets triggered lazily, but let's make sure we have the right
      // input kind.
      return llvm::all_of(
          opts.InputsAndOutputs.getAllInputs(), [](const InputFile &IF) {
            const auto kind = IF.getType();
            return kind == file_types::TY_Swift ||
                   kind == file_types::TY_SwiftModuleInterfaceFile;
          });
    }
    return true;
  }() && "Only supports parsing .swift files");

  bool hadError =
      performAction(Instance, ReturnValue, observer, CommandLineArgs);
  auto canIgnoreErrorForExit = [&Instance, &opts]() {
    return opts.AllowModuleWithCompilerErrors ||
      (opts.isTypeCheckAction() && Instance.downgradeInterfaceVerificationErrors());
  };

  // We might have freed the ASTContext already, but in that case we would
  // have already performed these actions.
  if (Instance.hasASTContext() &&
      FrontendOptions::doesActionPerformEndOfPipelineActions(Action)) {
    performEndOfPipelineActions(Instance);
    if (!canIgnoreErrorForExit())
      hadError |= Instance.getASTContext().hadError();
  }
  return hadError;
}

static bool serializeSIB(SILModule *SM, const PrimarySpecificPaths &PSPs,
                         const ASTContext &Context, ModuleOrSourceFile MSF) {
  const std::string &moduleOutputPath =
      PSPs.SupplementaryOutputs.ModuleOutputPath;
  assert(!moduleOutputPath.empty() && "must have an output path");

  SerializationOptions serializationOpts;
  serializationOpts.OutputPath = moduleOutputPath;
  serializationOpts.SerializeAllSIL = true;
  serializationOpts.IsSIB = true;

  symbolgraphgen::SymbolGraphOptions symbolGraphOptions;

  serialize(MSF, serializationOpts, symbolGraphOptions, SM);
  return Context.hadError();
}

static bool serializeModuleSummary(SILModule *SM,
                                   const PrimarySpecificPaths &PSPs,
                                   const ASTContext &Context) {
  auto summaryOutputPath = PSPs.SupplementaryOutputs.ModuleSummaryOutputPath;
  return withOutputPath(Context.Diags, Context.getOutputBackend(),
                           summaryOutputPath, [&](llvm::raw_ostream &out) {
                             out << "Some stuff";
                             return false;
                           });
}

static GeneratedModule
generateIR(const IRGenOptions &IRGenOpts, const TBDGenOptions &TBDOpts,
           std::unique_ptr<SILModule> SM, const PrimarySpecificPaths &PSPs,
           std::shared_ptr<llvm::cas::ObjectStore> CAS,
           cas::SwiftCASOutputBackend *casBackend,
           StringRef OutputFilename, ModuleOrSourceFile MSF,
           llvm::GlobalVariable *&HashGlobal,
           ArrayRef<std::string> parallelOutputFilenames,
           ArrayRef<std::string> parallelIROutputFilenames,
           std::optional<llvm::cas::ObjectRef> cacheKeyForJob) {
  if (auto *SF = dyn_cast<SourceFile *>(MSF))
    return performIRGeneration(SF, IRGenOpts, TBDOpts, std::move(SM),
                               OutputFilename, PSPs, std::move(CAS),
                               SF->getPrivateDiscriminator().str(), &HashGlobal,
                               casBackend, cacheKeyForJob);

  return performIRGeneration(
      cast<ModuleDecl *>(MSF), IRGenOpts, TBDOpts, std::move(SM),
      OutputFilename, PSPs, std::move(CAS), parallelOutputFilenames,
      parallelIROutputFilenames, &HashGlobal, casBackend, cacheKeyForJob);
}

#if SWIFT_BUILD_IMMEDIATE_MODE
static bool processCommandLineAndRunImmediately(CompilerInstance &Instance,
                                                std::unique_ptr<SILModule> &&SM,
                                                ModuleOrSourceFile MSF,
                                                FrontendObserver *observer,
                                                int &ReturnValue) {
  const auto &Invocation = Instance.getInvocation();
  const auto &opts = Invocation.getFrontendOptions();
  assert(!isa<SourceFile *>(MSF) && "-i doesn't work in -primary-file mode");
  const IRGenOptions &IRGenOpts = Invocation.getIRGenOptions();
  const ProcessCmdLine &CmdLine =
      ProcessCmdLine(opts.ImmediateArgv.begin(), opts.ImmediateArgv.end());

  PrettyStackTraceStringAction trace(
      "running user code", isa<SourceFile *>(MSF)
                               ? cast<SourceFile *>(MSF)->getFilename()
                               : cast<ModuleDecl *>(MSF)->getModuleFilename());

  ReturnValue =
      RunImmediately(Instance, CmdLine, IRGenOpts, Invocation.getSILOptions(),
                     std::move(SM));
  return Instance.getASTContext().hadError();
}
#endif

/// Whether the TBD file of the module should be validated against its IR.
static bool shouldValidateTBD(const CompilerInvocation &Invocation,
                              ModuleOrSourceFile MSF) {
  const auto mode = Invocation.getFrontendOptions().ValidateTBDAgainstIR;
  const bool canPerformTBDValidation = [&]() {
    // If the user has requested we skip validation, honor it.
    if (mode == FrontendOptions::TBDValidationMode::None) {
      return false;
    }

    // Embedded Swift computes the TBD file from the SIL of the whole module.
    bool isEmbedded = Invocation.getLangOptions().hasFeature(Feature::Embedded);
    if (isEmbedded && !isa<ModuleDecl *>(MSF))
      return false;

    // Cross-module optimization does not support TBD.
    if (!isEmbedded && (Invocation.getSILOptions().CMOMode ==
                            CrossModuleOptimizationMode::Aggressive ||
                        Invocation.getSILOptions().CMOMode ==
                            CrossModuleOptimizationMode::Everything)) {
      return false;
    }

    // If we can't validate the given input file, bail early. This covers cases
    // like passing raw SIL as a primary file.
    const auto &IO = Invocation.getFrontendOptions().InputsAndOutputs;
    // FIXME: This would be a good test of the interface format.
    if (IO.shouldTreatAsModuleInterface() || IO.shouldTreatAsSIL() ||
        IO.shouldTreatAsLLVM() || IO.shouldTreatAsObjCHeader()) {
      return false;
    }

    // Modules with SIB files cannot be validated. This is because SIB files
    // may have serialized hand-crafted SIL definitions that are invisible to
    // TBDGen as it is an AST-only traversal.
    if (auto *mod = dyn_cast<ModuleDecl *>(MSF)) {
      bool hasSIB = llvm::any_of(mod->getFiles(), [](const FileUnit *File) -> bool {
        auto SASTF = dyn_cast<SerializedASTFile>(File);
        return SASTF && SASTF->isSIB();
      });

      if (hasSIB) {
        return false;
      }
    }

    // "Default" mode's behavior varies if using a debug compiler.
    if (mode == FrontendOptions::TBDValidationMode::Default) {
#ifndef NDEBUG
      // With a debug compiler, we do some validation by default.
      return true;
#else
      // Otherwise, the default is to do nothing.
      return false;
#endif
    }


    return true;
  }();

  return canPerformTBDValidation;
}

/// Validates the TBD file of the module against its IR, if requested.
///
/// \param embeddedSymbols In Embedded Swift, the symbols of the TBD file,
/// which were computed from the SIL of the module.
static bool
validateTBDIfNeeded(const CompilerInvocation &Invocation,
                    ModuleOrSourceFile MSF, const llvm::Module &IRModule,
                    const std::optional<std::vector<std::string>>
                        &embeddedSymbols) {
  if (!shouldValidateTBD(Invocation, MSF))
    return false;

  const auto mode = Invocation.getFrontendOptions().ValidateTBDAgainstIR;
  const bool diagnoseExtraSymbolsInTBD = [mode]() {
    switch (mode) {
    case FrontendOptions::TBDValidationMode::None:
      llvm_unreachable("Handled Above!");
    case FrontendOptions::TBDValidationMode::Default:
    case FrontendOptions::TBDValidationMode::MissingFromTBD:
      return false;
    case FrontendOptions::TBDValidationMode::All:
      return true;
    }
    llvm_unreachable("invalid mode");
  }();

  if (Invocation.getLangOptions().hasFeature(Feature::Embedded)) {
    if (!embeddedSymbols)
      return false;

    return validateTBDSymbols(cast<ModuleDecl *>(MSF), *embeddedSymbols,
                              IRModule, diagnoseExtraSymbolsInTBD);
  }

  TBDGenOptions Opts = Invocation.getTBDGenOptions();
  // Ignore embedded symbols from external modules for validation to remove
  // noise from e.g. statically-linked libraries.
  Opts.embedSymbolsFromModules.clear();
  if (auto *SF = dyn_cast<SourceFile *>(MSF)) {
    return validateTBD(SF, IRModule, Opts, diagnoseExtraSymbolsInTBD);
  } else {
    return validateTBD(cast<ModuleDecl *>(MSF), IRModule, Opts,
                       diagnoseExtraSymbolsInTBD);
  }
}

static void freeASTContextIfPossible(CompilerInstance &Instance) {
  // If the stats reporter is installed, we need the ASTContext to live through
  // the entire compilation process.
  if (Instance.getASTContext().Stats) {
    return;
  }

  // If this instance is used for multiple compilations, we need the ASTContext
  // to live.
  if (Instance.getInvocation()
          .getFrontendOptions()
          .ReuseFrontendForMultipleCompilations) {
    return;
  }

  const auto &opts = Instance.getInvocation().getFrontendOptions();

  // If there are multiple primary inputs it is too soon to free
  // the ASTContext, etc.. OTOH, if this compilation generates code for > 1
  // primary input, then freeing it after processing the last primary is
  // unlikely to reduce the peak heap size. So, only optimize the
  // single-primary-case (or WMO).
  if (opts.InputsAndOutputs.hasMultiplePrimaryInputs()) {
    return;
  }

  // DiagnosticVerifier hasn't run yet. Freeing the AST context will free the
  // source buffers.
  if (Instance.getInvocation().getDiagnosticOptions().VerifyMode !=
      DiagnosticOptions::NoVerify) {
    return;
  }

  // Make sure to perform the end of pipeline actions now, because they need
  // access to the ASTContext.
  performEndOfPipelineActions(Instance);

  Instance.freeASTContext();
}

static bool generateCode(CompilerInstance &Instance, StringRef OutputFilename,
                         llvm::Module *IRModule,
                         llvm::GlobalVariable *HashGlobal) {
  const auto &opts = Instance.getInvocation().getIRGenOptions();
  std::unique_ptr<llvm::TargetMachine> TargetMachine = createTargetMachine(
      opts, Instance.getASTContext(), Instance.getSharedCASInstance());

  if (Instance.getInvocation().getCASOptions().EnableCaching &&
      opts.UseCASBackend)
    TargetMachine->Options.MCOptions.ResultCallBack =
        [&](const llvm::cas::CASID &ID) -> llvm::Error {
      if (auto Err = Instance.getCASOutputBackend().storeMCCASObjectID(
              OutputFilename, ID))
        return Err;

      return llvm::Error::success();
    };

  // Free up some compiler resources now that we have an IRModule.
  freeASTContextIfPossible(Instance);

  // If we emitted any errors while performing the end-of-pipeline actions, bail.
  if (Instance.getDiags().hadAnyError())
    return true;

  // Now that we have a single IR Module, hand it over to performLLVM.
  return performLLVM(opts, Instance.getDiags(), nullptr, HashGlobal, IRModule,
                     TargetMachine.get(),
                     Instance.getSourceMgr().getFileSystem(), OutputFilename,
                     Instance.getOutputBackend(), Instance.getStatsReporter());
}

/// \param OptRecordStreams The streams of the optimization records, if any:
/// the record of \p SM, followed by the records of the other LLVM modules in
/// multi-threaded WMO (SILOptions::AuxOptRecordFiles).
static bool performCompileStepsPostSILGenImpl(
    CompilerInstance &Instance, std::unique_ptr<SILModule> SM,
    ModuleOrSourceFile MSF, const PrimarySpecificPaths &PSPs, int &ReturnValue,
    FrontendObserver *observer, ArrayRef<const char *> CommandLineArgs,
    ArrayRef<PrimarySpecificPaths> auxPSPs,
    ArrayRef<llvm::raw_ostream *> OptRecordStreams) {

  auto *Stats = Instance.getASTContext().Stats;
  SWIFT_DEFER {
    if (Stats)
      Stats->flushTracesAndProfiles();
  };
  FrontendStatsTracer tracer(Stats, "SIL-and-LLVM-processing",
                             /*IsIncrementalBuildEvent=*/true);

  const auto &Invocation = Instance.getInvocation();
  const auto &opts = Invocation.getFrontendOptions();
  FrontendOptions::ActionType Action = opts.RequestedAction;
  const ASTContext &Context = Instance.getASTContext();
  const IRGenOptions &IRGenOpts = Invocation.getIRGenOptions();

  std::optional<BufferIndirectlyCausingDiagnosticRAII> ricd;
  if (auto *SF = dyn_cast<SourceFile *>(MSF))
    ricd.emplace(*SF);

  if (observer)
    observer->performedSILGeneration(*SM);

  // Cancellation check after SILGen.
  if (Instance.isCancellationRequested())
    return true;

  if (Stats && Stats->isCollectingSubsystem("SILModule"))
    countStatsPostSILGen(*Stats, *SM);

  // We've been told to emit SIL after SILGen, so write it now.
  if (Action == FrontendOptions::ActionType::EmitSILGen) {
    return writeSIL(*SM, PSPs, Instance, Invocation.getSILOptions());
  }

  // SILGen emits certain diagnostics of its own, and it can also trigger
  // requests which result in errors. We don't want to proceed with
  // optimization or serialization if there were errors since the SIL
  // may be incomplete or invalid.
  if (!Context.LangOpts.AllowModuleWithCompilerErrors && Context.hadError())
    return true;

  if (Action == FrontendOptions::ActionType::EmitSIBGen) {
    serializeSIB(SM.get(), PSPs, Context, MSF);
    return Context.hadError();
  }

  if (!OptRecordStreams.empty())
    SM->installSILRemarkStreamer(*OptRecordStreams.front(),
                                 OptRecordStreams.drop_front());

  // This is the action to be used to serialize SILModule.
  // It may be invoked multiple times, but it will perform
  // serialization only once. The serialization may either happen
  // after high-level optimizations or after all optimizations are
  // done, depending on the compiler setting.

  // In Embedded Swift, the symbols of the module are determined from the SIL
  // after cross-module optimization.
  std::optional<std::vector<std::string>> EmbeddedTBDSymbols;
  auto ComputeEmbeddedTBDSymbols = [&]() {
    if (!Context.LangOpts.hasFeature(Feature::Embedded))
      return;

    const bool emitTBD = opts.InputsAndOutputs.hasTBDPath() &&
                         opts.InputsAndOutputs.isWholeModule();
    if (!emitTBD && !shouldValidateTBD(Invocation, MSF))
      return;

    const auto &TBDOpts = Invocation.getTBDGenOptions();
    if (!emitTBD) {
      EmbeddedTBDSymbols = writeTBDFileFromSIL(*SM, /*os=*/nullptr, TBDOpts);
      return;
    }

    withOutputPath(Instance.getDiags(), Instance.getOutputBackend(),
                   Invocation.getTBDPathForWholeModule(),
                   [&](raw_ostream &out) -> bool {
                     EmbeddedTBDSymbols =
                         writeTBDFileFromSIL(*SM, &out, TBDOpts);
                     return false;
                   });
  };

  auto SerializeSILModuleAction = [&]() {
    // Serialization happens right after cross-module optimization, which is
    // when the symbols of an Embedded Swift module are known.
    ComputeEmbeddedTBDSymbols();

    const SupplementaryOutputPaths &outs = PSPs.SupplementaryOutputs;
    if (outs.ModuleOutputPath.empty())
      return;

    SerializationOptions serializationOpts =
        Invocation.computeSerializationOptions(
            outs, Instance.getMainModule(),
            *Instance.getSourceMgr().getFileSystem());

    // Infer if this is an emit-module job part of an incremental build,
    // vs a partial emit-module job (with primary files) or other kinds.
    // We may want to rely on a flag instead to differentiate them.
    const bool isEmitModuleSeparately =
        Action == FrontendOptions::ActionType::EmitModuleOnly &&
        isa<ModuleDecl *>(MSF) &&
        Instance.getInvocation().getTypeCheckerOptions().SkipFunctionBodies ==
            FunctionBodySkipping::NonInlinableWithoutTypes;
    const bool canEmitIncrementalInfoIntoModule =
        !serializationOpts.DisableCrossModuleIncrementalInfo &&
        (Action == FrontendOptions::ActionType::MergeModules ||
         isEmitModuleSeparately);
    if (canEmitIncrementalInfoIntoModule) {
      const auto alsoEmitDotFile =
          Instance.getInvocation()
              .getLangOptions()
              .EmitFineGrainedDependencySourcefileDotFiles;

      using SourceFileDepGraph = fine_grained_dependencies::SourceFileDepGraph;
      auto *Mod = cast<ModuleDecl *>(MSF);
      fine_grained_dependencies::withReferenceDependencies(
          Mod, *Instance.getDependencyTracker(),
          Instance.getOutputBackend(), Mod->getModuleFilename(),
          alsoEmitDotFile, [&](SourceFileDepGraph &&g) {
            serialize(MSF, serializationOpts, Invocation.getSymbolGraphOptions(), SM.get(), &g);
            return false;
          });
    } else {
      serialize(MSF, serializationOpts, Invocation.getSymbolGraphOptions(), SM.get());
    }
  };

  // Set the serialization action, so that the SIL module
  // can be serialized at any moment, e.g. during the optimization pipeline.
  SM->setSerializeSILAction(SerializeSILModuleAction);

  // Perform optimizations and mandatory/diagnostic passes.
  if (Instance.performSILProcessing(SM.get())) {

    // If requested, the performSILProcessing stopped at the first point
    // it reached OSSA SIL, so emit that.
    if (Action == FrontendOptions::ActionType::EmitSILGenOSSA) {
      return writeSIL(*SM, PSPs, Instance, Invocation.getSILOptions());
    }

    // Some other error occurred.
    return true;
  }

  if (observer)
    observer->performedSILProcessing(*SM);

  // Cancellation check after SILOptimization.
  if (Instance.isCancellationRequested())
    return true;

  if (PSPs.haveModuleSummaryOutputPath()) {
    if (serializeModuleSummary(SM.get(), PSPs, Context)) {
      return true;
    }
  }

  if (Action == FrontendOptions::ActionType::EmitSIB)
    return serializeSIB(SM.get(), PSPs, Context, MSF);

  if (PSPs.haveModuleOrModuleDocOutputPaths()) {
    if (Action == FrontendOptions::ActionType::MergeModules ||
        Action == FrontendOptions::ActionType::EmitModuleOnly) {
      return Context.hadError() && !opts.AllowModuleWithCompilerErrors;
    }
  }

  assert(Action >= FrontendOptions::ActionType::EmitSIL &&
         "All actions not requiring SILPasses must have been handled!");

  // We've been told to write canonical SIL, so write it now.
  if (Action == FrontendOptions::ActionType::EmitSIL)
    return writeSIL(*SM, PSPs, Instance, Invocation.getSILOptions());

  // Write extra SIL output if requested
  if (!PSPs.SupplementaryOutputs.SILOutputPath.empty()) {
    if (writeSIL(*SM, Instance.getMainModule(), Invocation.getSILOptions(),
                 PSPs.SupplementaryOutputs.SILOutputPath,
                 Instance.getOutputBackend()))
      return true;
  }

  if (!SaveSIL.empty()) {
    if (writeSIL(*SM, Instance.getMainModule(), Invocation.getSILOptions(),
                 SaveSIL, Instance.getOutputBackend()))
      return true;
  }

  assert(Action >= FrontendOptions::ActionType::Immediate &&
         "All actions not requiring IRGen must have been handled!");
  assert(Action != FrontendOptions::ActionType::REPL &&
         "REPL mode must be handled immediately after Instance->performSema()");

  // Check if we had any errors; if we did, don't proceed to IRGen.
  if (Context.hadError())
    return !opts.AllowModuleWithCompilerErrors;

  runSILLoweringPasses(*SM);

  // If we are asked to emit lowered SIL, dump it now and return.
  if (Action == FrontendOptions::ActionType::EmitLoweredSIL)
    return writeSIL(*SM, PSPs, Instance, Invocation.getSILOptions());

  // Cancellation check after SILLowering.
  if (Instance.isCancellationRequested())
    return true;

  if (Action == FrontendOptions::ActionType::DumpTypeInfo)
    return performDumpTypeInfo(IRGenOpts, *SM);

#if SWIFT_BUILD_IMMEDIATE_MODE
  if (Action == FrontendOptions::ActionType::Immediate) {
    // processCommandLineAndRunImmediately may free SM without providing
    // another chance to retain it by other means for tracing, flush now.
    if (Stats)
      Stats->flushTracesAndProfiles();

    return processCommandLineAndRunImmediately(
        Instance, std::move(SM), MSF, observer, ReturnValue);
  }
#else
  if (Action == FrontendOptions::ActionType::Immediate) {
    Instance.getASTContext().Diags.diagnose(
        SourceLoc(), diag::error_immediate_mode_unsupported_build);
    return true;
  }
#endif

  StringRef OutputFilename = PSPs.OutputFilename;
  std::vector<std::string> ParallelOutputFilenames =
      opts.InputsAndOutputs.copyOutputFilenames();

  // Collect IR output paths - check if supplementary output file map has paths,
  // otherwise fall back to command line arguments
  std::vector<std::string> ParallelIROutputFilenames;
  if (!auxPSPs.empty()) {
    // Check if the first file (PSPs) and ALL auxPSPs have IR output paths populated
    bool allHaveIRPaths = !PSPs.SupplementaryOutputs.LLVMIROutputPath.empty();
    if (allHaveIRPaths) {
      for (const auto &auxFile : auxPSPs) {
        if (auxFile.SupplementaryOutputs.LLVMIROutputPath.empty()) {
          allHaveIRPaths = false;
          break;
        }
      }
    }

    if (allHaveIRPaths) {
      // Paths are in supplementary output file map - include first file + aux files
      ParallelIROutputFilenames.push_back(PSPs.SupplementaryOutputs.LLVMIROutputPath);
      for (const auto &auxFile : auxPSPs) {
        ParallelIROutputFilenames.push_back(
            auxFile.SupplementaryOutputs.LLVMIROutputPath);
      }
    } else {
      // Fall back to command line arguments
      ParallelIROutputFilenames = collectSupplementaryOutputPaths(
          CommandLineArgs, options::OPT_ir_output_path);
    }
  } else {
    // No auxPSPs, use command line arguments
    ParallelIROutputFilenames = collectSupplementaryOutputPaths(
        CommandLineArgs, options::OPT_ir_output_path);
  }

  llvm::GlobalVariable *HashGlobal;
  cas::SwiftCASOutputBackend *casBackend =
      Invocation.getCASOptions().EnableCaching && IRGenOpts.UseCASBackend
          ? &Instance.getCASOutputBackend()
          : nullptr;
  auto IRModule = generateIR(
      IRGenOpts, Invocation.getTBDGenOptions(), std::move(SM), PSPs,
      Instance.getSharedCASInstance(), casBackend, OutputFilename, MSF,
      HashGlobal, ParallelOutputFilenames, ParallelIROutputFilenames,
      IRGenOpts.DebugModuleSelfKey ? Instance.getCompilerBaseKey()
                                   : std::nullopt);

  // Write extra LLVM IR output if requested
  if (IRModule && !PSPs.SupplementaryOutputs.LLVMIROutputPath.empty()) {
    if (withOutputPath(Instance.getDiags(), Instance.getOutputBackend(),
                       PSPs.SupplementaryOutputs.LLVMIROutputPath,
                       [&](raw_ostream &out) -> bool {
                         IRModule.getModule()->print(out, nullptr);
                         return false;
                       }))
      return true;
  }

  // Cancellation check after IRGen.
  if (Instance.isCancellationRequested())
    return true;

  // If no IRModule is available, bail. This can either happen if IR generation
  // fails, or if parallelIRGen happened correctly (in which case it would have
  // already performed LLVM).
  if (!IRModule)
    return Instance.getDiags().hadAnyError();

  if (validateTBDIfNeeded(Invocation, MSF, *IRModule.getModule(),
                          EmbeddedTBDSymbols))
    return true;

  if (IRGenOpts.UseSingleModuleLLVMEmission) {
    // Pretend the other files that drivers/build systems expect exist by
    // creating empty files.
    if (writeEmptyOutputFilesFor(Context, ParallelOutputFilenames, IRGenOpts))
      return true;
  }

  return generateCode(Instance, OutputFilename, IRModule.getModule(),
                      HashGlobal);
}

/// Runs the compilation steps after SILGen, writing the optimization records
/// requested by the options of \p SM.
///
/// The SIL optimizer, IRGen and LLVM write to the records until the remarks
/// are finalized at the end of these steps, so the records are opened before
/// and closed after them. They are only kept if the steps succeed.
static bool performCompileStepsPostSILGen(
    CompilerInstance &Instance, std::unique_ptr<SILModule> SM,
    ModuleOrSourceFile MSF, const PrimarySpecificPaths &PSPs, int &ReturnValue,
    FrontendObserver *observer, ArrayRef<const char *> CommandLineArgs,
    ArrayRef<PrimarySpecificPaths> auxPSPs) {
  auto &Diags = Instance.getDiags();
  const auto &SILOpts = SM->getOptions();

  // Open the records through the output backend, so that compilation caching
  // stores and replays them like the other outputs.
  SmallVector<llvm::vfs::OutputFile, 1> OptRecords;
  SmallVector<llvm::raw_ostream *, 1> OptRecordStreams;
  if (!SILOpts.OptRecordFile.empty()) {
    SmallVector<StringRef, 1> Paths = {SILOpts.OptRecordFile};
    Paths.append(SILOpts.AuxOptRecordFiles.begin(),
                 SILOpts.AuxOptRecordFiles.end());
    for (StringRef Path : Paths) {
      auto File = Instance.getOutputBackend().createFile(Path);
      if (!File) {
        Diags.diagnose(SourceLoc(), diag::cannot_open_file, Path,
                       toString(File.takeError()));
        return true;
      }
      OptRecords.push_back(std::move(*File));
    }
    for (auto &File : OptRecords)
      OptRecordStreams.push_back(&File.getOS());
  }

  bool HadError = performCompileStepsPostSILGenImpl(
      Instance, std::move(SM), MSF, PSPs, ReturnValue, observer,
      CommandLineArgs, auxPSPs, OptRecordStreams);

  // The remarks are finalized now, so close the records.
  for (auto &File : OptRecords) {
    if (HadError) {
      consumeError(File.discard());
      continue;
    }
    if (auto Err = File.keep()) {
      Diags.diagnose(SourceLoc(), diag::error_closing_output, File.getPath(),
                     toString(std::move(Err)));
      HadError = true;
    }
  }
  return HadError;
}

static void emitIndexDataForSourceFile(SourceFile *PrimarySourceFile,
                                       const CompilerInstance &Instance) {
  const auto &Invocation = Instance.getInvocation();
  const auto &opts = Invocation.getFrontendOptions();

  if (opts.IndexStorePath.empty())
    return;

  // FIXME: provide index unit token(s) explicitly and only use output file
  // paths as a fallback.

  bool isDebugCompilation;
  switch (Invocation.getSILOptions().OptMode) {
    case OptimizationMode::NotSet:
    case OptimizationMode::NoOptimization:
      isDebugCompilation = true;
      break;
    case OptimizationMode::ForSpeed:
    case OptimizationMode::ForSize:
      isDebugCompilation = false;
      break;
  }

  if (PrimarySourceFile) {
    const PrimarySpecificPaths &PSPs =
        opts.InputsAndOutputs.getPrimarySpecificPathsForPrimary(
            PrimarySourceFile->getFilename());
    StringRef OutputFile = PSPs.IndexUnitOutputFilename;
    if (OutputFile.empty())
      OutputFile = PSPs.OutputFilename;
    (void) index::indexAndRecord(PrimarySourceFile, OutputFile,
                                 opts.IndexStorePath,
                                 !opts.IndexIgnoreClangModules,
                                 opts.IndexSystemModules,
                                 opts.IndexIgnoreStdlib,
                                 opts.IndexIncludeLocals,
                                 opts.IndexStoreCompress,
                                 isDebugCompilation,
                                 opts.DisableImplicitModules,
                                 Invocation.getTargetTriple(),
                                 *Instance.getDependencyTracker(),
                                 Invocation.getIRGenOptions().FilePrefixMap);
  } else {
    std::string moduleToken =
        Invocation.getModuleOutputPathForAtMostOnePrimary();
    if (moduleToken.empty())
      moduleToken = opts.InputsAndOutputs.getSingleIndexUnitOutputFilename();

    (void) index::indexAndRecord(Instance.getMainModule(),
                                 opts.InputsAndOutputs
                                   .copyIndexUnitOutputFilenames(),
                                 moduleToken, opts.IndexStorePath,
                                 !opts.IndexIgnoreClangModules,
                                 opts.IndexSystemModules,
                                 opts.IndexIgnoreStdlib,
                                 opts.IndexIncludeLocals,
                                 opts.IndexStoreCompress,
                                 isDebugCompilation,
                                 opts.DisableImplicitModules,
                                 Invocation.getTargetTriple(),
                                 *Instance.getDependencyTracker(),
                                 Invocation.getIRGenOptions().FilePrefixMap);
  }
}

/// A PrettyStackTraceEntry to print frontend information useful for debugging.
class PrettyStackTraceFrontend : public llvm::PrettyStackTraceEntry {
  const CompilerInvocation &Invocation;

public:
  PrettyStackTraceFrontend(const CompilerInvocation &invocation)
      : Invocation(invocation) {}

  void print(llvm::raw_ostream &os) const override {
    auto effective = Invocation.getLangOptions().EffectiveLanguageVersion;
    if (effective != version::Version::getCurrentLanguageVersion()) {
      os << "Compiling with effective version " << effective;
    } else {
      os << "Compiling with the current language version";
    }
    if (Invocation.getFrontendOptions().AllowModuleWithCompilerErrors) {
      os << " while allowing modules with compiler errors";
    }
    os << "\n";
  };
};

#if SWIFT_BUILD_SWIFT_SYNTAX
#pragma clang diagnostic push
#pragma clang diagnostic ignored "-Wreturn-type-c-linkage"
extern "C" BridgedStringRef
swift_ASTGen_printStaticBuildConfiguration(BridgedLangOptions cLangOpts);
#pragma clang diagnostic pop
#endif

static std::vector<std::string>
collectSupplementaryOutputPaths(ArrayRef<const char *> Args,
                                options::ID OptionID) {
  std::vector<std::string> paths;

  for (size_t i = 0; i < Args.size(); ++i) {
    StringRef arg = Args[i];
    StringRef optionName;

    // Note: SIL is NOT included here because in WMO mode, SIL is generated once
    // per module, not per source file. Only IR and optimization records can have
    // per-file outputs in multi-threaded WMO.
    if (OptionID == options::OPT_ir_output_path) {
      optionName = "-ir-output-path";
    } else if (OptionID == options::OPT_save_optimization_record_path) {
      optionName = "-save-optimization-record-path";
    } else {
      continue;
    }

    if (arg == optionName && i + 1 < Args.size()) {
      paths.push_back(Args[i + 1]);
      ++i;
    }
  }

  return paths;
}

int swift::performFrontend(ArrayRef<const char *> Args,
                           const char *Argv0, void *MainAddr,
                           FrontendObserver *observer) {
  INITIALIZE_LLVM();
  llvm::EnablePrettyStackTraceOnSigInfoForThisThread();

  // Create the file system that all other file system accesses go through.
  llvm::IntrusiveRefCntPtr<llvm::vfs::FileSystem> RealFS =
      llvm::vfs::createPhysicalFileSystem();

  // All file system accesses must go through the virtual file system or the
  // output backend. Diagnose any that don't.
  auto EnableSandbox = llvm::sys::sandbox::scopedEnable();

  std::unique_ptr<CompilerInstance> Instance =
      std::make_unique<CompilerInstance>(RealFS);

  CompilerInvocation Invocation;

  DiagnosticHelper DH = DiagnosticHelper::create(*Instance, Invocation);

  // Hopefully we won't trigger any LLVM-level fatal errors, but if we do try
  // to route them through our usual textual diagnostics before crashing.
  //
  // Unfortunately it's not really safe to do anything else, since very
  // low-level operations in LLVM can trigger fatal errors.
  llvm::ScopedFatalErrorHandler handler(
      [](void *rawCallback, const char *reason, bool shouldCrash) {
        auto *helper = static_cast<DiagnosticHelper *>(rawCallback);
        helper->diagnoseFatalError(reason, shouldCrash);
      },
      &DH);

  struct FinishDiagProcessingCheckRAII {
    bool CalledFinishDiagProcessing = false;
    ~FinishDiagProcessingCheckRAII() {
      assert(CalledFinishDiagProcessing && "returned from the function "
        "without calling finishDiagProcessing");
    }
  } FinishDiagProcessingCheckRAII;

  auto finishDiagProcessing = [&](int retValue, bool verifierEnabled) -> int {
    FinishDiagProcessingCheckRAII.CalledFinishDiagProcessing = true;
    DH.setSuppressOutput(false);
    if (auto *CDP = Instance->getCachingDiagnosticsProcessor()) {
      // Don't cache if build failed.
      if (retValue)
        CDP->endDiagnosticCapture();
    }
    bool diagnosticsError = Instance->getDiags().finishProcessing();
    // If the verifier is enabled and did not encounter any verification errors,
    // return 0 even if the compile failed. This behavior isn't ideal, but large
    // parts of the test suite are reliant on it.
    if (verifierEnabled && !diagnosticsError) {
      return 0;
    }
    return retValue ? retValue : diagnosticsError;
  };

  if (Args.empty()) {
    Instance->getDiags().diagnose(SourceLoc(), diag::error_no_frontend_args);
    return finishDiagProcessing(1, /*verifierEnabled*/ false);
  }

  SmallString<128> workingDirectory;
  if (auto CWD = RealFS->getCurrentWorkingDirectory())
    workingDirectory = *CWD;

  std::string MainExecutablePath =
      llvm::sys::fs::getMainExecutable(Argv0, MainAddr);

  // Parse arguments.
  SmallVector<std::unique_ptr<llvm::MemoryBuffer>, 4> configurationFileBuffers;
  if (Invocation.parseArgs(Args, Instance->getDiags(),
                           &configurationFileBuffers, workingDirectory,
                           MainExecutablePath, RealFS)) {
    return finishDiagProcessing(1, /*verifierEnabled*/ false);
  }

  // Only the actions that support compilation caching are sandboxed for now.
  // In particular, dependency scanning is not sandboxed: it discovers the
  // inputs of the compilation on the real file system, and the Clang
  // dependency scanner runs the Clang driver, which accesses the real file
  // system directly.
  auto SandboxForAction = FrontendOptions::supportCompilationCaching(
                              Invocation.getFrontendOptions().RequestedAction)
                              ? llvm::sys::sandbox::scopedEnable()
                              : llvm::sys::sandbox::scopedDisable();

  // Don't ask clients to report bugs when running a script in immediate mode.
  // When a script asserts the compiler reports the error with the same
  // stacktrace as a compiler crash. From here we can't tell which is which,
  // for now let's not explicitly ask for bug reports.
  if (Invocation.getFrontendOptions().RequestedAction ==
      FrontendOptions::ActionType::Immediate) {
    llvm::setBugReportMsg(nullptr);
  }

  PrettyStackTraceFrontend frontendTrace(Invocation);

  // Make an array of PrettyStackTrace objects to dump the configuration files
  // we used to parse the arguments. These are RAII objects, so they and the
  // buffers they refer to must be kept alive in order to be useful. (That is,
  // we want them to be alive for the entire rest of performFrontend.)
  //
  // This can't be a SmallVector or similar because PrettyStackTraces can't be
  // moved (or copied)...and it can't be an array of non-optionals because
  // PrettyStackTraces can't be default-constructed. So we end up with a
  // dynamically-sized array of optional PrettyStackTraces, which get
  // initialized by iterating over the buffers we collected above.
  auto configurationFileStackTraces =
      std::make_unique<std::optional<PrettyStackTraceFileContents>[]>(
          configurationFileBuffers.size());

  // If the compile is a whole module job, then the contents of the filelist
  // is every file in the module, which is not very interesting and could be
  // hundreds or thousands of lines. Skip dumping this output in that case.
  if (!Invocation.getFrontendOptions().InputsAndOutputs.isWholeModule()) {
    for_each(configurationFileBuffers.begin(), configurationFileBuffers.end(),
             configurationFileStackTraces.get(),
             [](const std::unique_ptr<llvm::MemoryBuffer> &buffer,
                std::optional<PrettyStackTraceFileContents> &trace) {
               trace.emplace(*buffer);
             });
  }

  // The compiler invocation is now fully configured; notify our observer.
  if (observer) {
    observer->parsedArgs(Invocation);
  }

  if (Invocation.getFrontendOptions().PrintHelp ||
      Invocation.getFrontendOptions().PrintHelpHidden) {
    unsigned IncludedFlagsBitmask = options::FrontendOption;
    unsigned ExcludedFlagsBitmask =
      Invocation.getFrontendOptions().PrintHelpHidden ? 0 :
                                                        llvm::opt::HelpHidden;
    std::unique_ptr<llvm::opt::OptTable> Options(createSwiftOptTable());
    Options->printHelp(llvm::outs(), displayName(MainExecutablePath).c_str(),
                       "Swift frontend", IncludedFlagsBitmask,
                       ExcludedFlagsBitmask, /*ShowAllAliases*/false);
    return finishDiagProcessing(0, /*verifierEnabled*/ false);
  }

  if (Invocation.getFrontendOptions().PrintTargetInfo) {
    swift::targetinfo::printTargetInfo(Invocation, llvm::outs());
    return finishDiagProcessing(0, /*verifierEnabled*/ false);
  }

  if (Invocation.getFrontendOptions().PrintBuildConfig) {
#if SWIFT_BUILD_SWIFT_SYNTAX
    auto resultText =
        swift_ASTGen_printStaticBuildConfiguration(Invocation.getLangOptions());
    llvm::outs() << resultText.unbridged();
    swift_ASTGen_freeBridgedString(resultText);
#endif
    return finishDiagProcessing(0, /*verifierEnabled*/ false);
  }

  if (Invocation.getFrontendOptions().PrintSupportedFeatures) {
    swift::features::printSupportedFeatures(llvm::outs());
    return finishDiagProcessing(0, /*verifierEnabled*/ false);
  }

  if (Invocation.getFrontendOptions().RequestedAction ==
      FrontendOptions::ActionType::NoneAction) {
    Instance->getDiags().diagnose(SourceLoc(),
                                  diag::error_missing_frontend_action);
    return finishDiagProcessing(1, /*verifierEnabled*/ false);
  }

  if (Invocation.getFrontendOptions().PrintStats) {
    llvm::EnableStatistics();
  }

  DH.initDiagnosticConsumers();

  const DiagnosticOptions &diagOpts = Invocation.getDiagnosticOptions();
  bool verifierEnabled = diagOpts.VerifyMode != DiagnosticOptions::NoVerify;

  std::string InstanceSetupError;
  if (Instance->setup(Invocation, InstanceSetupError, Args)) {
    return finishDiagProcessing(1, /*verifierEnabled*/ false);
  }

  // The compiler instance has been configured; notify our observer.
  if (observer) {
    observer->configuredCompiler(*Instance);
  }

  if (Invocation.getFrontendOptions().GenReproducer) {
    int ReturnCode = generateReproducer(*Instance, Args) ? 1 : 0;
    return finishDiagProcessing(ReturnCode, /*verifierEnabled*/ false);
  }

  if (verifierEnabled) {
    // Suppress printed diagnostic output during the compile if the verifier is
    // enabled.
    DH.setSuppressOutput(true);
  }

  CompilerInstance::HashingBackendPtrTy HashBackend = nullptr;
  if (Invocation.getFrontendOptions().DeterministicCheck) {
    // Setup a verfication instance to run.
    std::unique_ptr<CompilerInstance> VerifyInstance =
        std::make_unique<CompilerInstance>(RealFS);
    // Add a null diagnostic consumer to the diagnostic engine so the
    // compilation will exercise all the diagnose code path but not emitting
    // anything.
    NullDiagnosticConsumer DC;
    VerifyInstance->getDiags().addConsumer(DC);
    std::string InstanceSetupError;
    // This should not fail because it passed already.
    (void)VerifyInstance->setup(Invocation, InstanceSetupError, Args);

    // Run the first time without observer and discard return value;
    int ReturnValueTest = 0;
    (void)performCompile(*VerifyInstance, ReturnValueTest,
                         /*observer*/ nullptr, Args);
    // Get the hashing output backend and free the compiler instance.
    HashBackend = VerifyInstance->getHashingBackend();
  }

  int ReturnValue = 0;
  bool HadError = performCompile(*Instance, ReturnValue, observer, Args);

  if (verifierEnabled) {
    DiagnosticEngine &diags = Instance->getDiags();
    if (diags.hasFatalErrorOccurred() &&
        !Invocation.getDiagnosticOptions().ShowDiagnosticsAfterFatalError) {
      diags.resetHadAnyError();
      DH.setSuppressOutput(false);
      diags.diagnose(SourceLoc(), diag::verify_encountered_fatal);
      HadError = true;
    }
  }

  if (Invocation.getFrontendOptions().DeterministicCheck) {
    // Collect all output files.
    auto ReHashBackend = Instance->getHashingBackend();
    std::set<std::string> AllOutputs;
    llvm::for_each(HashBackend->outputFiles(), [&](StringRef F) {
      AllOutputs.insert(F.str());
    });
    llvm::for_each(ReHashBackend->outputFiles(), [&](StringRef F) {
      AllOutputs.insert(F.str());
    });

    DiagnosticEngine &diags = Instance->getDiags();
    for (auto &Filename : AllOutputs) {
      auto O1 = HashBackend->getHashValueForFile(Filename);
      if (!O1) {
        diags.diagnose(SourceLoc(), diag::error_output_missing, Filename,
                       /*SecondRun=*/false);
        HadError = true;
        continue;
      }
      auto O2 = ReHashBackend->getHashValueForFile(Filename);
      if (!O2) {
        diags.diagnose(SourceLoc(), diag::error_output_missing, Filename,
                       /*SecondRun=*/true);
        HadError = true;
        continue;
      }
      if (*O1 != *O2) {
        diags.diagnose(SourceLoc(), diag::error_nondeterministic_output,
                       Filename, *O1, *O2);
        HadError = true;
        continue;
      }
      diags.diagnose(SourceLoc(), diag::matching_output_produced, Filename,
                     *O1);
    }
  }

  auto r = finishDiagProcessing(HadError ? 1 : ReturnValue, verifierEnabled);
  if (auto *StatsReporter = Instance->getStatsReporter())
    StatsReporter->noteCurrentProcessExitStatus(r);

  return r;
}

void FrontendObserver::parsedArgs(CompilerInvocation &invocation) {}
void FrontendObserver::configuredCompiler(CompilerInstance &instance) {}
void FrontendObserver::performedSemanticAnalysis(CompilerInstance &instance) {}
void FrontendObserver::performedSILGeneration(SILModule &module) {}
void FrontendObserver::performedSILProcessing(SILModule &module) {}
