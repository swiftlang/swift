//===--- IRGen.cpp - Swift LLVM IR Generation -----------------------------===//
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
//
//  This file implements the entrypoints into IR generation.
//
//===----------------------------------------------------------------------===//

#include "../Serialization/ModuleFormat.h"
#include "GenValueWitness.h"
#include "IRGenModule.h"
#include "swift/ABI/MetadataValues.h"
#include "swift/ABI/ObjectFile.h"
#include "swift/AST/DiagnosticsFrontend.h"
#include "swift/AST/DiagnosticsIRGen.h"
#include "swift/AST/FileSystem.h"
#include "swift/AST/IRGenOptions.h"
#include "swift/AST/IRGenRequests.h"
#include "swift/AST/LinkLibrary.h"
#include "swift/AST/ProtocolConformance.h"
#include "swift/AST/SILGenRequests.h"
#include "swift/AST/SILOptimizerRequests.h"
#include "swift/AST/TBDGenRequests.h"
#include "swift/Basic/Assertions.h"
#include "swift/Basic/Defer.h"
#include "swift/Basic/MD5Stream.h"
#include "swift/Basic/Platform.h"
#include "swift/Basic/Statistic.h"
#include "swift/Basic/Version.h"
#include "swift/ClangImporter/ClangImporter.h"
#include "swift/ClangImporter/ClangModule.h"
#include "swift/Frontend/CompileJobCacheKey.h"
#include "swift/IRGen/IRGenPublic.h"
#include "swift/IRGen/IRGenSILPasses.h"
#include "swift/IRGen/TBDGen.h"
#include "swift/LLVMPasses/Passes.h"
#include "swift/SIL/SILModule.h"
#include "swift/SIL/SILRemarkStreamer.h"
#include "swift/SILOptimizer/PassManager/PassManager.h"
#include "swift/SILOptimizer/PassManager/PassPipeline.h"
#include "swift/SILOptimizer/PassManager/Passes.h"
#include "swift/Subsystems.h"
#include "clang/Basic/TargetInfo.h"
#include "clang/Driver/CommonArgs.h"
#include "clang/Frontend/CompilerInstance.h"
#include "llvm/Analysis/AliasAnalysis.h"
#include "llvm/Analysis/InlineCost.h"
#include "llvm/Analysis/ObjCARCUtil.h"
#include "llvm/Bitcode/BitcodeWriter.h"
#include "llvm/Bitcode/BitcodeWriterPass.h"
#include "llvm/CodeGen/BasicTTIImpl.h"
#include "llvm/CodeGen/TargetSubtargetInfo.h"
#include "llvm/IR/Constants.h"
#include "llvm/IR/DataLayout.h"
#include "llvm/IR/Intrinsics.h"
#include "llvm/IR/LLVMContext.h"
#include "llvm/IR/LegacyPassManager.h"
#include "llvm/IR/Module.h"
#include "llvm/IR/PassManager.h"
#include "llvm/IR/ValueSymbolTable.h"
#include "llvm/IR/Verifier.h"
#include "llvm/IRPrinter/IRPrintingPasses.h"
#include "llvm/Linker/Linker.h"
#include "llvm/MC/TargetRegistry.h"
#include "llvm/Object/ObjectFile.h"
#include "llvm/Passes/PassBuilder.h"
#include "llvm/Passes/StandardInstrumentations.h"
#include "llvm/Plugins/PassPlugin.h"
#include "llvm/ProfileData/InstrProfReader.h"
#include "llvm/Remarks/RemarkStreamer.h"
#include "llvm/Support/CommandLine.h"
#include "llvm/Support/Debug.h"
#include "llvm/Support/ErrorHandling.h"
#include "llvm/Support/FileSystem.h"
#include "llvm/Support/IOSandbox.h"
#include "llvm/Support/Mutex.h"
#include "llvm/Support/SipHash.h"
#include "llvm/Support/VirtualOutputBackend.h"
#include "llvm/Support/VirtualOutputConfig.h"
#include "llvm/Target/TargetMachine.h"
#include "llvm/TargetParser/SubtargetFeature.h"
#include "llvm/Transforms/IPO.h"
#include "llvm/Transforms/IPO/AlwaysInliner.h"
#include "llvm/Transforms/IPO/ThinLTOBitcodeWriter.h"
#include "llvm/Transforms/Instrumentation/AddressSanitizer.h"
#include "llvm/Transforms/Instrumentation/InstrProfiling.h"
#include "llvm/Transforms/Instrumentation/SanitizerCoverage.h"
#include "llvm/Transforms/Instrumentation/ThreadSanitizer.h"
#include "llvm/Transforms/ObjCARC.h"
#include "llvm/Transforms/Scalar.h"
#include "llvm/Transforms/Scalar/DCE.h"
#include "llvm/Transforms/Utils/AssignGUID.h"
#include "llvm/Transforms/Utils/Instrumentation.h"

#include "llvm/IR/DiagnosticInfo.h"
#include "llvm/IR/LLVMRemarkStreamer.h"

#include <thread>

#if HAVE_UNISTD_H
#include <unistd.h>
#endif

using namespace swift;
using namespace irgen;
using namespace llvm;

#define DEBUG_TYPE "irgen"

static cl::opt<bool> DisableObjCARCContract(
    "disable-objc-arc-contract", cl::Hidden,
    cl::desc("Disable running objc arc contract for testing purposes"));

// This option is for performance benchmarking: to ensure a consistent
// performance data, modules are aligned to the page size.
// Warning: this blows up the text segment size. So use this option only for
// performance benchmarking.
static cl::opt<bool> AlignModuleToPageSize(
    "align-module-to-page-size", cl::Hidden,
    cl::desc("Align the text section of all LLVM modules to the page size"));

static cl::opt<std::string> SaveIRGen(
    "save-irgen", cl::Hidden,
    cl::desc("Save LLVM-IR to a file before LLVM optimizations"));

static cl::opt<std::string> SaveIR(
    "save-ir", cl::Hidden,
    cl::desc("Save LLVM-IR to a file after LLVM optimizations"));

std::tuple<llvm::TargetOptions, std::string, std::vector<std::string>,
           std::string>
swift::getIRTargetOptions(const IRGenOptions &Opts, ASTContext &Ctx,
                          std::shared_ptr<llvm::cas::ObjectStore> CAS) {
  // Things that maybe we should collect from the command line:
  //   - relocation model
  //   - code model
  // FIXME: We should do this entirely through Clang, for consistency.
  TargetOptions TargetOpts;

  // Linker support for this is not widespread enough.
  TargetOpts.SupportIndirectSymViaGOTPCRel_AArch64_ELF = false;

  // Explicitly request debugger tuning for LLDB which is the default
  // on Darwin platforms but not on others.
  TargetOpts.DebuggerTuning = llvm::DebuggerKind::LLDB;

  TargetOpts.EmitCallSiteInfo = Opts.DebugCallsiteInfo;
  TargetOpts.FunctionSections = Opts.FunctionSections;

  // Set option to UseCASBackend if CAS was enabled on the command line.
  TargetOpts.UseCASBackend = Opts.UseCASBackend;

  // Set option to select the CASBackendMode.
  TargetOpts.MCOptions.CASObjMode = Opts.CASObjMode;

  // Set CAS and CASID callbacks.
  TargetOpts.MCOptions.CAS = std::move(CAS);

  auto *Clang = static_cast<ClangImporter *>(Ctx.getClangModuleLoader());

  // Set UseInitArray appropriately.
  TargetOpts.UseInitArray = Clang->getCodeGenOpts().UseInitArray;

  // Set emulated TLS in inlined C/C++ functions based on what clang is doing,
  // ie either setting the default based on the OS or -Xcc -f{no-,}emulated-tls
  // command-line flags.
  TargetOpts.EmulatedTLS = Clang->getCodeGenOpts().EmulatedTLS;

  TargetOpts.MCOptions.AsmVerbose = Opts.VerboseAsm;

  // Follow Clang's policy so that Swift and C objects linked together agree on
  // whether cross-section DWARF references are relocated.
  TargetOpts.MCOptions.MachORelocatableDwarf =
      clang::driver::tools::useMachORelocatableDwarf(Ctx.LangOpts.Target,
                                                     Opts.DWARFVersion);

#if LLVM_VERSION_MAJOR < 24
  // WebAssembly doesn't support atomics yet, see
  // https://github.com/apple/swift/issues/54533 for more details.
  if (Clang->getTargetInfo().getTriple().isOSBinFormatWasm())
    TargetOpts.ThreadModel = llvm::ThreadModel::Single;
#endif

  if (Opts.EnableGlobalISel) {
    TargetOpts.EnableGlobalISel = true;
    TargetOpts.GlobalISelAbort = GlobalISelAbortMode::DisableWithDiag;
  }

  switch (Opts.SwiftAsyncFramePointer) {
  case SwiftAsyncFramePointerKind::Never:
    TargetOpts.SwiftAsyncFramePointer = SwiftAsyncFramePointerMode::Never;
    break;
  case SwiftAsyncFramePointerKind::Auto:
    TargetOpts.SwiftAsyncFramePointer = SwiftAsyncFramePointerMode::DeploymentBased;
    break;
  case SwiftAsyncFramePointerKind::Always:
    TargetOpts.SwiftAsyncFramePointer = SwiftAsyncFramePointerMode::Always;
    break;
  }

  clang::TargetOptions &ClangOpts = Clang->getTargetInfo().getTargetOpts();

  // Add +mte target feature when memtag-stack sanitizer is enabled
  if (Opts.Sanitizers & SanitizerKind::MemTagStack)
    ClangOpts.Features.push_back("+mte");

  return std::make_tuple(TargetOpts, ClangOpts.CPU, ClangOpts.Features, ClangOpts.Triple);
}

void setModuleFlags(IRGenModule &IGM) {

  auto *Module = IGM.getModule();

  // These module flags don't affect code generation; they just let us
  // error during LTO if the user tries to combine files across ABIs.
  Module->addModuleFlag(llvm::Module::Error, "Swift Version",
                        IRGenModule::swiftVersion);

  if (IGM.getOptions().VirtualFunctionElimination ||
      IGM.getOptions().WitnessMethodElimination) {
    Module->addModuleFlag(llvm::Module::Error, "Virtual Function Elim", 1);
  }

#if LLVM_VERSION_MAJOR >= 24
  // WebAssembly doesn't support atomics yet, see
  // https://github.com/apple/swift/issues/54533 for more details.
  if (IGM.Triple.isOSBinFormatWasm())
    Module->setThreadModel(llvm::ThreadModel::Single);
#endif
}

static void align(llvm::Module *Module) {
  // For performance benchmarking: Align the module to the page size by
  // aligning the first function of the module.
    unsigned pageSize =
#if HAVE_UNISTD_H
      sysconf(_SC_PAGESIZE));
#else
      4096; // Use a default value
#endif
    for (auto I = Module->begin(), E = Module->end(); I != E; ++I) {
      if (!I->isDeclaration()) {
        I->setAlignment(llvm::MaybeAlign(pageSize));
        break;
      }
    }
}

static std::unique_ptr<llvm::IndexedInstrProfReader>
getProfileReader(const Twine &ProfileName, llvm::vfs::FileSystem &FS,
                 DiagnosticEngine &Diags) {
  auto ReaderOrErr = llvm::IndexedInstrProfReader::create(ProfileName, FS);
  if (auto E = ReaderOrErr.takeError()) {
    llvm::handleAllErrors(std::move(E), [&](const llvm::ErrorInfoBase &EI) {
      Diags.diagnose(SourceLoc(), diag::ir_profile_read_failed,
                     ProfileName.str(), EI.message());
    });
    return nullptr;
  }
  return std::move(*ReaderOrErr);
}

static std::optional<PGOOptions> buildIRUseOptions(const IRGenOptions &Opts,
                                                   llvm::vfs::FileSystem &FS,
                                                   DiagnosticEngine &Diags) {
  if (Opts.UseIRProfile.empty())
    return std::nullopt;

  std::unique_ptr<llvm::IndexedInstrProfReader> Reader =
      getProfileReader(Opts.UseIRProfile.c_str(), FS, Diags);
  if (!Reader)
    return std::nullopt;

  // Currently memprof profiles are only added at the IR level. Mark the
  // profile type as IR in that case as well and the subsequent matching
  // needs to detect which is available (might be one or both).
  const bool IsIR = Reader->isIRLevelProfile() || Reader->hasMemoryProfile();
  if (!IsIR) {
    Diags.diagnose(SourceLoc(), diag::ir_profile_invalid,
                   Opts.UseIRProfile.c_str());
    return std::nullopt;
  }

  const bool IsCS = Reader->hasCSIRLevelProfile();
  return PGOOptions(
      /*ProfileFile=*/Opts.UseIRProfile,
      /*CSProfileGenFile=*/"",
      /*ProfileRemappingFile=*/"",
      /*MemoryProfile=*/"",
      /*Action=*/PGOOptions::IRUse,
      /*CSPGOAction=*/IsCS ? PGOOptions::CSIRUse : PGOOptions::NoCSAction,
      /*ColdType=*/PGOOptions::ColdFuncOpt::Default,
      /*DebugInfoForProfiling=*/Opts.DebugInfoForProfiling);
}

static void populatePGOOptions(std::optional<PGOOptions> &Out,
                               const IRGenOptions &Opts,
                               llvm::vfs::FileSystem &FS,
                               DiagnosticEngine &Diags) {
  if (!Opts.UseSampleProfile.empty()) {
    Out = PGOOptions(
      /*ProfileFile=*/ Opts.UseSampleProfile,
      /*CSProfileGenFile=*/ "",
      /*ProfileRemappingFile=*/ "",
      /*MemoryProfile=*/ "",
      /*Action=*/ PGOOptions::SampleUse,
      /*CSPGOAction=*/ PGOOptions::NoCSAction,
      /*ColdType=*/ PGOOptions::ColdFuncOpt::Default,
      /*DebugInfoForProfiling=*/ Opts.DebugInfoForProfiling
    );
    return;
  }

  if (Opts.EnableCSIRProfileGen) {
    const bool hasUse = !Opts.UseIRProfile.empty();
    Out = PGOOptions(
        /*ProfileFile=*/Opts.UseIRProfile,
        /*CSProfileGenFile=*/Opts.InstrProfileOutput,
        /*ProfileRemappingFile=*/"",
        /*MemoryProfile=*/"",
        /*Action=*/hasUse ? PGOOptions::IRUse : PGOOptions::NoAction,
        /*CSPGOAction=*/PGOOptions::CSIRInstr,
        /*ColdType=*/PGOOptions::ColdFuncOpt::Default,
        /*DebugInfoForProfiling=*/Opts.DebugInfoForProfiling);
    return;
  }

  if (Opts.EnableIRProfileGen) {
    Out = PGOOptions(
        /*ProfileFile=*/Opts.InstrProfileOutput,
        /*CSProfileGenFile=*/"",
        /*ProfileRemappingFile=*/"",
        /*MemoryProfile=*/"",
        /*Action=*/PGOOptions::IRInstr,
        /*CSPGOAction=*/PGOOptions::NoCSAction,
        /*ColdType=*/PGOOptions::ColdFuncOpt::Default,
        /*DebugInfoForProfiling=*/Opts.DebugInfoForProfiling);
    return;
  }

  if (auto IRUseOptions = buildIRUseOptions(Opts, FS, Diags)) {
    Out = *IRUseOptions;
    return;
  }

  if (Opts.DebugInfoForProfiling) {
    Out = PGOOptions(
        /*ProfileFile=*/ "",
        /*CSProfileGenFile=*/ "",
        /*ProfileRemappingFile=*/ "",
        /*MemoryProfile=*/ "",
        /*Action=*/ PGOOptions::NoAction,
        /*CSPGOAction=*/ PGOOptions::NoCSAction,
        /*ColdType=*/ PGOOptions::ColdFuncOpt::Default,
        /*DebugInfoForProfiling=*/ true
    );
    return;
  }
}

template <typename... ArgTypes>
void diagnoseSync(
    DiagnosticEngine &Diags, llvm::sys::Mutex *DiagMutex, SourceLoc Loc,
    Diag<ArgTypes...> ID,
    typename swift::detail::PassArgument<ArgTypes>::type... Args) {
  std::optional<llvm::sys::ScopedLock> Lock;
  if (DiagMutex)
    Lock.emplace(*DiagMutex);

  Diags.diagnose(Loc, ID, std::move(Args)...);
}

void swift::performLLVMOptimizations(
    const IRGenOptions &Opts, DiagnosticEngine &Diags,
    llvm::sys::Mutex *DiagMutex, llvm::Module *Module,
    llvm::TargetMachine *TargetMachine,
    llvm::IntrusiveRefCntPtr<llvm::vfs::FileSystem> FS,
    llvm::raw_pwrite_stream *out) {
  std::optional<PGOOptions> PGOOpt;
  populatePGOOptions(PGOOpt, Opts, *FS, Diags);

  PipelineTuningOptions PTO;

  bool RunSwiftSpecificLLVMOptzns =
      !Opts.DisableSwiftSpecificLLVMOptzns && !Opts.DisableLLVMOptzns;

  bool DoHotColdSplit = false;
  PTO.CallGraphProfile = false;

  llvm::OptimizationLevel level = llvm::OptimizationLevel::O0;
  if (Opts.shouldOptimize() && !Opts.DisableLLVMOptzns) {
    // For historical reasons, loop interleaving is set to mirror setting for
    // loop unrolling.
    PTO.LoopInterleaving = true;
    PTO.LoopVectorization = true;
    PTO.SLPVectorization = true;
    PTO.MergeFunctions = !Opts.DisableLLVMMergeFunctions;
    // Splitting trades code size to enhance memory locality, avoid in -Osize.
    DoHotColdSplit = Opts.EnableHotColdSplit && !Opts.optimizeForSize();
    // LLVM is removing the Os pipeline and will instead rely
    // on O2 with the appropriate function attributes
    level = llvm::OptimizationLevel::O2;

    // Swift always used the Os pipeline for optimized builds; a few of its
    // tunings are keyed off the pipeline size level rather than the function
    // optsize/minsize attribute, so reproduce them on O2 to preserve behavior.
    // (Loop unrolling/vectorization and the per-caller inline clamps are
    // attribute-driven and identical on Os and O2, so need no adjustment.)

    // Os used the size-tuned inline threshold; O2 uses the larger speed default.
    PTO.InlinerThreshold = llvm::InlineConstants::OptSizeThreshold;

    // Os disabled IPSCCP function specialization. There is no PTO knob, so
    // neutralize it through its cost option.
    auto &RegisteredOpts = llvm::cl::getRegisteredOptions();
    if (auto *MaxClones = static_cast<llvm::cl::opt<unsigned> *>(
            RegisteredOpts.lookup("funcspec-max-clones")))
      *MaxClones = 0;
  } else {
    level = llvm::OptimizationLevel::O0;
  }

  LoopAnalysisManager LAM;
  FunctionAnalysisManager FAM;
  CGSCCAnalysisManager CGAM;
  ModuleAnalysisManager MAM;

  bool DebugPassStructure = false;
  PassInstrumentationCallbacks PIC;
  PrintPassOptions PrintPassOpts;
  PrintPassOpts.Indent = DebugPassStructure;
  PrintPassOpts.SkipAnalyses = DebugPassStructure;
  StandardInstrumentations SI(Module->getContext(), DebugPassStructure,
                              Opts.VerifyEach, PrintPassOpts);
  SI.registerCallbacks(PIC, &MAM);

  PassBuilder PB(Module->getContext(), TargetMachine, PTO, PGOOpt, &PIC, FS);

  // Attempt to load pass plugins and register their callbacks with PB.
  for (const auto &PluginFile : Opts.LLVMPassPlugins) {
    Expected<PassPlugin> PassPlugin = PassPlugin::load(PluginFile);
    if (PassPlugin) {
      PassPlugin->registerPassBuilderCallbacks(PB);
    } else {
      diagnoseSync(Diags, DiagMutex, SourceLoc(),
                   diag::unable_to_load_pass_plugin, PluginFile,
                   toString(PassPlugin.takeError()));
    }
  }

  // Register the AA manager first so that our version is the one used.
  FAM.registerPass([&] {
    auto AA = PB.buildDefaultAAPipeline();
    if (RunSwiftSpecificLLVMOptzns)
      AA.registerFunctionAnalysis<SwiftAA>();
    return AA;
  });
  FAM.registerPass([&] { return SwiftAA(); });

  // Register all the basic analyses with the managers.
  PB.registerModuleAnalyses(MAM);
  PB.registerCGSCCAnalyses(CGAM);
  PB.registerFunctionAnalyses(FAM);
  PB.registerLoopAnalyses(LAM);
  PB.crossRegisterProxies(LAM, FAM, CGAM, MAM);
  ModulePassManager MPM;

  PB.setEnableHotColdSplitting(DoHotColdSplit);

  if (RunSwiftSpecificLLVMOptzns) {
    PB.registerScalarOptimizerLateEPCallback(
        [](FunctionPassManager &FPM, OptimizationLevel Level) {
          if (Level != OptimizationLevel::O0)
            FPM.addPass(SwiftARCOptPass());
        });
    PB.registerOptimizerLastEPCallback([&](ModulePassManager &MPM,
                                           OptimizationLevel Level,
                                           llvm::ThinOrFullLTOPhase) {
      if (Level != OptimizationLevel::O0)
        MPM.addPass(createModuleToFunctionPassAdaptor(SwiftARCContractPass()));
      if (Level == OptimizationLevel::O0)
        MPM.addPass(AlwaysInlinerPass());
      if (Opts.EmitAsyncFramePushPopMetadata)
        MPM.addPass(AsyncEntryReturnMetadataPass());
    });
  }

  // PassBuilder adds coroutine passes per default.
  //

  if (Opts.Sanitizers & SanitizerKind::Address) {
    PB.registerOptimizerLastEPCallback([&](ModulePassManager &MPM,
                                           OptimizationLevel Level,
                                           llvm::ThinOrFullLTOPhase) {
      AddressSanitizerOptions ASOpts;
      ASOpts.CompileKernel = false;
      ASOpts.Recover = bool(Opts.SanitizersWithRecoveryInstrumentation &
                            SanitizerKind::Address);
      ASOpts.UseAfterScope = false;
      ASOpts.UseAfterReturn = llvm::AsanDetectStackUseAfterReturnMode::Runtime;
      if (Opts.SanitizerUseStableABI) {
        ASOpts.MaxInlinePoisoningSize = 0;
        ASOpts.InstrumentationWithCallsThreshold = 0;
        ASOpts.InsertVersionCheck = false;
      }
      MPM.addPass(AddressSanitizerPass(
          ASOpts, /*UseGlobalGC=*/true, Opts.SanitizeAddressUseODRIndicator,
          /*DestructorKind=*/llvm::AsanDtorKind::Global));
    });
  }

  if (Opts.Sanitizers & SanitizerKind::Thread) {
    PB.registerOptimizerLastEPCallback([&](ModulePassManager &MPM,
                                           OptimizationLevel Level,
                                           llvm::ThinOrFullLTOPhase) {
      MPM.addPass(ModuleThreadSanitizerPass());
      MPM.addPass(createModuleToFunctionPassAdaptor(ThreadSanitizerPass()));
    });
  }

  if (Opts.SanitizeCoverage.CoverageType !=
      llvm::SanitizerCoverageOptions::SCK_None) {
    PB.registerOptimizerLastEPCallback([&](ModulePassManager &MPM,
                                           OptimizationLevel Level,
                                           llvm::ThinOrFullLTOPhase) {
      std::vector<std::string> allowlistFiles;
      std::vector<std::string> ignorelistFiles;
      MPM.addPass(SanitizerCoveragePass(Opts.SanitizeCoverage, /*VFS=*/FS,
                                        allowlistFiles, ignorelistFiles));
    });
  }

  if (RunSwiftSpecificLLVMOptzns && !Opts.DisableLLVMMergeFunctions) {
    PB.registerOptimizerLastEPCallback([&](ModulePassManager &MPM,
                                           OptimizationLevel Level,
                                           llvm::ThinOrFullLTOPhase) {
      if (Level != OptimizationLevel::O0) {
        const PointerAuthSchema &schema = Opts.PointerAuth.FunctionPointers;
        unsigned key = (schema.isEnabled() ? schema.getKey() : 0);
        MPM.addPass(SwiftMergeFunctionsPass(schema.isEnabled(), key));
      }
    });
  }

  if (Opts.GenerateProfile) {
    InstrProfOptions options;
    options.Atomic = bool(Opts.Sanitizers & SanitizerKind::Thread);
    PB.registerPipelineStartEPCallback(
        [options](ModulePassManager &MPM, OptimizationLevel level) {
           MPM.addPass(InstrProfilingLoweringPass(options, false));
        });
  }
  if (Opts.shouldOptimize()) {
    PB.registerPipelineStartEPCallback(
        [](ModulePassManager &MPM, OptimizationLevel level) {
          // Run this before SROA to avoid un-neccessary expansion of dead
          // loads.
          MPM.addPass(createModuleToFunctionPassAdaptor(DCEPass()));
        });
  }
  bool isThinLTO = Opts.LLVMLTOKind  == IRGenLLVMLTOKind::Thin;
  bool isFullLTO = Opts.LLVMLTOKind  == IRGenLLVMLTOKind::Full;
  if (!Opts.shouldOptimize() || Opts.DisableLLVMOptzns) {
    auto phase = llvm::ThinOrFullLTOPhase::None;
    if (isFullLTO) {
      phase = llvm::ThinOrFullLTOPhase::FullLTOPreLink;
    } else if (isThinLTO) {
      phase = llvm::ThinOrFullLTOPhase::ThinLTOPreLink;
    }
    MPM = PB.buildO0DefaultPipeline(level, phase);
  } else if (isThinLTO) {
    MPM = PB.buildThinLTOPreLinkDefaultPipeline(level);
  } else if (isFullLTO) {
    MPM = PB.buildLTOPreLinkDefaultPipeline(level);
  } else {
    MPM = PB.buildPerModuleDefaultPipeline(level);
  }

  // Make sure we do ARC contraction under optimization.  We don't
  // rely on any other LLVM ARC transformations, but we do need ARC
  // contraction to add the objc_retainAutoreleasedReturnValue
  // assembly markers and remove clang.arc.used.
  //
  // Even at -Onone, we still need to run ObjCARCContract for code Clang
  // generated at -O1 or above (e.g. for imported inline functions with
  // -Xcc -O2): to remove clang.arc.use / clang.arc.noop.use, and to insert
  // the assembly markers Clang leaves to it (recorded in a module flag that
  // Swift itself sets only when optimizing). Run it only if any of these
  // actually appear.
  //
  // Under LTO, leave it to the link-time code generator, as Clang does:
  // running it before the link creates objc_claimAutoreleasedReturnValue
  // bundles that the link-time inliner mishandles.
  if (!DisableObjCARCContract && !isThinLTO && !isFullLTO &&
      (Opts.shouldOptimize()
           ? !Opts.DisableLLVMOptzns
           : (Intrinsic::getDeclarationIfExists(
                  Module, Intrinsic::objc_clang_arc_use) ||
              Intrinsic::getDeclarationIfExists(
                  Module, Intrinsic::objc_clang_arc_noop_use) ||
              Module->getModuleFlag(objcarc::getRVMarkerModuleFlagStr()))))
    MPM.addPass(createModuleToFunctionPassAdaptor(ObjCARCContractPass()));

  if (Opts.Verify) {
    // Run verification before we run the pipeline.
    ModulePassManager VerifyPM;
    VerifyPM.addPass(VerifierPass());
    VerifyPM.run(*Module, MAM);
    // PB.registerPipelineStartEPCallback(
    //       [](ModulePassManager &MPM, OptimizationLevel Level) {
    //         MPM.addPass(VerifierPass());
    //       });

    // Run verification after we ran the pipeline;
    MPM.addPass(VerifierPass());
  }

  if (Opts.PrintInlineTree)
    MPM.addPass(InlineTreePrinterPass());

  // Add bitcode/ll output passes to pass manager.

  switch (Opts.OutputKind) {
  case IRGenOutputKind::LLVMAssemblyBeforeOptimization:
    llvm_unreachable("Should be handled earlier.");
  case IRGenOutputKind::NativeAssembly:
  case IRGenOutputKind::ObjectFile:
  case IRGenOutputKind::Module:
    break;
  case IRGenOutputKind::LLVMAssemblyAfterOptimization:
    MPM.addPass(PrintModulePass(*out, "", /*ShouldPreserveUseListOrder=*/false,
                                /*EmitSummaryIndex=*/false,
                                /*ShouldRenumberMetadata=*/true));
    break;
  case IRGenOutputKind::LLVMBitcode: {
    // Emit a module summary by default for Regular LTO except ld64-based ones
    // (which use the legacy LTO API).
    bool EmitRegularLTOSummary =
        TargetMachine->getTargetTriple().getVendor() != llvm::Triple::Apple;

    if (Opts.LLVMLTOKind == IRGenLLVMLTOKind::Thin) {
      // ThinLTOBitcodeWriterPass requests ModuleSummaryIndexAnalysis, which
      // requires a GUID to be assigned to every GlobalValue. The LTO prelink
      // pipelines do that via AssignGUIDPass, but the O0 pipeline does not.
      MPM.addPass(AssignGUIDPass());
      MPM.addPass(ThinLTOBitcodeWriterPass(*out, nullptr));
    } else {
      if (EmitRegularLTOSummary) {
        Module->addModuleFlag(llvm::Module::Error, "ThinLTO", uint32_t(0));
        // Assume other sources are compiled with -fsplit-lto-unit (it's enabled
        // by default when -flto is specified on platforms that support regular
        // lto summary.)
        Module->addModuleFlag(llvm::Module::Error, "EnableSplitLTOUnit",
                              uint32_t(1));

        // BitcodeWriterPass with EmitSummaryIndex requests
        // ModuleSummaryIndexAnalysis, which requires a GUID to be assigned to
        // every GlobalValue; the per-module/O0 pipelines do not do that.
        MPM.addPass(AssignGUIDPass());
      }
      MPM.addPass(BitcodeWriterPass(
          *out, /*ShouldPreserveUseListOrder*/ false, EmitRegularLTOSummary));
    }
    break;
  }
  }

  MPM.run(*Module, MAM);

  if (!SaveIR.empty()) {
    std::error_code error;
    llvm::raw_fd_ostream irFile(SaveIR, error);
    if (irFile.has_error() || error)
      ABORT("cannot open LLVM-IR output file");

    Module->renumberMetadataForAssembly();
    Module->print(irFile, nullptr);
  }

  if (AlignModuleToPageSize) {
    align(Module);
  }
}

/// Computes the MD5 hash of the llvm \p Module including the compiler version
/// and options which influence the compilation.
static MD5::MD5Result getHashOfModule(const IRGenOptions &Opts,
                                      const llvm::Module *Module) {
  // Calculate the hash of the whole llvm module.
  MD5Stream HashStream;
  llvm::WriteBitcodeToFile(*Module, HashStream);

  // Update the hash with the compiler version. We want to recompile if the
  // llvm pipeline of the compiler changed.
  HashStream << version::getSwiftFullVersion();

  // Add all options which influence the llvm compilation but are not yet
  // reflected in the llvm module itself.
  Opts.writeLLVMCodeGenOptionsTo(HashStream);

  MD5::MD5Result result;
  HashStream.final(result);
  return result;
}

/// Returns false if the hash of the current module \p HashData matches the
/// hash which is stored in an existing output object file.
static bool needsRecompile(StringRef OutputFilename, ArrayRef<uint8_t> HashData,
                           llvm::GlobalVariable *HashGlobal,
                           llvm::sys::Mutex *DiagMutex) {
  if (OutputFilename.empty())
    return true;

  // The existing output file is not an input of the compilation, so it is not
  // in the virtual file system.
  auto BinaryOwner = [&] {
    auto BypassSandbox = llvm::sys::sandbox::scopedDisable();
    return object::createBinary(OutputFilename);
  }();
  if (!BinaryOwner) {
    consumeError(BinaryOwner.takeError());
    return true;
  }
  auto *ObjectFile = dyn_cast<object::ObjectFile>(BinaryOwner->getBinary());
  if (!ObjectFile)
    return true;

  StringRef HashSectionName = HashGlobal->getSection();
  // Strip the segment name. For mach-o the GlobalVariable's section name format
  // is <segment>,<section>.
  size_t Comma = HashSectionName.find_last_of(',');
  if (Comma != StringRef::npos)
    HashSectionName = HashSectionName.substr(Comma + 1);

  // Search for the section which holds the hash.
  for (auto &Section : ObjectFile->sections()) {
    llvm::Expected<StringRef> SectionNameOrErr = Section.getName();
    if (!SectionNameOrErr) {
      llvm::consumeError(SectionNameOrErr.takeError());
      continue;
    }

    StringRef SectionName = *SectionNameOrErr;
    if (SectionName == HashSectionName) {
      llvm::Expected<llvm::StringRef> SectionData = Section.getContents();
      if (!SectionData) {
        return true;
      }
      ArrayRef<uint8_t> PrevHashData(
          reinterpret_cast<const uint8_t *>(SectionData->data()),
          SectionData->size());
      LLVM_DEBUG(if (PrevHashData.size() == sizeof(MD5::MD5Result)) {
        if (DiagMutex) DiagMutex->lock();
        SmallString<32> HashStr;
        MD5::stringifyResult(
            *reinterpret_cast<MD5::MD5Result *>(
                const_cast<unsigned char *>(PrevHashData.data())),
            HashStr);
        llvm::dbgs() << OutputFilename << ": prev MD5=" << HashStr <<
          (HashData == PrevHashData ? " skipping\n" : " recompiling\n");
        if (DiagMutex) DiagMutex->unlock();
      });
      if (HashData == PrevHashData)
        return false;

      return true;
    }
  }
  return true;
}

static void countStatsPostIRGen(UnifiedStatsReporter &Stats,
                                const llvm::Module& Module) {
  auto &C = Stats.getFrontendCounters();
  // FIXME: calculate these in constant time if possible.
  C.NumIRGlobals += Module.global_size();
  C.NumIRFunctions += Module.getFunctionList().size();
  C.NumIRAliases += Module.alias_size();
  C.NumIRIFuncs += Module.ifunc_size();
  C.NumIRNamedMetaData += Module.named_metadata_size();
  C.NumIRValueSymbols += Module.getValueSymbolTable().size();
  C.NumIRComdatSymbols += Module.getComdatSymbolTable().size();
  for (auto const &Func : Module) {
    for (auto const &BB : Func) {
      ++C.NumIRBasicBlocks;
      C.NumIRInsts += BB.size();
    }
  }
}

namespace {
  class SwiftDiagnosticHandler final : public llvm::DiagnosticHandler {

  public:
    SwiftDiagnosticHandler(const IRGenOptions &Opts) : IRGenOpts(Opts) {}

    bool handleDiagnostics(const llvm::DiagnosticInfo &DI) override {
      // By default all backend diagnostics are swallowed here. When
      // -print-llvm-backend-diagnostics is set, let LLVM's default handler
      // print error-severity diagnostics (e.g. an unsupported relocation
      // reported by MC object emission) so the underlying message is visible;
      // performLLVM separately turns a recorded backend error into a frontend
      // failure.
      if (IRGenOpts.PrintLLVMBackendDiagnostics &&
          DI.getSeverity() == llvm::DS_Error)
        return false;
      return true;
    }

    bool isAnalysisRemarkEnabled(StringRef PassName) const override {
      return IRGenOpts.AnnotateCondFailMessage &&
        PassName == "annotation-remarks";
    }
    bool isMissedOptRemarkEnabled(StringRef PassName) const override {
      return IRGenOpts.AnnotateCondFailMessage &&
        PassName == "annotation-remarks";
    }
    bool isPassedOptRemarkEnabled(StringRef PassName) const override {
      return IRGenOpts.AnnotateCondFailMessage &&
        PassName == "annotation-remarks";
    }

    bool isAnyRemarkEnabled() const override {
      return IRGenOpts.AnnotateCondFailMessage;
    }

  private:
    const IRGenOptions &IRGenOpts;
  };
}

/// Run the LLVM passes. In multi-threaded compilation this will be done for
/// multiple LLVM modules in parallel.
bool swift::performLLVM(const IRGenOptions &Opts, DiagnosticEngine &Diags,
                        llvm::sys::Mutex *DiagMutex,
                        llvm::GlobalVariable *HashGlobal, llvm::Module *Module,
                        llvm::TargetMachine *TargetMachine,
                        llvm::IntrusiveRefCntPtr<llvm::vfs::FileSystem> FS,
                        StringRef OutputFilename,
                        llvm::vfs::OutputBackend &Backend,
                        UnifiedStatsReporter *Stats) {

  // Whenever we leave this function, finalize the main remark streamer (if the
  // context owns one). Finalization flushes the remark string table to the end
  // of the remarks file and deregisters the streamer from the context. It must
  // happen before the streamer (owned by the context) is destroyed, both to
  // produce a valid remarks file and to satisfy the RemarkStreamer destructor's
  // assertion that its serializer was released. Using a scope guard ensures
  // this covers every early return (e.g. incremental codegen skipping the
  // object file), not just the successful codegen path.
  auto &Ctxt = Module->getContext();
  SWIFT_DEFER {
    if (Ctxt.getMainRemarkStreamer())
      llvm::finalizeLLVMOptimizationRemarks(Ctxt);
  };

  if (Opts.UseIncrementalLLVMCodeGen && HashGlobal) {
    // Check if we can skip the llvm part of the compilation if we have an
    // existing object file which was generated from the same llvm IR.
    auto hash = getHashOfModule(Opts, Module);

    LLVM_DEBUG(
      if (DiagMutex) DiagMutex->lock();
      SmallString<32> ResultStr;
      MD5::stringifyResult(hash, ResultStr);
      llvm::dbgs() << OutputFilename << ": MD5=" << ResultStr << '\n';
      if (DiagMutex) DiagMutex->unlock();
    );

    ArrayRef<uint8_t> HashData(reinterpret_cast<uint8_t *>(&hash),
                               sizeof(hash));
    if (Opts.OutputKind == IRGenOutputKind::ObjectFile &&
        !Opts.PrintInlineTree && !Opts.AlwaysCompile &&
        !needsRecompile(OutputFilename, HashData, HashGlobal, DiagMutex)) {
      // The llvm IR did not change. We don't need to re-create the object file.
      return false;
    }

    // Store the hash in the global variable so that it is written into the
    // object file.
    auto *HashConstant = ConstantDataArray::get(Module->getContext(), HashData);
    HashGlobal->setInitializer(HashConstant);
  }

  std::optional<llvm::vfs::OutputFile> OutputFile;
  SWIFT_DEFER {
    if (!OutputFile)
      return;
    if (auto E = OutputFile->keep()) {
      diagnoseSync(Diags, DiagMutex, SourceLoc(), diag::error_closing_output,
                   OutputFilename, toString(std::move(E)));
    }
  };
  if (!OutputFilename.empty()) {
    // Try to open the output file.  Clobbering an existing file is fine.
    // Open in binary mode if we're doing binary output.
    llvm::vfs::OutputConfig Config;
    if (auto E =
            Backend.createFile(OutputFilename, Config).moveInto(OutputFile)) {
      diagnoseSync(Diags, DiagMutex, SourceLoc(), diag::error_opening_output,
                   OutputFilename, toString(std::move(E)));
      return true;
    }

    if (Opts.OutputKind == IRGenOutputKind::LLVMAssemblyBeforeOptimization) {
      Module->renumberMetadataForAssembly();
      Module->print(*OutputFile, nullptr);
      return false;
    }
  } else {
    assert(Opts.OutputKind == IRGenOutputKind::Module && "no output specified");
  }

  if (!SaveIRGen.empty()) {
    std::error_code error;
    llvm::raw_fd_ostream irgenFile(SaveIRGen, error);
    if (irgenFile.has_error() || error)
      ABORT("cannot open LLVM-IR output file");

    Module->renumberMetadataForAssembly();
    Module->print(irgenFile, nullptr);
  }

  std::unique_ptr<llvm::DiagnosticHandler> OldDiagnosticHandler =
          Ctxt.getDiagnosticHandler();
  Ctxt.setDiagnosticHandler(std::make_unique<SwiftDiagnosticHandler>(Opts));

  performLLVMOptimizations(Opts, Diags, DiagMutex, Module, TargetMachine, FS,
                           OutputFile ? &OutputFile->getOS() : nullptr);

  if (Stats && Stats->isCollectingSubsystem("IRModule")) {
    if (DiagMutex)
      DiagMutex->lock();
    countStatsPostIRGen(*Stats, *Module);
    if (DiagMutex)
      DiagMutex->unlock();
  }

  if (OutputFilename.empty())
    return false;

  std::unique_ptr<raw_fd_ostream> CASIDFile;
  if (Opts.UseCASBackend && Opts.EmitCASIDFile &&
      Opts.CASObjMode != llvm::CASBackendMode::CASID &&
      Opts.OutputKind == IRGenOutputKind::ObjectFile && OutputFilename != "-") {
    std::string OutputFilenameCASID = std::string(OutputFilename);
    OutputFilenameCASID.append(".casid");
    std::error_code EC;
    CASIDFile = std::make_unique<raw_fd_ostream>(OutputFilenameCASID, EC);
    if (EC) {
      diagnoseSync(Diags, DiagMutex, SourceLoc(), diag::error_opening_output,
                   OutputFilename, std::move(EC.message()));
      return true;
    }
  }

  auto res = compileAndWriteLLVM(Module, TargetMachine, Opts, Stats, Diags,
                                 *OutputFile, DiagMutex,
                                 CASIDFile ? CASIDFile.get() : nullptr);

  // The LLVM backend reports MC/codegen errors (e.g. an unsupported relocation)
  // through the LLVMContext diagnostic handler, which records them but does not
  // by itself fail this function. Without this check IRGen would keep the
  // empty/partial object file and return success, turning a real compiler error
  // into a confusing downstream link failure ("file is empty in '...'.o").
  if (const auto *DiagHandler = Ctxt.getDiagHandlerPtr();
      DiagHandler && DiagHandler->HasErrors) {
    diagnoseSync(Diags, DiagMutex, SourceLoc(),
                 diag::error_generating_object_file, OutputFilename);
    res = true;
  }

  Ctxt.setDiagnosticHandler(std::move(OldDiagnosticHandler));

  return res;
}

bool swift::compileAndWriteLLVM(
    llvm::Module *module, llvm::TargetMachine *targetMachine,
    const IRGenOptions &opts, UnifiedStatsReporter *stats,
    DiagnosticEngine &diags, llvm::raw_pwrite_stream &out,
    llvm::sys::Mutex *diagMutex, llvm::raw_pwrite_stream *casid) {

  // Set up the final code emission pass. Bitcode/LLVM IR is emitted as part of
  // the optimization pass pipeline.
  switch (opts.OutputKind) {
  case IRGenOutputKind::LLVMAssemblyBeforeOptimization:
    llvm_unreachable("Should be handled earlier.");
  case IRGenOutputKind::Module:
    break;
  case IRGenOutputKind::LLVMAssemblyAfterOptimization:
    break;
  case IRGenOutputKind::LLVMBitcode: {
    break;
  }
  case IRGenOutputKind::NativeAssembly:
  case IRGenOutputKind::ObjectFile: {
    legacy::PassManager EmitPasses;
    CodeGenFileType FileType;
    FileType =
        (opts.OutputKind == IRGenOutputKind::NativeAssembly ? CodeGenFileType::AssemblyFile
                                                            : CodeGenFileType::ObjectFile);
    EmitPasses.add(createTargetTransformInfoWrapperPass(
        targetMachine->getTargetIRAnalysis()));

    bool fail = targetMachine->addPassesToEmitFile(
        EmitPasses, out, nullptr, FileType, !opts.Verify, nullptr, casid);
    if (fail) {
      diagnoseSync(diags, diagMutex, SourceLoc(),
                   diag::error_codegen_init_fail);
      return true;
    }

    EmitPasses.run(*module);
    break;
  }
  }

  if (stats) {
    if (diagMutex)
      diagMutex->lock();
    stats->getFrontendCounters().NumLLVMBytesOutput += out.tell();
    if (diagMutex)
      diagMutex->unlock();
  }
  return false;
}

static void setPointerAuthOptions(PointerAuthOptions &opts,
                                  const clang::PointerAuthOptions &clangOpts,
                                  const IRGenOptions &irgenOpts) {
  // Intentionally do a slice-assignment to copy over the clang options.
  static_cast<clang::PointerAuthOptions&>(opts) = clangOpts;

  assert(clangOpts.FunctionPointers);
  if (clangOpts.FunctionPointers.getKind() != PointerAuthSchema::Kind::ARM8_3)
    return;

  using Discrimination = PointerAuthSchema::Discrimination;

  // A key suitable for code pointers that might be used anywhere in the ABI.
  auto codeKey = clangOpts.FunctionPointers.getARM8_3Key();

  // A key suitable for data pointers that might be used anywhere in the ABI.
  // Using a data key for data pointers and vice-versa is important for
  // ABI future-proofing.
  auto dataKey = PointerAuthSchema::ARM8_3Key::ASDA;

  // A key suitable for code pointers that are only used in private
  // situations.  Do not use this key for any sort of signature that
  // might end up on a global constant initializer.
  auto nonABICodeKey = PointerAuthSchema::ARM8_3Key::ASIB;

  // A key suitable for data pointers that are only used in private
  // situations.  Do not use this key for any sort of signature that
  // might end up on a global constant initializer.
  auto nonABIDataKey = PointerAuthSchema::ARM8_3Key::ASDB;

  // If you change anything here, be sure to update <ptrauth.h>.
  opts.SwiftFunctionPointers =
    PointerAuthSchema(codeKey, /*address*/ false, Discrimination::Type);
  opts.KeyPaths =
    PointerAuthSchema(codeKey, /*address*/ true, Discrimination::Decl);
  opts.ValueWitnesses =
    PointerAuthSchema(codeKey, /*address*/ true, Discrimination::Decl);
  opts.ValueWitnessTable =
    PointerAuthSchema(dataKey, /*address*/ true, Discrimination::Constant,
                      SpecialPointerAuthDiscriminators::ValueWitnessTable);
  opts.ProtocolWitnesses =
    PointerAuthSchema(codeKey, /*address*/ true, Discrimination::Decl);
  // Associated type and associated conformance witnesses are data pointers:
  // a mangled name or metadata, and a witness table.
  opts.ProtocolAssociatedTypeAccessFunctions =
    PointerAuthSchema(dataKey, /*address*/ true, Discrimination::Decl);
  opts.ProtocolAssociatedTypeWitnessTableAccessFunctions =
    PointerAuthSchema(dataKey, /*address*/ true, Discrimination::Decl);
  opts.SwiftClassMethods =
    PointerAuthSchema(codeKey, /*address*/ true, Discrimination::Decl);
  opts.SwiftClassMethodPointers =
    PointerAuthSchema(codeKey, /*address*/ false, Discrimination::Decl);
  opts.HeapDestructors =
    PointerAuthSchema(codeKey, /*address*/ true, Discrimination::Decl);
  opts.EmbeddedHeapObjectMetadata =
    PointerAuthSchema(dataKey, /*address*/ true, Discrimination::Constant,
                      SpecialPointerAuthDiscriminators::ObjCISA);

  // Partial-apply captures are not ABI and can use a more aggressive key.
  opts.PartialApplyCapture =
    PointerAuthSchema(nonABICodeKey, /*address*/ true, Discrimination::Decl);

  opts.TypeDescriptors =
    PointerAuthSchema(dataKey, /*address*/ true, Discrimination::Decl);
  opts.TypeDescriptorsAsArguments =
    PointerAuthSchema(dataKey, /*address*/ false, Discrimination::Decl);

  opts.TypeLayoutString =
    PointerAuthSchema(dataKey, /*address*/ true, Discrimination::Decl);

  opts.SwiftDynamicReplacements =
    PointerAuthSchema(codeKey, /*address*/ true, Discrimination::Decl);
  opts.SwiftDynamicReplacementKeys =
    PointerAuthSchema(dataKey, /*address*/ true, Discrimination::Decl);

  opts.ProtocolConformanceDescriptors =
      PointerAuthSchema(dataKey, /*address*/ true, Discrimination::Decl);
  opts.ProtocolConformanceDescriptorsAsArguments =
      PointerAuthSchema(dataKey, /*address*/ false, Discrimination::Decl);

  opts.ProtocolRequirementDescriptors = PointerAuthSchema(
      dataKey, /*address*/ true, Discrimination::Constant,
      SpecialPointerAuthDiscriminators::ProtocolRequirement);
  opts.ClassMethodDescriptors = PointerAuthSchema(
      dataKey, /*address*/ true, Discrimination::Constant,
      SpecialPointerAuthDiscriminators::ClassMethodDescriptor);
  // The runtime that ships in the OS uses the hashes of the names, so check
  // that the discriminators match them.
  assert(SpecialPointerAuthDiscriminators::ProtocolRequirement ==
             llvm::getPointerAuthStableSipHash("ProtocolRequirement") &&
         SpecialPointerAuthDiscriminators::ClassMethodDescriptor ==
             llvm::getPointerAuthStableSipHash("ClassMethodDescriptor"));
  opts.ClassMethodDescriptorsAsArguments = PointerAuthSchema(
      dataKey, /*address*/ false, Discrimination::Constant,
      SpecialPointerAuthDiscriminators::ClassMethodDescriptor);

  opts.ProtocolDescriptorsAsArguments =
      PointerAuthSchema(dataKey, /*address*/ false, Discrimination::Decl);

  opts.OpaqueTypeDescriptorsAsArguments =
      PointerAuthSchema(dataKey, /*address*/ false, Discrimination::Decl);

  opts.ContextDescriptorsAsArguments =
      PointerAuthSchema(dataKey, /*address*/ false, Discrimination::Decl);

  opts.OpaqueTypeDescriptorsAsArguments =
      PointerAuthSchema(dataKey, /*address*/ false, Discrimination::Decl);

  opts.ContextDescriptorsAsArguments =
      PointerAuthSchema(dataKey, /*address*/ false, Discrimination::Decl);

  // Coroutine resumption functions are never stored globally in the ABI,
  // so we can do some things that aren't normally okay to do.  However,
  // we can't use ASIB because that would break ARM64 interoperation.
  // The address used in the discrimination is not the address where the
  // function pointer is signed, but the address of the coroutine buffer.
  opts.YieldManyResumeFunctions =
      PointerAuthSchema(codeKey, /*address*/ true, Discrimination::Type);
  opts.YieldOnceResumeFunctions =
      PointerAuthSchema(codeKey, /*address*/ true, Discrimination::Type);
  opts.YieldOnce2ResumeFunctions =
      PointerAuthSchema(codeKey, /*address*/ true, Discrimination::Type);

  opts.ResilientClassStubInitCallbacks =
      PointerAuthSchema(codeKey, /*address*/ true, Discrimination::Constant,
      SpecialPointerAuthDiscriminators::ResilientClassStubInitCallback);

  opts.AsyncSwiftFunctionPointers =
      PointerAuthSchema(dataKey, /*address*/ false, Discrimination::Type);

  opts.AsyncSwiftClassMethods =
      PointerAuthSchema(dataKey, /*address*/ true, Discrimination::Decl);

  opts.AsyncProtocolWitnesses =
      PointerAuthSchema(dataKey, /*address*/ true, Discrimination::Decl);

  opts.AsyncSwiftClassMethodPointers =
      PointerAuthSchema(dataKey, /*address*/ false, Discrimination::Decl);

  opts.AsyncSwiftDynamicReplacements =
      PointerAuthSchema(dataKey, /*address*/ true, Discrimination::Decl);

  opts.AsyncPartialApplyCapture =
      PointerAuthSchema(nonABIDataKey, /*address*/ true, Discrimination::Decl);

  opts.AsyncContextParent =
      PointerAuthSchema(dataKey, /*address*/ true, Discrimination::Constant,
                        SpecialPointerAuthDiscriminators::AsyncContextParent);

  opts.AsyncContextResume =
      PointerAuthSchema(codeKey, /*address*/ true, Discrimination::Constant,
                        SpecialPointerAuthDiscriminators::AsyncContextResume);

  opts.TaskResumeFunction =
      PointerAuthSchema(codeKey, /*address*/ true, Discrimination::Constant,
                        SpecialPointerAuthDiscriminators::TaskResumeFunction);

  opts.TaskResumeContext =
      PointerAuthSchema(dataKey, /*address*/ true, Discrimination::Constant,
                        SpecialPointerAuthDiscriminators::TaskResumeContext);

  opts.CancellationNotificationWithReasonFunction = PointerAuthSchema(
      codeKey, /*address*/ true, Discrimination::Constant,
      SpecialPointerAuthDiscriminators::
          CancellationNotificationWithReasonFunction);

  opts.EscalationNotificationFunction = PointerAuthSchema(
      codeKey, /*address*/ true, Discrimination::Constant,
      SpecialPointerAuthDiscriminators::EscalationNotificationFunction);

  opts.AsyncContextExtendedFrameEntry = PointerAuthSchema(
      dataKey, /*address*/ true, Discrimination::Constant,
      SpecialPointerAuthDiscriminators::SwiftAsyncContextExtendedFrameEntry);

  opts.ExtendedExistentialTypeShape =
      PointerAuthSchema(dataKey, /*address*/ false,
                        Discrimination::Constant,
                        SpecialPointerAuthDiscriminators
                          ::ExtendedExistentialTypeShape);

  opts.NonUniqueExtendedExistentialTypeShape =
      PointerAuthSchema(dataKey, /*address*/ false,
                        Discrimination::Constant,
                        SpecialPointerAuthDiscriminators
                          ::NonUniqueExtendedExistentialTypeShape);

  opts.ClangTypeTaskContinuationFunction = PointerAuthSchema(
      codeKey, /*address*/ false, Discrimination::Constant,
      SpecialPointerAuthDiscriminators::ClangTypeTaskContinuationFunction);

  opts.GetExtraInhabitantTagFunction = PointerAuthSchema(
      codeKey, /*address*/ false, Discrimination::Constant,
      SpecialPointerAuthDiscriminators::GetExtraInhabitantTagFunction);

  opts.StoreExtraInhabitantTagFunction = PointerAuthSchema(
      codeKey, /*address*/ false, Discrimination::Constant,
      SpecialPointerAuthDiscriminators::StoreExtraInhabitantTagFunction);

  if (irgenOpts.UseRelativeProtocolWitnessTables)
    opts.RelativeProtocolWitnessTable = PointerAuthSchema(
        dataKey, /*address*/ false, Discrimination::Constant,
        SpecialPointerAuthDiscriminators::RelativeProtocolWitnessTable);

  opts.CoroSwiftFunctionPointers =
      PointerAuthSchema(dataKey, /*address*/ false, Discrimination::Type);

  opts.CoroSwiftClassMethods =
      PointerAuthSchema(dataKey, /*address*/ true, Discrimination::Decl);

  opts.CoroProtocolWitnesses =
      PointerAuthSchema(dataKey, /*address*/ true, Discrimination::Decl);

  opts.CoroSwiftClassMethodPointers =
      PointerAuthSchema(dataKey, /*address*/ false, Discrimination::Decl);

  opts.CoroSwiftDynamicReplacements =
      PointerAuthSchema(dataKey, /*address*/ true, Discrimination::Decl);

  opts.CoroPartialApplyCapture =
      PointerAuthSchema(nonABIDataKey, /*address*/ true, Discrimination::Decl);

  opts.CoroAllocationFunction = PointerAuthSchema(
      codeKey, /*address*/ true, Discrimination::Constant,
      SpecialPointerAuthDiscriminators::CoroAllocationFunction);

  opts.CoroDeallocationFunction = PointerAuthSchema(
      codeKey, /*address*/ true, Discrimination::Constant,
      SpecialPointerAuthDiscriminators::CoroDeallocationFunction);

  opts.CoroFrameAllocationFunction = PointerAuthSchema(
      codeKey, /*address*/ true, Discrimination::Constant,
      SpecialPointerAuthDiscriminators::CoroFrameAllocationFunction);

  opts.CoroFrameDeallocationFunction = PointerAuthSchema(
      codeKey, /*address*/ true, Discrimination::Constant,
      SpecialPointerAuthDiscriminators::CoroFrameDeallocationFunction);
}

std::unique_ptr<llvm::TargetMachine>
swift::createTargetMachine(const IRGenOptions &Opts, ASTContext &Ctx,
                           std::shared_ptr<llvm::cas::ObjectStore> CAS) {
  CodeGenOptLevel OptLevel = Opts.shouldOptimize()
                                   ? CodeGenOptLevel::Default // -Os
                                   : CodeGenOptLevel::None;

  // Set up TargetOptions and create the target features string.
  TargetOptions TargetOpts;
  std::string CPU;
  std::string EffectiveClangTriple;
  std::vector<std::string> targetFeaturesArray;
  std::tie(TargetOpts, CPU, targetFeaturesArray, EffectiveClangTriple) =
      getIRTargetOptions(Opts, Ctx, std::move(CAS));
  const llvm::Triple &EffectiveTriple = llvm::Triple(EffectiveClangTriple);
  std::string targetFeatures;
  if (!targetFeaturesArray.empty()) {
    llvm::SubtargetFeatures features;
    for (const std::string &feature : targetFeaturesArray)
      if (!shouldRemoveTargetFeature(feature)) {
        features.AddFeature(feature);
      }
    targetFeatures = features.getString();
  }

  // Set up pointer-authentication.
  if (auto loader = Ctx.getClangModuleLoader()) {
    auto &clangInstance = loader->getClangInstance();
    if (clangInstance.getLangOpts().PointerAuthCalls) {
      // FIXME: This is gross. This needs to be done in the Frontend
      // after the module loaders are set up, and where these options are
      // formally not const.
      setPointerAuthOptions(const_cast<IRGenOptions &>(Opts).PointerAuth,
                            clangInstance.getCodeGenOpts().PointerAuth, Opts);
    }
  }

  std::string Error;
  const Target *Target = TargetRegistry::lookupTarget(EffectiveTriple, Error);
  if (!Target) {
    Ctx.Diags.diagnose(SourceLoc(), diag::no_llvm_target, EffectiveTriple.str(),
                       Error);
    return nullptr;
  }


  // On Cygwin 64 bit, dlls are loaded above the max address for 32 bits.
  // This means that the default CodeModel causes generated code to segfault
  // when run.
  std::optional<CodeModel::Model> cmodel = std::nullopt;
  if (EffectiveTriple.isArch64Bit() && EffectiveTriple.isWindowsCygwinEnvironment())
    cmodel = CodeModel::Large;

  // Use the relocation model that Clang resolved for this target. This keeps
  // Swift's code generation consistent with any C/C++ code Clang emits into the
  // module, and lets `-Xcc` PIC flags (e.g. -fno-pic) affect Swift's model too.
  // If there is no Clang importer, fall back to Swift's default: PIC
  // everywhere except Windows, which is implicitly position-independent.
  Reloc::Model relocModel =
      EffectiveTriple.isOSWindows() ? Reloc::Static : Reloc::PIC_;
  if (auto *clangImporter =
          static_cast<ClangImporter *>(Ctx.getClangModuleLoader()))
    relocModel = clangImporter->getCodeGenOpts().RelocationModel;

  // Create a target machine.
  llvm::TargetMachine *TargetMachine = Target->createTargetMachine(
      EffectiveTriple, CPU, targetFeatures, TargetOpts, relocModel,
      cmodel, OptLevel);
  if (!TargetMachine) {
    Ctx.Diags.diagnose(SourceLoc(), diag::no_llvm_target,
                       EffectiveTriple.str(), "no LLVM target machine");
    return nullptr;
  }
  return std::unique_ptr<llvm::TargetMachine>(TargetMachine);
}

IRGenerator::IRGenerator(const IRGenOptions &options, SILModule &module,
                         std::shared_ptr<llvm::cas::ObjectStore> CAS)
    : Opts(options), SIL(module), CAS(std::move(CAS)), QueueIndex(0) {}

std::unique_ptr<llvm::TargetMachine> IRGenerator::createTargetMachine() {
  return ::createTargetMachine(Opts, SIL.getASTContext(), CAS);
}

// With -embed-bitcode, save a copy of the llvm IR as data in the
// __LLVM,__bitcode section and save the command-line options in the
// __LLVM,__swift_cmdline section.
static void embedBitcode(llvm::Module *M, const IRGenOptions &Opts)
{
  if (Opts.EmbedMode == IRGenEmbedMode::None)
    return;

  // Save llvm.compiler.used and remove it.
  SmallVector<llvm::Constant*, 2> UsedArray;
  SmallVector<llvm::GlobalValue*, 4> UsedGlobals;
  auto *UsedElementType = llvm::PointerType::getUnqual(M->getContext());
  llvm::GlobalVariable *Used =
    collectUsedGlobalVariables(*M, UsedGlobals, true);
  for (auto *GV : UsedGlobals) {
    if (GV->getName() != "llvm.embedded.module" &&
        GV->getName() != "llvm.cmdline")
      UsedArray.push_back(
          ConstantExpr::getPointerBitCastOrAddrSpaceCast(GV, UsedElementType));
  }
  if (Used)
    Used->eraseFromParent();

  // Embed the bitcode for the llvm module.
  std::string Data;
  llvm::raw_string_ostream OS(Data);
  if (Opts.EmbedMode == IRGenEmbedMode::EmbedBitcode)
    llvm::WriteBitcodeToFile(*M, OS);

  ArrayRef<uint8_t> ModuleData(
      reinterpret_cast<const uint8_t *>(OS.str().data()), OS.str().size());
  llvm::Constant *ModuleConstant =
    llvm::ConstantDataArray::get(M->getContext(), ModuleData);
  llvm::GlobalVariable *GV = new llvm::GlobalVariable(*M,
                                       ModuleConstant->getType(), true,
                                       llvm::GlobalValue::PrivateLinkage,
                                       ModuleConstant);
  UsedArray.push_back(
    llvm::ConstantExpr::getPointerBitCastOrAddrSpaceCast(GV, UsedElementType));
  GV->setSection("__LLVM,__bitcode");
  if (llvm::GlobalVariable *Old =
      M->getGlobalVariable("llvm.embedded.module", true)) {
    GV->takeName(Old);
    Old->replaceAllUsesWith(GV);
    delete Old;
  } else {
    GV->setName("llvm.embedded.module");
  }

  // Embed command-line options.
  ArrayRef<uint8_t>
      CmdData(reinterpret_cast<const uint8_t *>(Opts.CmdArgs.data()),
              Opts.CmdArgs.size());
  llvm::Constant *CmdConstant =
    llvm::ConstantDataArray::get(M->getContext(), CmdData);
  GV = new llvm::GlobalVariable(*M, CmdConstant->getType(), true,
                                llvm::GlobalValue::PrivateLinkage,
                                CmdConstant);
  GV->setSection("__LLVM,__swift_cmdline");
  UsedArray.push_back(
    llvm::ConstantExpr::getPointerBitCastOrAddrSpaceCast(GV, UsedElementType));
  if (llvm::GlobalVariable *Old = M->getGlobalVariable("llvm.cmdline", true)) {
    GV->takeName(Old);
    Old->replaceAllUsesWith(GV);
    delete Old;
  } else {
    GV->setName("llvm.cmdline");
  }

  if (UsedArray.empty())
    return;

  // Recreate llvm.compiler.used.
  auto *ATy = llvm::ArrayType::get(UsedElementType, UsedArray.size());
  auto *NewUsed = new GlobalVariable(
           *M, ATy, false, llvm::GlobalValue::AppendingLinkage,
           llvm::ConstantArray::get(ATy, UsedArray), "llvm.compiler.used");
  NewUsed->setSection("llvm.metadata");
}

static void initLLVMModule(IRGenModule &IGM, SILModule &SIL, std::optional<unsigned> idx = {}) {
  auto *Module = IGM.getModule();
  assert(Module && "Expected llvm:Module for IR generation!");

  Module->setTargetTriple(IGM.Triple);

  if (IGM.Context.LangOpts.SDKVersion) {
    if (Module->getSDKVersion().empty())
      Module->setSDKVersion(*IGM.Context.LangOpts.SDKVersion);
    else
      assert(Module->getSDKVersion() == *IGM.Context.LangOpts.SDKVersion);
  }

  if (!IGM.VariantTriple.str().empty()) {
    if (Module->getDarwinTargetVariantTriple().empty()) {
      Module->setDarwinTargetVariantTriple(IGM.VariantTriple.str());
    } else {
      assert(Module->getDarwinTargetVariantTriple() == IGM.VariantTriple.str());
    }
  }

  if (IGM.Context.LangOpts.VariantSDKVersion) {
    if (Module->getDarwinTargetVariantSDKVersion().empty())
      Module->setDarwinTargetVariantSDKVersion(*IGM.Context.LangOpts.VariantSDKVersion);
    else
      assert(Module->getDarwinTargetVariantSDKVersion() ==
               *IGM.Context.LangOpts.VariantSDKVersion);
  }

  // Set the module's string representation.
  Module->setDataLayout(IGM.DataLayout.getStringRepresentation());

  auto *MDNode = IGM.getModule()->getOrInsertNamedMetadata("swift.module.flags");
  auto &Context = IGM.getModule()->getContext();
  auto *Value = SIL.getSwiftModule()->isStdlibModule()
              ? llvm::ConstantInt::getTrue(Context)
              : llvm::ConstantInt::getFalse(Context);
  MDNode->addOperand(llvm::MDTuple::get(Context,
                                        {llvm::MDString::get(Context,
                                                             "standard-library"),
                                         llvm::ConstantAsMetadata::get(Value)}));

  if (auto *SILstreamer = SIL.getSILRemarkStreamer()) {
    if (!SILstreamer->isInLLVMContext()) {
      // Install RemarkStreamer into LLVM. This is required even if no LLVM
      // remarks are enabled, because the AsmPrinter serializes meta information
      // about the remarks into the object file.
      SILstreamer->intoLLVMContext(Context);
      auto &RS = *IGM.getLLVMContext().getMainRemarkStreamer();
      if (IGM.getOptions().AnnotateCondFailMessage) {
        Context.setLLVMRemarkStreamer(
           std::make_unique<llvm::LLVMRemarkStreamer>(RS));
      } else {
        // Don't filter for now.
        Context.setLLVMRemarkStreamer(
            std::make_unique<llvm::LLVMRemarkStreamer>(RS));
      }
    } else {
      assert(idx && "Not generating multiple output files?");

      // Construct llvmremarkstreamer objects for LLVM remarks originating in
      // the LLVM backend and install it in the remaining LLVMModule(s).
      // Without a record for this file (fewer record paths than files), its
      // LLVM remarks are not recorded.
      auto &SILOpts = SIL.getOptions();
      auto *stream = SILstreamer->getAuxStream(*idx - 1);
      if (!stream)
        return;

      const auto &filename = SILOpts.AuxOptRecordFiles[*idx - 1];
      auto &diagEngine = SIL.getASTContext().Diags;
      const auto format = SILOpts.OptRecordFormat;
      llvm::Expected<std::unique_ptr<llvm::remarks::RemarkSerializer>>
          remarkSerializerOrErr =
              llvm::remarks::createRemarkSerializer(format, *stream);
      if (llvm::Error err = remarkSerializerOrErr.takeError()) {
        diagEngine.diagnose(SourceLoc(), diag::error_creating_remark_serializer,
                            toString(std::move(err)));
        return;
      }

      auto sectionFilename = SILRemarkStreamer::getRemarksSectionFilename(
          filename, SIL.getASTContext());
      auto auxRS = std::make_unique<llvm::remarks::RemarkStreamer>(
          std::move(*remarkSerializerOrErr),
          sectionFilename ? std::optional<StringRef>(*sectionFilename)
                          : std::nullopt);
      const auto passes = SILOpts.OptRecordPasses;
      if (!passes.empty()) {
        if (llvm::Error err = auxRS->setFilter(passes)) {
          diagEngine.diagnose(SourceLoc(), diag::error_creating_remark_serializer,
                          toString(std::move(err)));
          return ;
        }
      }

      Context.setMainRemarkStreamer(std::move(auxRS));
      Context.setLLVMRemarkStreamer(
        std::make_unique<llvm::LLVMRemarkStreamer>(
          *Context.getMainRemarkStreamer()));
    }
  }
}

std::pair<IRGenerator *, IRGenModule *>
swift::irgen::createIRGenModule(SILModule *SILMod, StringRef OutputFilename,
                                StringRef MainInputFilenameForDebugInfo,
                                StringRef PrivateDiscriminator,
                                IRGenOptions &Opts) {
  IRGenerator *irgen = new IRGenerator(Opts, *SILMod);
  auto targetMachine = irgen->createTargetMachine();
  if (!targetMachine) {
    delete irgen;
    return std::make_pair(nullptr, nullptr);
  }
  // Create the IR emitter.
  IRGenModule *IGM = new IRGenModule(
      *irgen, std::move(targetMachine), nullptr, "", OutputFilename,
      MainInputFilenameForDebugInfo, PrivateDiscriminator, "");

  initLLVMModule(*IGM, *SILMod);

  return std::pair<IRGenerator *, IRGenModule *>(irgen, IGM);
}

void swift::irgen::deleteIRGenModule(
    std::pair<IRGenerator *, IRGenModule *> &IRGenPair) {
  delete IRGenPair.second;
  delete IRGenPair.first;
}

/// Run the IRGen preparation SIL pipeline. Passes have access to the
/// IRGenModule.
static void runIRGenPreparePasses(SILModule &Module,
                                  irgen::IRGenModule &IRModule) {
  auto &opts = Module.getOptions();
  auto plan = SILPassPipelinePlan::getIRGenPreparePassPipeline(opts);
  executePassPipelinePlan(&Module, plan, /*isMandatory*/ true, &IRModule);
}

namespace {
using IREntitiesToEmit = SmallVector<LinkEntity, 1>;

struct SymbolSourcesToEmit {
  SILRefsToEmit silRefsToEmit;
  IREntitiesToEmit irEntitiesToEmit;
};

static std::optional<SymbolSourcesToEmit>
getSymbolSourcesToEmit(const IRGenDescriptor &desc) {
  if (!desc.SymbolsToEmit)
    return std::nullopt;

  assert(!desc.SILMod && "Already emitted SIL?");

  // First retrieve the symbol source map to figure out what we need to build,
  // making sure to include non-public symbols.
  auto &ctx = desc.getParentModule()->getASTContext();
  auto tbdDesc = desc.getTBDGenDescriptor();
  tbdDesc.getOptions().PublicOrPackageSymbolsOnly = false;
  const auto *symbolMap =
      evaluateOrFatal(ctx.evaluator, SymbolSourceMapRequest{std::move(tbdDesc)});

  // Then split up the symbols so they can be emitted by the appropriate part
  // of the pipeline.
  SILRefsToEmit silRefsToEmit;
  IREntitiesToEmit irEntitiesToEmit;
  for (const auto &symbol : *desc.SymbolsToEmit) {
    auto itr = symbolMap->find(symbol);
    assert(itr != symbolMap->end() && "Couldn't find symbol");
    const auto &source = itr->getValue();
    switch (source.kind) {
    case SymbolSource::Kind::SIL:
      silRefsToEmit.push_back(source.getSILDeclRef());
      break;
    case SymbolSource::Kind::IR:
      irEntitiesToEmit.push_back(source.getIRLinkEntity());
      break;
    case SymbolSource::Kind::LinkerDirective:
    case SymbolSource::Kind::Unknown:
    case SymbolSource::Kind::Global:
      llvm_unreachable("Not supported");
    }
  }
  return SymbolSourcesToEmit{silRefsToEmit, irEntitiesToEmit};
}
} // end of anonymous namespace

/// Generates LLVM IR, runs the LLVM passes and produces the output file.
/// All this is done in a single thread.
GeneratedModule IRGenRequest::evaluate(Evaluator &evaluator,
                                       IRGenDescriptor desc) const {
  const auto &Opts = desc.Opts;
  const auto &PSPs = desc.PSPs;
  auto *M = desc.getParentModule();
  auto &Ctx = M->getASTContext();
  assert(!Ctx.hadError());

  auto symsToEmit = getSymbolSourcesToEmit(desc);
  assert(!symsToEmit || symsToEmit->irEntitiesToEmit.empty() &&
         "IR symbol emission not implemented yet");

  // If we've been provided a SILModule, use it. Otherwise request the lowered
  // SIL for the file or module.
  auto SILMod = std::unique_ptr<SILModule>(desc.SILMod);
  SWIFT_DEFER {
    if (SILMod && Ctx.Stats)
      Ctx.Stats->retainUntilFlushed(std::move(SILMod));
  };
  if (!SILMod) {
    auto loweringDesc = ASTLoweringDescriptor{desc.Ctx, desc.Conv, desc.SILOpts,
                                              nullptr, std::nullopt};
    SILMod = evaluateOrFatal(Ctx.evaluator, LoweredSILRequest{loweringDesc});

    // If there was an error, bail.
    if (Ctx.hadError())
      return GeneratedModule::null();
  }

  auto filesToEmit = desc.getFilesToEmit();
  auto *primaryFile =
      dyn_cast_or_null<SourceFile>(dyn_cast<FileUnit *>(desc.Ctx));

  IRGenerator irgen(Opts, *SILMod, desc.CAS);

  auto targetMachine = irgen.createTargetMachine();
  if (!targetMachine) return GeneratedModule::null();

  std::string cacheKeyForJob;
  if (desc.cacheKeyForJob) {
    auto moduleKey =
        createCompileJobCacheKeyForOutput(*desc.CAS, *desc.cacheKeyForJob, 0);
    if (!moduleKey) {
      Ctx.Diags.diagnose(SourceLoc(), diag::error_cas,
                         "IRGenModule compute cache key",
                         toString(moduleKey.takeError()));
      return GeneratedModule::null();
    }
    cacheKeyForJob = desc.CAS->getID(*moduleKey).toString();
  }

  // Create the IR emitter.
  IRGenModule IGM(irgen, std::move(targetMachine), primaryFile, desc.ModuleName,
                  PSPs.OutputFilename, PSPs.MainInputFilenameForDebugInfo,
                  desc.PrivateDiscriminator, cacheKeyForJob);

  initLLVMModule(IGM, *SILMod);

  // Run SIL level IRGen preparation passes.
  runIRGenPreparePasses(*SILMod, IGM);

  (void)layoutStringsEnabled(IGM, /*diagnose*/ true);

  {
    FrontendStatsTracer tracer(Ctx.Stats, "IRGen",
                               /*IsIncrementalBuildEvent=*/true);

    // Emit the module contents.
    irgen.emitGlobalTopLevel(desc.getLinkerDirectives());

    for (auto *file : filesToEmit) {
      if (auto *nextSF = dyn_cast<SourceFile>(file)) {
        IGM.emitSourceFile(*nextSF);
        if (auto *synthSFU = file->getSynthesizedFile()) {
          IGM.emitSynthesizedFileUnit(*synthSFU);
        }
      }
    }

    IGM.addLinkLibraries();

    // Okay, emit any definitions that we suddenly need.
    irgen.emitLazyDefinitions();

    // Register our info with the runtime if needed.
    if (Opts.UseJIT) {
      IGM.emitBuiltinReflectionMetadata();
      IGM.emitRuntimeRegistration();
    } else {
      // Emit protocol conformances into a section we can recognize at runtime.
      // In JIT mode these are manually registered above.
      IGM.emitSwiftProtocols(/*asContiguousArray*/ false);
      IGM.emitProtocolConformances(/*asContiguousArray*/ false);
      IGM.emitTypeMetadataRecords(/*asContiguousArray*/ false);
      IGM.emitAccessibleFunctions();
      IGM.emitBuiltinReflectionMetadata();
      IGM.emitReflectionMetadataVersion();
      irgen.emitEagerClassInitialization();
      irgen.emitObjCActorsNeedingSuperclassSwizzle();
      irgen.emitDynamicReplacements();
    }

    // Emit coverage mapping info. This needs to happen after we've emitted
    // any lazy definitions, as we need to know whether or not we emitted a
    // profiler increment for a given coverage map.
    irgen.emitCoverageMapping();

    // Emit symbols for eliminated dead methods.
    IGM.emitVTableStubs();

    // Verify type layout if we were asked to.
    if (!Opts.VerifyTypeLayoutNames.empty())
      IGM.emitTypeVerifier();

    std::for_each(Opts.LinkLibraries.begin(), Opts.LinkLibraries.end(),
                  [&](LinkLibrary linkLib) {
      IGM.addLinkLibrary(linkLib);
    });

    if (!IGM.finalize())
      return GeneratedModule::null();

    setModuleFlags(IGM);
  }

  // Bail out if there are any errors.
  if (Ctx.hadError()) return GeneratedModule::null();

  // Free the memory occupied by the SILModule, unless the stats
  // reporter needs it. Execute this task in parallel to embedding the bitcode.
  std::thread Thread;
  if (!Ctx.Stats)
    Thread = std::thread([&SILMod]() { SILMod.reset(nullptr); });
  // Wait for the thread to terminate.
  SWIFT_DEFER {
    if (Thread.joinable())
      Thread.join();
  };

  embedBitcode(IGM.getModule(), Opts);

  // TODO: Turn the module hash into an actual output.
  if (auto **outModuleHash = desc.outModuleHash) {
    *outModuleHash = IGM.ModuleHash;
  }
  return std::move(IGM).intoGeneratedModule();
}

namespace {
struct LLVMCodeGenThreads {

  struct Thread {
    LLVMCodeGenThreads &parent;
    unsigned threadIndex;
#ifdef __APPLE__
    pthread_t threadId;
#else
    std::thread thread;
#endif

    Thread(LLVMCodeGenThreads &parent, unsigned threadIndex)
        : parent(parent), threadIndex(threadIndex)
    {}

    /// Run llvm codegen.
    void run() {
      auto *diagMutex = parent.diagMutex;
      while (IRGenModule *IGM = parent.irgen->fetchFromQueue()) {
        LLVM_DEBUG(diagMutex->lock();
                   dbgs() << "thread " << threadIndex << ": fetched "
                          << IGM->OutputFilename << "\n";
                   diagMutex->unlock(););
        embedBitcode(IGM->getModule(), parent.irgen->Opts);
        performLLVM(parent.irgen->Opts, IGM->Context.Diags, diagMutex,
                    IGM->ModuleHash, IGM->getModule(), IGM->TargetMachine.get(),
                    IGM->Context.SourceMgr.getFileSystem(),
                    IGM->OutputFilename, IGM->Context.getOutputBackend(),
                    IGM->Context.Stats);
        if (IGM->Context.Diags.hadAnyError())
          return;
      }
      LLVM_DEBUG(diagMutex->lock();
                 dbgs() << "thread " << threadIndex << ": done\n";
                 diagMutex->unlock(););
      return;
    }
  };

  IRGenerator *irgen;
  llvm::sys::Mutex *diagMutex;
  std::vector<Thread> threads;

  LLVMCodeGenThreads(IRGenerator *irgen, llvm::sys::Mutex *diagMutex,
                     unsigned numThreads)
      : irgen(irgen), diagMutex(diagMutex) {
    threads.reserve(numThreads);
    for (unsigned idx = 0; idx < numThreads; ++idx) {
      // the 0-th thread is executed by the main thread.
      threads.push_back(Thread(*this, idx + 1));
    }
  }

  static void *runThread(void *arg) {
    auto *thread = reinterpret_cast<Thread *>(arg);
    thread->run();
    return nullptr;
  }

  void startThreads() {
#ifdef __APPLE__
    // Increase the thread stack size on macosx to 8MB (default is 512KB). This
    // matches the main thread.
    pthread_attr_t stackSizeAttribute;
    int err = pthread_attr_init(&stackSizeAttribute);
    assert(!err);
    err = pthread_attr_setstacksize(&stackSizeAttribute, 8 * 1024 * 1024);
    assert(!err);

    for (auto &thread : threads) {
      pthread_create(&thread.threadId, &stackSizeAttribute,
                     LLVMCodeGenThreads::runThread, &thread);
    }

    pthread_attr_destroy(&stackSizeAttribute);
#else
    for (auto &thread : threads) {
      thread.thread = std::thread(runThread, &thread);
    }
#endif

  }

  void runMainThread() {
    Thread mainThread(*this, 0);
    mainThread.run();
  }

  void join() {
#ifdef __APPLE__
    for (auto &thread : threads)
      pthread_join(thread.threadId, 0);
#else
    for (auto &thread: threads) {
      thread.thread.join();
    }
#endif
  }
};
}

/// Generates LLVM IR, runs the LLVM passes and produces the output files.
/// All this is done in multiple threads.
static void performParallelIRGeneration(IRGenDescriptor desc) {
  const auto &Opts = desc.Opts;
  auto outputFilenames = desc.parallelOutputFilenames;
  auto SILMod = std::unique_ptr<SILModule>(desc.SILMod);
  auto *M = desc.getParentModule();
  SWIFT_DEFER {
    auto *Stats = M->getASTContext().Stats;
    if (SILMod && Stats)
      Stats->retainUntilFlushed(std::move(SILMod));
  };

  IRGenerator irgen(Opts, *SILMod, desc.CAS);

  // Enter a cleanup to delete all the IGMs and their associated LLVMContexts
  // that have been associated with the IRGenerator.
  struct IGMDeleter {
    IRGenerator &IRGen;
    IGMDeleter(IRGenerator &irgen) : IRGen(irgen) {}
    ~IGMDeleter() {
      for (auto it = IRGen.begin(); it != IRGen.end(); ++it) {
        IRGenModule *IGM = it->second;
        delete IGM;
      }
    }
  } _igmDeleter(irgen);

  auto OutputIter = outputFilenames.begin();
  bool IGMcreated = false;

  auto &Ctx = M->getASTContext();
  std::string cacheKeyForJob;
  if (desc.cacheKeyForJob) {
    auto moduleKey =
        createCompileJobCacheKeyForOutput(*desc.CAS, *desc.cacheKeyForJob, 0);
    if (!moduleKey) {
      Ctx.Diags.diagnose(SourceLoc(), diag::error_cas,
                         "IRGenModule compute cache key",
                         toString(moduleKey.takeError()));
      return;
    }
    cacheKeyForJob = desc.CAS->getID(*moduleKey).toString();
  }

  // Create an IRGenModule for each source file.
  bool DidRunSILCodeGenPreparePasses = false;
  unsigned idx = 0;
  for (auto *File : M->getFiles()) {
    auto nextSF = dyn_cast<SourceFile>(File);
    if (!nextSF)
      continue;
    
    // There must be an output filename for each source file.
    // We ignore additional output filenames.
    if (OutputIter == outputFilenames.end()) {
      Ctx.Diags.diagnose(SourceLoc(), diag::too_few_output_filenames);
      return;
    }

    auto targetMachine = irgen.createTargetMachine();
    if (!targetMachine) continue;

    // Create the IR emitter.
    auto outputName = *OutputIter++;
    if (desc.casBackend) {
      targetMachine->Options.MCOptions.ResultCallBack =
          [=](const llvm::cas::CASID &id) -> llvm::Error {
        if (auto Err = desc.casBackend->storeMCCASObjectID(outputName, id))
          return Err;

        return llvm::Error::success();
      };
    }

    IRGenModule *IGM = new IRGenModule(
        irgen, std::move(targetMachine), nextSF, desc.ModuleName, outputName,
        nextSF->getFilename(), nextSF->getPrivateDiscriminator().str(),
        cacheKeyForJob);

    initLLVMModule(*IGM, *SILMod, idx++);
    if (!DidRunSILCodeGenPreparePasses) {
      // Run SIL level IRGen preparation passes on the module the first time
      // around.
      runIRGenPreparePasses(*SILMod, *IGM);
      DidRunSILCodeGenPreparePasses = true;
    }

    (void)layoutStringsEnabled(*IGM, /*diagnose*/ true);

    IGM->addLinkLibraries();
    IGMcreated = true;
  }

  if (!IGMcreated) {
    // TODO: Check this already at argument parsing.
    Ctx.Diags.diagnose(SourceLoc(), diag::no_input_files_for_mt);
    return;
  }

  {
    FrontendStatsTracer tracer(Ctx.Stats, "IRGen",
                               /*IsIncrementalBuildEvent=*/true);

    // Emit the module contents.
    irgen.emitGlobalTopLevel(desc.getLinkerDirectives());

    for (auto *File : M->getFiles()) {
      if (auto *SF = dyn_cast<SourceFile>(File)) {
        {
          CurrentIGMPtr IGM = irgen.getGenModule(SF);
          IGM->emitSourceFile(*SF);
        }

        if (auto *synthSFU = File->getSynthesizedFile()) {
          CurrentIGMPtr IGM = irgen.getGenModule(synthSFU);
          IGM->emitSynthesizedFileUnit(*synthSFU);
        }
      }
    }

    // Okay, emit any definitions that we suddenly need.
    irgen.emitLazyDefinitions();

    irgen.emitSwiftProtocols();

    irgen.emitDynamicReplacements();

    irgen.emitProtocolConformances();

    irgen.emitTypeMetadataRecords();

    irgen.emitAccessibleFunctions();

    irgen.emitReflectionMetadataVersion();

    irgen.emitEagerClassInitialization();
    irgen.emitObjCActorsNeedingSuperclassSwizzle();

    // Emit reflection metadata for builtin and imported types.
    irgen.emitBuiltinReflectionMetadata();

    // Emit coverage mapping info. This needs to happen after we've emitted
    // any lazy definitions, as we need to know whether or not we emitted a
    // profiler increment for a given coverage map.
    irgen.emitCoverageMapping();

    IRGenModule *PrimaryGM = irgen.getPrimaryIGM();

    // Emit symbols for eliminated dead methods.
    PrimaryGM->emitVTableStubs();

    // Verify type layout if we were asked to.
    if (!Opts.VerifyTypeLayoutNames.empty())
      PrimaryGM->emitTypeVerifier();
    
    std::for_each(Opts.LinkLibraries.begin(), Opts.LinkLibraries.end(),
                  [&](LinkLibrary linkLib) {
                    PrimaryGM->addLinkLibrary(linkLib);
                  });

    llvm::DenseSet<StringRef> referencedGlobals;

    for (auto it = irgen.begin(); it != irgen.end(); ++it) {
      IRGenModule *IGM = it->second;
      llvm::Module *M = IGM->getModule();
      auto collectReference = [&](llvm::GlobalValue &G) {
        if (G.isDeclaration()
            && (G.getLinkage() == GlobalValue::WeakODRLinkage ||
                G.getLinkage() == GlobalValue::LinkOnceODRLinkage ||
                G.getLinkage() == GlobalValue::ExternalLinkage)) {
          referencedGlobals.insert(G.getName());
          G.setLinkage(GlobalValue::ExternalLinkage);
        }
      };
      for (llvm::GlobalVariable &G : M->globals()) {
        collectReference(G);
      }
      for (llvm::Function &F : M->getFunctionList()) {
        collectReference(F);
      }
      for (llvm::GlobalAlias &A : M->aliases()) {
        collectReference(A);
      }
    }

    for (auto it = irgen.begin(); it != irgen.end(); ++it) {
      IRGenModule *IGM = it->second;
      llvm::Module *M = IGM->getModule();

      // Update the linkage of shared functions/globals.
      // If a shared function/global is referenced from another file it must have
      // weak instead of linkonce linkage. Otherwise LLVM would remove the
      // definition (if it's not referenced in the same file).
      auto updateLinkage = [&](llvm::GlobalValue &G) {
        if (!G.isDeclaration()
            && (G.getLinkage() == GlobalValue::WeakODRLinkage ||
                G.getLinkage() == GlobalValue::LinkOnceODRLinkage)
            && referencedGlobals.count(G.getName()) != 0) {
          G.setLinkage(GlobalValue::WeakODRLinkage);
        }
      };
      for (llvm::GlobalVariable &G : M->globals()) {
        updateLinkage(G);
      }
      for (llvm::Function &F : M->getFunctionList()) {
        updateLinkage(F);
      }
      for (llvm::GlobalAlias &A : M->aliases()) {
        updateLinkage(A);
      }

      if (!IGM->finalize())
        return;

      setModuleFlags(*IGM);
    }
  }

  // Write IR outputs if requested
  // In WMO mode, IR generation creates separate modules per source file
  auto irOutputFilenames = desc.parallelIROutputFilenames;

  if (!irOutputFilenames.empty()) {
    auto IRIter = irOutputFilenames.begin();

    for (auto *File : M->getFiles()) {
      auto nextSF = dyn_cast<SourceFile>(File);
      if (!nextSF)
        continue;

      // Write IR output for this source file through the output backend, so
      // it is captured like the other outputs (for example by compilation
      // caching).
      if (IRIter != irOutputFilenames.end()) {
        auto irOutputPath = *IRIter++;
        if (!irOutputPath.empty()) {
          CurrentIGMPtr IGM = irgen.getGenModule(nextSF);
          withOutputPath(Ctx.Diags, Ctx.getOutputBackend(), irOutputPath,
                         [&](raw_ostream &out) -> bool {
                           IGM->getModule()->print(out, nullptr);
                           return false;
                         });
        }
      }
    }
  }

  // Bail out if there are any errors.
  if (Ctx.hadError()) return;

  FrontendStatsTracer tracer(Ctx.Stats, "LLVM pipeline");

  llvm::sys::Mutex DiagMutex;

  // Start all the threads and do the LLVM compilation.

  LLVMCodeGenThreads codeGenThreads(&irgen, &DiagMutex, Opts.NumThreads - 1);
  codeGenThreads.startThreads();

  // Free the memory occupied by the SILModule, unless the stats reporter
  // needs it. Execute this task in parallel to the LLVM compilation.
  std::thread releaseModuleThread;
  if (!Ctx.Stats)
    releaseModuleThread = std::thread([&SILMod]() { SILMod.reset(nullptr); });

  codeGenThreads.runMainThread();

  // Wait for all threads.
  if (releaseModuleThread.joinable())
    releaseModuleThread.join();
  codeGenThreads.join();
}

GeneratedModule swift::performIRGeneration(
    swift::ModuleDecl *M, const IRGenOptions &Opts,
    const TBDGenOptions &TBDOpts, std::unique_ptr<SILModule> SILMod,
    StringRef ModuleName, const PrimarySpecificPaths &PSPs,
    std::shared_ptr<llvm::cas::ObjectStore> CAS,
    ArrayRef<std::string> parallelOutputFilenames,
    ArrayRef<std::string> parallelIROutputFilenames,
    llvm::GlobalVariable **outModuleHash,
    cas::SwiftCASOutputBackend *casBackend,
    std::optional<llvm::cas::ObjectRef> cacheKeyForJob) {
  // Get a pointer to the SILModule to avoid a potential use-after-move.
  const auto *SILModPtr = SILMod.get();
  const auto &SILOpts = SILModPtr->getOptions();
  auto desc = IRGenDescriptor::forWholeModule(
      M, Opts, TBDOpts, SILOpts, SILModPtr->Types, std::move(SILMod),
      ModuleName, PSPs, std::move(CAS), /*symsToEmit*/ std::nullopt,
      parallelOutputFilenames, parallelIROutputFilenames, outModuleHash,
      casBackend, cacheKeyForJob);

  if (Opts.shouldPerformIRGenerationInParallel() &&
      !parallelOutputFilenames.empty() &&
      !Opts.UseSingleModuleLLVMEmission) {
    ::performParallelIRGeneration(desc);
    // TODO: Parallel LLVM compilation cannot be used if a (single) module is
    // needed as return value.
    return GeneratedModule::null();
  }
  return evaluateOrFatal(M->getASTContext().evaluator, IRGenRequest{desc});
}

GeneratedModule swift::performIRGeneration(
    FileUnit *file, const IRGenOptions &Opts, const TBDGenOptions &TBDOpts,
    std::unique_ptr<SILModule> SILMod, StringRef ModuleName,
    const PrimarySpecificPaths &PSPs,
    std::shared_ptr<llvm::cas::ObjectStore> CAS, StringRef PrivateDiscriminator,
    llvm::GlobalVariable **outModuleHash,
    cas::SwiftCASOutputBackend *casBackend,
    std::optional<llvm::cas::ObjectRef> cacheKeyForJob) {
  // Get a pointer to the SILModule to avoid a potential use-after-move.
  const auto *SILModPtr = SILMod.get();
  const auto &SILOpts = SILModPtr->getOptions();
  auto desc = IRGenDescriptor::forFile(
      file, Opts, TBDOpts, SILOpts, SILModPtr->Types, std::move(SILMod),
      ModuleName, PSPs, std::move(CAS), PrivateDiscriminator,
      /*symsToEmit*/ std::nullopt, outModuleHash, casBackend, cacheKeyForJob);
  return evaluateOrFatal(file->getASTContext().evaluator, IRGenRequest{desc});
}

void swift::createSwiftModuleObjectFile(SILModule &SILMod, StringRef Buffer,
                                        StringRef OutputPath) {
  auto &Ctx = SILMod.getASTContext();
  assert(!Ctx.hadError());

  IRGenOptions Opts;
  // This tool doesn't pass  the necessary runtime library path to
  // TypeConverter, because this feature isn't needed.
  Opts.DisableLegacyTypeInfo = true;

  Opts.OutputKind = IRGenOutputKind::ObjectFile;
  IRGenerator irgen(Opts, SILMod);

  auto targetMachine = irgen.createTargetMachine();
  if (!targetMachine) return;

  IRGenModule IGM(irgen, std::move(targetMachine), nullptr,
                  OutputPath, OutputPath, "", "", "");
  initLLVMModule(IGM, SILMod);
  auto *Ty = llvm::ArrayType::get(IGM.Int8Ty, Buffer.size());
  auto *Data =
      llvm::ConstantDataArray::getString(IGM.getLLVMContext(),
                                         Buffer, /*AddNull=*/false);
  auto &M = *IGM.getModule();
  // Use PrivateLinkage here. The ".swift_ast" section is specially recognized
  // by LLVM’s object emission and classified as a "metadata" section. On
  // WebAssembly, metadata symbols must not appear in the object file symbol
  // table, so using PrivateLinkage avoids exposing the symbol.
  auto *ASTSym = new llvm::GlobalVariable(M, Ty, /*constant*/ true,
                                          llvm::GlobalValue::PrivateLinkage,
                                          Data, "__Swift_AST");

  std::string Section;
  switch (IGM.TargetInfo.OutputObjectFormat) {
  case llvm::Triple::DXContainer:
  case llvm::Triple::GOFF:
  case llvm::Triple::SPIRV:
  case llvm::Triple::UnknownObjectFormat:
    llvm_unreachable("unknown object format");
  case llvm::Triple::XCOFF:
  case llvm::Triple::COFF: {
    SwiftObjectFileFormatCOFF COFF;
    Section = COFF.getSectionName(ReflectionSectionKind::swiftast);
    break;
  }
  case llvm::Triple::ELF:
  case llvm::Triple::Wasm: {
    SwiftObjectFileFormatELF ELF;
    Section = ELF.getSectionName(ReflectionSectionKind::swiftast);
    break;
  }
  case llvm::Triple::MachO: {
    SwiftObjectFileFormatMachO MachO;
    Section = std::string(*MachO.getSegmentName()) + "," +
              MachO.getSectionName(ReflectionSectionKind::swiftast).str();
    break;
  }
  }
  IGM.addUsedGlobal(ASTSym);
  ASTSym->setSection(Section);
  ASTSym->setAlignment(llvm::MaybeAlign(serialization::SWIFTMODULE_ALIGNMENT));
  IGM.finalize();
  ::performLLVM(Opts, Ctx.Diags, nullptr, nullptr, IGM.getModule(),
                IGM.TargetMachine.get(), Ctx.SourceMgr.getFileSystem(),
                OutputPath, Ctx.getOutputBackend(), Ctx.Stats);
}

bool swift::performLLVM(const IRGenOptions &Opts, ASTContext &Ctx,
                        llvm::Module *Module, StringRef OutputFilename) {
  // Build TargetMachine.
  auto TargetMachine = createTargetMachine(Opts, Ctx, /*CAS=*/nullptr);
  if (!TargetMachine)
    return true;

  auto *Clang = static_cast<ClangImporter *>(Ctx.getClangModuleLoader());
  // Use clang's datalayout.
  Module->setDataLayout(Clang->getTargetInfo().getDataLayoutString());

  embedBitcode(Module, Opts);
  if (::performLLVM(Opts, Ctx.Diags, nullptr, nullptr, Module,
                    TargetMachine.get(), Ctx.SourceMgr.getFileSystem(),
                    OutputFilename, Ctx.getOutputBackend(), Ctx.Stats))
    return true;
  return false;
}

GeneratedModule OptimizedIRRequest::evaluate(Evaluator &evaluator,
                                             IRGenDescriptor desc) const {
  auto *parentMod = desc.getParentModule();
  auto &ctx = parentMod->getASTContext();

  // Resolve imports for all the source files.
  for (auto *file : parentMod->getFiles()) {
    if (auto *SF = dyn_cast<SourceFile>(file))
      performImportResolution(*SF);
  }

  bindExtensions(*parentMod);

  if (ctx.hadError())
    return GeneratedModule::null();

  auto irMod = evaluateOrFatal(ctx.evaluator, IRGenRequest{desc});
  if (!irMod)
    return irMod;

  performLLVMOptimizations(desc.Opts, ctx.Diags, nullptr, irMod.getModule(),
                           irMod.getTargetMachine(),
                           ctx.SourceMgr.getFileSystem(), desc.out);
  return irMod;
}

StringRef SymbolObjectCodeRequest::evaluate(Evaluator &evaluator,
                                            IRGenDescriptor desc) const {
  return "";
#if 0
  auto &ctx = desc.getParentModule()->getASTContext();
  auto mod = cantFail(evaluator(OptimizedIRRequest{desc}));
  auto *targetMachine = mod.getTargetMachine();

  // Add the passes to emit the LLVM module as object code.
  // TODO: Use compileAndWriteLLVM.
  legacy::PassManager emitPasses;
  emitPasses.add(createTargetTransformInfoWrapperPass(
      targetMachine->getTargetIRAnalysis()));

  SmallString<0> output;
  raw_svector_ostream os(output);
  targetMachine->addPassesToEmitFile(emitPasses, os, nullptr, CGFT_ObjectFile);
  emitPasses.run(*mod.getModule());
  os << '\0';
  return ctx.AllocateCopy(output.str());
#endif
}
