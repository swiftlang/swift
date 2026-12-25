//===--- PassManager.h  - Swift Pass Manager --------------------*- C++ -*-===//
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

#include "swift/SIL/Notifications.h"
#include "swift/SIL/InstructionUtils.h"
#include "swift/SIL/BasicBlockBits.h"
#include "swift/SIL/NodeBits.h"
#include "swift/SIL/OperandBits.h"
#include "swift/SILOptimizer/Analysis/Analysis.h"
#include "swift/SILOptimizer/PassManager/PassPipeline.h"
#include "swift/SILOptimizer/PassManager/Passes.h"
#include "llvm/ADT/DenseMap.h"
#include "llvm/ADT/SetVector.h"
#include "llvm/ADT/SmallVector.h"
#include "llvm/Support/Casting.h"
#include "llvm/Support/Chrono.h"
#include "llvm/Support/ErrorHandling.h"
#include <array>
#include <vector>
#include <bitset>

#ifndef SWIFT_SILOPTIMIZER_PASSMANAGER_PASSMANAGER_H
#define SWIFT_SILOPTIMIZER_PASSMANAGER_PASSMANAGER_H

namespace swift {

class SILFunction;
class SILFunctionTransform;
class SILModule;
class SILModuleTransform;
class SILOptions;
class SILTransform;
class SILPassManager;
class SILCombiner;

namespace irgen {
class IRGenModule;
class IRGenerator;
}

/// The main entrypoint for executing a pipeline pass on a SIL module.
void executePassPipelinePlan(SILModule *SM, const SILPassPipelinePlan &plan,
                             bool isMandatory = false,
                             irgen::IRGenModule *IRMod = nullptr);

/// Utility class to invoke Swift passes.
class SwiftPassInvocation : public SILContext {
  /// Backlink to the pass manager.
  SILPassManager *passManager;

  /// The current transform.
  SILTransform *transform = nullptr;

  /// Non-null if this is an instruction simplification, invoked from SILCombine.
  SILCombiner *silCombiner = nullptr;

  SwiftPassInvocation *nestedSwiftPassInvocation = nullptr;

  bool needFixStackNesting = false;

  void verifyEverythingIsCleared();

  void endPass();

public:
  SwiftPassInvocation(SILPassManager *passManager, SILTransform *transform,
                      SILFunction *function) :
    SILContext(function), passManager(passManager), transform(transform) {}

  SwiftPassInvocation(SILPassManager *passManager);

  virtual ~SwiftPassInvocation();

  /// Gets the innermost active pass-invocation.
  /// Pass-invocations can be nested if a module pass creates an inner context
  /// for a specific function to modify.
  SwiftPassInvocation *getCurrent() {
    return nestedSwiftPassInvocation ? nestedSwiftPassInvocation->getCurrent() : this;
  }

  SILPassManager *getPassManager() const { return passManager; }
  
  SILTransform *getTransform() const { return transform; }

  SILFunction *getFunction() const { return function; }

  irgen::IRGenModule *getIRGenModule();

  void injectSILCombiner(SILCombiner *combiner) {
    silCombiner = combiner;
  }

  /// The top-level API to erase an instruction, called from the Swift pass.
  void eraseInstruction(SILInstruction *inst, bool salvageDebugInfo) override;

  SILFunction *createEmptyFunction(StringRef name, ArrayRef<SILParameterInfo> params,
                                  bool hasSelfParam, SILFunction *fromFn) override;

  void moveFunctionBody(SILFunction *sourceFn, SILFunction *destFn) override;

  SILFunction *lookupStdlibFunction(StringRef name) override;

  /// Called by the pass manager before a multi-function pass (a module or
  /// closure group pass) starts running.
  void startMultiFunctionPassRun(SILTransform *transform);

  /// Called by the pass manager before the pass starts running.
  void startFunctionPassRun(SILFunctionTransform *transform);

  /// Called by the SILCombiner before the instruction pass starts running.
  void startInstructionPassRun(SILInstruction *inst);

  /// Called by the pass manager when a multi-function pass has finished.
  void finishedMultiFunctionPassRun();

  /// Called by the pass manager when the pass has finished.
  void finishedFunctionPassRun();

  /// Called by the SILCombiner when the instruction pass has finished.
  void finishedInstructionPassRun();

  /// Updates all analysis.
  /// This is useful if a pass needs an updated analysis after invalidating the SIL of a function.
  void updateAnalysis();

  SILFunction *beginVerifyFunction(SILFunction *function);
  void endVerifyFunction(SILFunction *prevFunction);

  void setNeedFixStackNesting(bool newValue) { needFixStackNesting = newValue; }
  bool getNeedFixStackNesting() const { return needFixStackNesting; }

  SwiftPassInvocation *initializeNestedSwiftPassInvocation(SILFunction *newFunction) {
    ASSERT(!nestedSwiftPassInvocation && "Nested Swift pass invocation already initialized");
    nestedSwiftPassInvocation = new SwiftPassInvocation(passManager, transform, newFunction);
    return nestedSwiftPassInvocation;
  }

  void deinitializeNestedSwiftPassInvocation() {
    ASSERT(nestedSwiftPassInvocation && "Nested Swift pass invocation not initialized");
    nestedSwiftPassInvocation->finishedFunctionPassRun();
    delete nestedSwiftPassInvocation;
    nestedSwiftPassInvocation = nullptr;
  }
};

/// The SIL pass manager.
class SILPassManager {
  friend class ExecuteSILPipelineRequest;

  /// The module that the pass manager will transform.
  SILModule *Mod;

  /// An optional IRGenModule associated with this PassManager.
  irgen::IRGenModule *IRMod;
  irgen::IRGenerator *irgen;

  /// The list of transformations to run.
  llvm::SmallVector<SILTransform *, 16> Transformations;

  /// All registered analysis, indexed by their SILAnalysis::Kind.
  std::array<SILAnalysis *, (size_t)SILAnalysis::Kind::numKinds> Analyses;

  /// An entry in the FunctionWorkList.
  struct WorklistEntry {
    WorklistEntry(SILFunction *F) : F(F) { }

    SILFunction *F;

    /// The current position in the transform-list.
    unsigned PipelineIdx = 0;

    /// How many times the pipeline was restarted for the function.
    unsigned NumRestarts = 0;
  };

  /// The worklist of functions to be processed by function passes.
  std::vector<WorklistEntry> FunctionWorklist;

  // Name of the current optimization stage for diagnostics.
  std::string StageName;

  /// The number of passes run so far.
  unsigned NumPassesRun = 0;
  unsigned numSubpassesRun = 0;

  unsigned maxNumPassesToRun = UINT_MAX;
  unsigned maxNumSubpassesToRun = UINT_MAX;
  unsigned breakBeforePassCount = UINT_MAX;

  /// For invoking Swift passes.
  SwiftPassInvocation swiftPassInvocation;

  /// A mask which has one bit for each pass. A one for a pass-bit means that
  /// the pass doesn't need to run, because nothing has changed since the
  /// previous run of that pass.
  typedef std::bitset<(size_t)PassKind::numPasses> CompletedPasses;
  
  /// A completed-passes mask for each function.
  llvm::DenseMap<SILFunction *, CompletedPasses> CompletedPassesMap;

  /// Stores for each function the number of levels of specializations it is
  /// derived from an original function. E.g. if a function is a signature
  /// optimized specialization of a generic specialization, it has level 2.
  /// This is used to avoid an infinite amount of functions pushed on the
  /// worklist (e.g. caused by a bug in a specializing optimization).
  llvm::DenseMap<SILFunction *, int> DerivationLevels;

  /// Set to true when a pass invalidates an analysis.
  bool CurrentPassHasInvalidated = false;

  bool currentPassDependsOnCalleeBodies = false;

  /// True if we need to stop running passes and restart again on the
  /// same function.
  bool RestartPipeline = false;

  /// If true, passes are also run for functions which have
  /// OptimizationMode::NoOptimization.
  bool isMandatory = false;

  /// The notification handler for this specific SILPassManager.
  ///
  /// This is not owned by the pass manager, it is owned by the SILModule which
  /// is guaranteed to outlive any pass manager associated with it. We keep this
  /// bare pointer to ensure that we can deregister the notification after this
  /// pass manager is destroyed.
  DeserializationNotificationHandler *deserializationNotificationHandler;

  /// Whether to record deserialized functions.
  bool isRecordingDeserializedFunctions = false;

  /// Functions whose bodies were deserialized during the running pass.
  llvm::SmallSetVector<SILFunction *, 8> deserializedFunctions;

  std::chrono::nanoseconds totalPassRuntime = std::chrono::nanoseconds(0);

  /// State of the running closure group block; null outside one.
  struct ClosureGroupBlock;
  ClosureGroupBlock *closureGroupBlock = nullptr;

public:
  /// C'tor. It creates and registers all analysis passes, which are defined
  /// in Analysis.def.
  SILPassManager(SILModule *M, bool isMandatory, irgen::IRGenModule *IRMod);

  const SILOptions &getOptions() const;

  /// Returns the registered analysis of type T.
  template<typename T>
  T *getAnalysis() {
    return static_cast<T *>(Analyses[(size_t)swift::getAnalysisKind<T>()]);
  }

  /// Returns the function analysis info of type T for function \p f.
  template<typename T>
  T *getAnalysis(SILFunction *f) {
    SILAnalysis *A = Analyses[(size_t)swift::getAnalysisKind<T>()];
    return static_cast<FunctionAnalysisBase<T> *>(A)->get(f);
  }

  /// \returns the module that the pass manager owns.
  SILModule *getModule() { return Mod; }

  /// \returns the associated IGenModule or null if this is not an IRGen
  /// pass manager.
  irgen::IRGenModule *getIRGenModule();

  SwiftPassInvocation *getSwiftPassInvocation() {
    return &swiftPassInvocation;
  }

  /// Restart the function pass pipeline on the same function
  /// that is currently being processed.
  void restartWithCurrentFunction(SILTransform *T);
  void clearRestartPipeline() { RestartPipeline = false; }
  bool shouldRestartPipeline() { return RestartPipeline; }

  /// Iterate over all analysis and invalidate them.
  void invalidateAllAnalysis() {
    // Invalidate the analysis (unless they are locked)
    for (auto AP : Analyses)
      if (!AP->isLocked())
        AP->invalidate();

    CurrentPassHasInvalidated = true;

    // Assume that all functions have changed. Clear all masks of all functions.
    CompletedPassesMap.clear();
  }

  /// Notify the pass manager of a newly create function for tracing.
  void notifyOfNewFunction(SILFunction *F, SILTransform *T);

  /// Add the function \p F to the function pass worklist.
  /// If not null, the function \p DerivedFrom is the function from which \p F
  /// is derived. This is used to avoid an infinite amount of functions pushed
  /// on the worklist (e.g. caused by a bug in a specializing optimization).
  void addFunctionToWorklist(SILFunction *F, SILFunction *DerivedFrom);

  /// Iterate over all analysis and notify them of the function.
  ///
  /// This function does not necessarily have to be newly created function. It
  /// is the job of the analysis to make sure no extra work is done if the
  /// particular analysis has been done on the function.
  void notifyAnalysisOfFunction(SILFunction *F) {
    for (auto AP : Analyses) {
      AP->notifyAddedOrModifiedFunction(F);
    }
  }

  /// Called when the body of \p F was deserialized.
  void notifyDeserializedFunctionBody(SILFunction *F) {
    if (isRecordingDeserializedFunctions)
      deserializedFunctions.insert(F);
  }

  /// Removes and returns a function whose body was deserialized during the
  /// running pass, or NULL if there is none. The pass must opt in.
  SILFunction *popDeserializedFunction() {
    ASSERT(isRecordingDeserializedFunctions &&
           "pass doesn't record deserialized functions");
    while (!deserializedFunctions.empty()) {
      SILFunction *F = deserializedFunctions.pop_back_val();
      if (!F->isZombie())
        return F;
    }
    return nullptr;
  }

  /// Broadcast the invalidation of the function to all analysis.
  void invalidateAnalysis(SILFunction *F,
                          SILAnalysis::InvalidationKind K) {
    if (closureGroupBlock)
      ASSERT(isInCurrentClosureGroup(F) &&
             "closure group transform changed a function outside its group");

    // Invalidate the analysis (unless they are locked)
    for (auto AP : Analyses)
      if (!AP->isLocked())
        AP->invalidate(F, K);
    
    CurrentPassHasInvalidated = true;
    // Any change let all passes run again.
    CompletedPassesMap[F].reset();
  }

  /// Iterate over all analysis and notify them of a change in witness-
  /// or vtables.
  void invalidateFunctionTables() {
    // Invalidate the analysis (unless they are locked)
    for (auto AP : Analyses)
      if (!AP->isLocked())
        AP->invalidateFunctionTables();

    CurrentPassHasInvalidated = true;

    // Assume that all functions have changed. Clear all masks of all functions.
    CompletedPassesMap.clear();
  }

  /// The running closure group transform's group: its definitions when the
  /// transform started, in schedule order, then functions that joined it.
  llvm::ArrayRef<SILFunction *> getCurrentClosureGroup() const;

  /// True while a closure group transform runs.
  bool isRunningClosureGroupTransform() const;

  /// True if no closure group transform is running, or \p F is in its group.
  /// So \p F may be read or changed when this returns true.
  bool isInCurrentClosureGroup(SILFunction *F) const;

  /// Iterate over all analysis and notify them of a deleted function.
  void notifyWillDeleteFunction(SILFunction *F) {
    if (closureGroupBlock)
      noteClosureGroupFunctionDeleted(F);
    // Invalidate the analysis (unless they are locked)
    for (auto AP : Analyses)
      if (!AP->isLocked())
        AP->notifyWillDeleteFunction(F);

    CurrentPassHasInvalidated = true;
    // Any change let all passes run again.
    CompletedPassesMap[F].reset();
  }

  void setDependingOnCalleeBodies() {
    currentPassDependsOnCalleeBodies = true;
  }

  /// Reset the state of the pass manager and remove all transformation
  /// owned by the pass manager. Analysis passes will be kept.
  void resetAndRemoveTransformations();

  /// Set the name of the current optimization stage.
  ///
  /// This is useful for debugging.
  void setStageName(llvm::StringRef NextStage = "");

  /// Get the name of the current optimization stage.
  ///
  /// This is useful for debugging.
  StringRef getStageName() const;

  /// D'tor.
  ~SILPassManager();

  /// Verify all analyses.
  void verifyAnalyses() const;

  /// Precompute all analyses.
  void forcePrecomputeAnalyses(SILFunction *F) {
    for (auto *A : Analyses) {
      A->forcePrecompute(F);
    }
  }

  /// Verify all analyses, limiting the verification to just this one function
  /// if possible.
  ///
  /// Discussion: We leave it up to the analyses to decide how to implement
  /// this. If no override is provided the SILAnalysis should just call the
  /// normal verify method.
  void verifyAnalyses(SILFunction *F) const;

  void executePassPipelinePlan(const SILPassPipelinePlan &Plan);

  using Transformee = llvm::PointerUnion<SILValue, SILInstruction *>;
  bool continueWithNextSubpassRun(std::optional<Transformee> forTransformee,
                                  SILFunction *function, SILTransform *trans);

  static bool isPassDisabled(StringRef passName);
  static bool isInstructionPassDisabled(StringRef instName);
  static bool isAnyPassDisabled();
  static bool disablePassesForFunction(SILFunction *function);

  /// Returns the pass number of the currently running pass, or -1 if no pass
  /// is running.
  ///
  /// This is intended to be called from a crash handler. The returned number
  /// can be passed to `-sil-print-before=<n>` to print the SIL before the
  /// crashing pass.
  static int getRunningPassNumber();

  /// Returns true if the currently running pass (see `getRunningPassNumber`)
  /// is a module pass.
  static bool isRunningModulePass();

  /// Runs the verification which is implemented in the SwiftCompilerSources
  /// (Verification.swift). This includes ownership verification, i.e. checking
  /// that all values with ownership have a linear lifetime.
  ///
  /// In contrast to the SILVerifier (SILFunction::verify), this verification
  /// also runs in compilers built without assertions.
  void runMandatoryVerification(SILFunction *f);

  /// Runs runMandatoryVerification on all functions of the module.
  void runMandatoryModuleVerification();

  /// Runs the SILVerifier (SILFunction::verify) and runMandatoryVerification.
  void runVerification(SILFunction *f);

  /// Runs the SILVerifier on the module (SILModule::verify) and
  /// runMandatoryModuleVerification.
  void runModuleVerification();

  /// Returns false if the mandatory verification is disabled for \p f, e.g.
  /// with `-sil-verify-none` or `-disable-swift-verification`.
  static bool isMandatoryVerificationEnabled(SILFunction *f);

private:
  void parsePassesToRunCount(StringRef countsStr);
  void parseBreakBeforePassCount(StringRef countsStr);

  bool doPrintBefore(SILTransform *T, SILFunction *F);

  bool doPrintAfter(SILTransform *T, SILFunction *F, bool PassChangedSIL);

  void execute();

  /// Add a pass of a specific kind.
  void addPass(PassKind Kind);

  /// Add a pass with a given name.
  void addPassForName(StringRef Name);

  /// Run the \p TransIdx'th SIL module transform over all the functions in
  /// the module.
  void runModulePass(unsigned TransIdx);

  /// Verifies the module, its analyses, and its Swift-side invariants.
  void verifyModule();

  /// Verifies \p F, then all analyses if \p allAnalyses or else \p F's, then
  /// \p F's Swift-side invariants.
  void verifyFunction(SILFunction *F, bool allAnalyses);

  /// Prints the -sil-print-pass-time line for \p T, naming \p F if not null.
  void printPassTime(SILTransform *T, std::chrono::nanoseconds duration,
                     SILFunction *F);

  /// If the running pass changed SIL, prints the -sil-print-pass-md5 line for
  /// pass \p TransIdx: the MD5 of the SIL \p print writes, labeled with \p F.
  void printPassMD5(unsigned TransIdx, SILFunction *F,
                    llvm::function_ref<void(llvm::raw_ostream &)> print);

  /// Handles the per-function print, break, and force-verify options before
  /// pass \p TransIdx runs on \p F.
  void beforePassOnFunction(unsigned TransIdx, SILFunction *F);

  /// Handles the per-function force-verify and print options after pass
  /// \p TransIdx ran on \p F.
  void afterPassOnFunction(unsigned TransIdx, SILFunction *F);

  /// Verifies \p Functions after transform \p T ran on them, as the verify
  /// options require.
  void verifyAfterPass(SILTransform *T,
                       llvm::ArrayRef<SILFunction *> Functions);

  /// Runs \p T, a module or closure group transform, through \p run as a
  /// multi-function pass, then flushes the instructions it deleted. Returns
  /// the run time.
  std::chrono::nanoseconds runTransformBody(SILTransform *T,
                                            llvm::function_ref<void()> run);

  /// Run the \p TransIdx'th pass on the function \p F.
  void runPassOnFunction(unsigned TransIdx, SILFunction *F);

  /// Run the passes in Transform from \p FromTransIdx to \p ToTransIdx.
  void runFunctionPasses(unsigned FromTransIdx, unsigned ToTransIdx);

  /// Run the closure group transforms from \p FromTransIdx to \p ToTransIdx as
  /// one block: all of them on one group before the next, callees first.
  void runClosureGroupPasses(unsigned FromTransIdx, unsigned ToTransIdx);

  /// Run closure group transform \p TransIdx once on the current group's
  /// definitions: the schedule's members, then functions that joined the
  /// group.
  void runClosureGroupPass(unsigned TransIdx);

  /// Asserts that \p F, deleted by the running closure group transform, is in
  /// its group, then removes \p F from the group.
  void noteClosureGroupFunctionDeleted(SILFunction *F);

  /// Helper function to check if the function pass should be run mandatorily
  /// All passes in mandatory pass pipeline and ownership model elimination are
  /// mandatory function passes.
  bool isMandatoryFunctionPass(SILFunctionTransform *);

  /// A helper function that returns (based on SIL stage and debug
  /// options) whether we should continue running passes.
  bool continueTransforming();

  /// Break before running a pass.
  bool breakBeforeRunning(StringRef fnName, SILTransform *SFT);

  /// Return true if all analyses are unlocked.
  bool analysesUnlocked();

  /// Dumps information about the pass with index \p TransIdx to llvm::dbgs().
  void dumpPassInfo(const char *Title, SILTransform *Tr, SILFunction *F,
                    int passIdx = -1, bool skipNewline = false,
                    llvm::raw_ostream &os = llvm::dbgs());

  /// Dumps information about the pass with index \p TransIdx to llvm::dbgs().
  void dumpPassInfo(const char *Title, unsigned TransIdx,
                    SILFunction *F = nullptr, bool skipNewline = false,
                    llvm::raw_ostream &os = llvm::dbgs());

  /// Displays the call graph in an external dot-viewer.
  /// This function is meant for use from the debugger.
  /// When asserts are disabled, this is a NoOp.
  void viewCallGraph();
};

inline SwiftPassInvocation::SwiftPassInvocation(SILPassManager *passManager) :
  SILContext(passManager->getModule()), passManager(passManager)  {}

} // end namespace swift

#endif
