//===--- GenConcurrency.cpp - IRGen for concurrency features --------------===//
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
//  This file implements IR generation for concurrency features (other than
//  basic async function lowering, which is more spread out).
//
//===----------------------------------------------------------------------===//

#include "GenConcurrency.h"

#include "CallEmission.h"
#include "ExtraInhabitants.h"
#include "GenCall.h"
#include "GenPointerAuth.h"
#include "GenProto.h"
#include "GenType.h"
#include "IRGenDebugInfo.h"
#include "IRGenFunction.h"
#include "IRGenModule.h"
#include "LoadableTypeInfo.h"
#include "ScalarPairTypeInfo.h"
#include "swift/AST/ASTContext.h"
#include "swift/AST/ProtocolConformanceRef.h"
#include "swift/ABI/MetadataValues.h"
#include "llvm/IR/Module.h"

using namespace swift;
using namespace irgen;

namespace {

/// A TypeInfo implementation for Builtin.Executor.
class ExecutorTypeInfo :
  public TrivialScalarPairTypeInfo<ExecutorTypeInfo, LoadableTypeInfo> {

public:
  ExecutorTypeInfo(llvm::StructType *storageType,
                   Size size, Alignment align, SpareBitVector &&spareBits)
      : TrivialScalarPairTypeInfo(storageType, size, std::move(spareBits),
                                  align, IsTriviallyDestroyable,
                                  IsCopyable, IsFixedSize, IsABIAccessible) {}

  void printForAbstractTypeLayoutInfo(
      IRGenModule &IGM, llvm::raw_ostream &OS,
      unsigned indentation) const override {
    printForAbstractTypeLayoutInfoBase(IGM, OS, indentation, this);
  }

  std::unique_ptr<SerializableHiddenTypeInfoRepresentation>
  createSerializableHiddenTypeInfoRepresentation(
      IRGenModule &) const override {
    unsupportedSerializableHiddenTypeInfoRepresentation();
  }

  static Size getFirstElementSize(IRGenModule &IGM) {
    return IGM.getPointerSize();
  }
  static StringRef getFirstElementLabel() {
    return ".identity";
  }

  TypeLayoutEntry
  *buildTypeLayoutEntry(IRGenModule &IGM,
                        SILType T,
                        bool useStructLayouts) const override {
    if (!useStructLayouts) {
      return IGM.typeLayoutCache.getOrCreateTypeInfoBasedEntry(*this, T);
    }
    return IGM.typeLayoutCache.getOrCreateScalarEntry(*this, T,
                                            ScalarKind::TriviallyDestroyable);
  }

  static Size getSecondElementOffset(IRGenModule &IGM) {
    return IGM.getPointerSize();
  }
  static Size getSecondElementSize(IRGenModule &IGM) {
    return IGM.getPointerSize();
  }
  static StringRef getSecondElementLabel() {
    return ".impl";
  }

  // The identity pointer is a heap object reference.
  bool mayHaveExtraInhabitants(IRGenModule &IGM) const override {
    return true;
  }
  PointerInfo getPointerInfo(IRGenModule &IGM) const {
    return PointerInfo::forHeapObject(IGM);
  }
  unsigned getFixedExtraInhabitantCount(IRGenModule &IGM) const override {
    return getPointerInfo(IGM).getExtraInhabitantCount(IGM);
  }
  APInt getFixedExtraInhabitantValue(IRGenModule &IGM,
                                     unsigned bits,
                                     unsigned index) const override {
    return getPointerInfo(IGM)
          .getFixedExtraInhabitantValue(IGM, bits, index, 0);
  }
  llvm::Value *getExtraInhabitantIndex(IRGenFunction &IGF, Address src,
                                       SILType T,
                                       bool isOutlined) const override {
    src = projectFirstElement(IGF, src);
    return getPointerInfo(IGF.IGM).getExtraInhabitantIndex(IGF, src);
  }
  void storeExtraInhabitant(IRGenFunction &IGF, llvm::Value *index,
                            Address dest, SILType T,
                            bool isOutlined) const override {
    // Store the extra-inhabitant value in the first (identity) word.
    auto first = projectFirstElement(IGF, dest);
    getPointerInfo(IGF.IGM).storeExtraInhabitant(IGF, index, first);

    // Zero the second word.
    auto second = projectSecondElement(IGF, dest);
    IGF.Builder.CreateStore(llvm::ConstantInt::get(IGF.IGM.ExecutorSecondTy, 0),
                            second);
  }
};

} // end anonymous namespace

const LoadableTypeInfo &IRGenModule::getExecutorTypeInfo() {
  return Types.getExecutorTypeInfo();
}

const LoadableTypeInfo &TypeConverter::getExecutorTypeInfo() {
  if (ExecutorTI) return *ExecutorTI;

  auto ty = IGM.SwiftExecutorTy;

  SpareBitVector spareBits;
  spareBits.append(IGM.getHeapObjectSpareBits());
  spareBits.appendClearBits(IGM.getPointerSize().getValueInBits());

  ExecutorTI =
    new ExecutorTypeInfo(ty, IGM.getPointerSize() * 2,
                         IGM.getPointerAlignment(),
                         std::move(spareBits));
  ExecutorTI->NextConverted = FirstType;
  FirstType = ExecutorTI;
  return *ExecutorTI;
}

void irgen::emitBuildMainActorExecutorRef(IRGenFunction &IGF,
                                          Explosion &out) {
  auto call = IGF.Builder.CreateCall(
      IGF.IGM.getTaskGetMainExecutorFunctionPointer(), {});
  call->setDoesNotThrow();
  call->setCallingConv(IGF.IGM.SwiftCC);

  IGF.emitAllExtractValues(call, IGF.IGM.SwiftExecutorTy, out);
}

void irgen::emitBuildDefaultActorExecutorRef(IRGenFunction &IGF,
                                             llvm::Value *actor,
                                             Explosion &out) {
  // The implementation word of a default actor is just a null pointer.
  llvm::Value *identity =
    IGF.Builder.CreatePtrToInt(actor, IGF.IGM.ExecutorFirstTy);
  llvm::Value *impl = llvm::ConstantInt::get(IGF.IGM.ExecutorSecondTy, 0);

  out.add(identity);
  out.add(impl);
}

void irgen::emitBuildOrdinaryTaskExecutorRef(
    IRGenFunction &IGF, llvm::Value *executor, CanType executorType,
    ProtocolConformanceRef executorConf, Explosion &out) {
  // The implementation word of an "ordinary" executor is
  // just the witness table pointer with no flags set.
  llvm::Value *identity =
      IGF.Builder.CreatePtrToInt(executor, IGF.IGM.ExecutorFirstTy);
  llvm::Value *impl = emitWitnessTableRef(IGF, executorType, executorConf);
  impl = IGF.Builder.CreatePtrToInt(impl, IGF.IGM.ExecutorSecondTy);

  out.add(identity);
  out.add(impl);
}

void irgen::emitBuildOrdinarySerialExecutorRef(IRGenFunction &IGF,
                                               llvm::Value *executor,
                                               CanType executorType,
                                               ProtocolConformanceRef executorConf,
                                               Explosion &out) {
  // The implementation word of an "ordinary" serial executor is
  // just the witness table pointer with no flags set.
  llvm::Value *identity =
    IGF.Builder.CreatePtrToInt(executor, IGF.IGM.ExecutorFirstTy);
  llvm::Value *impl =
    emitWitnessTableRef(IGF, executorType, executorConf);
  impl = IGF.Builder.CreatePtrToInt(impl, IGF.IGM.ExecutorSecondTy);

  out.add(identity);
  out.add(impl);
}

void irgen::emitBuildComplexEqualitySerialExecutorRef(IRGenFunction &IGF,
                                               llvm::Value *executor,
                                               CanType executorType,
                                               ProtocolConformanceRef executorConf,
                                               Explosion &out) {
  llvm::Value *identity =
    IGF.Builder.CreatePtrToInt(executor, IGF.IGM.ExecutorFirstTy);

  // The implementation word of an "complex equality" serial executor is
  // the witness table pointer with the ExecutorKind::ComplexEquality flag set.
  llvm::Value *impl =
    emitWitnessTableRef(IGF, executorType, executorConf);
  impl = IGF.Builder.CreatePtrToInt(impl, IGF.IGM.ExecutorSecondTy);

  // NOTE: Refer to SerialExecutorRef::ExecutorKind for the flag values.
  llvm::IntegerType *IntPtrTy = IGF.IGM.IntPtrTy;
  auto complexEqualityExecutorKindFlag =
      llvm::Constant::getIntegerValue(IntPtrTy, APInt(IntPtrTy->getBitWidth(),
                                                      0b01));
  impl = IGF.Builder.CreateOr(impl, complexEqualityExecutorKindFlag);

  out.add(identity);
  out.add(impl);
}

void irgen::emitGetCurrentExecutor(IRGenFunction &IGF, Explosion &out) {
  auto *call = IGF.Builder.CreateCall(
      IGF.IGM.getTaskGetCurrentExecutorFunctionPointer(), {});
  call->setDoesNotThrow();
  call->setCallingConv(IGF.IGM.SwiftCC);

  IGF.emitAllExtractValues(call, IGF.IGM.SwiftExecutorTy, out);
}

llvm::Value *irgen::emitBuiltinStartAsyncLet(IRGenFunction &IGF,
                                             llvm::Value *taskOptions,
                                             llvm::Value *taskFunction,
                                             llvm::Value *localContextInfo,
                                             llvm::Value *localResultBuffer,
                                             SubstitutionMap subs) {
  localContextInfo = IGF.Builder.CreateBitCast(localContextInfo,
                                               IGF.IGM.OpaquePtrTy);
  
  // Stack allocate the AsyncLet structure and begin lifetime for it.
  // This will be balanced in EndAsyncLetLifetime.
  auto ty = llvm::ArrayType::get(IGF.IGM.Int8PtrTy, NumWords_AsyncLet);
  auto address = IGF.createAlloca(ty, Alignment(Alignment_AsyncLet));
  auto alet = IGF.Builder.CreateBitCast(address.getAddress(),
                                        IGF.IGM.Int8PtrTy);
  IGF.Builder.CreateLifetimeStart(alet);

  assert(subs.getReplacementTypes().size() == 1 &&
         "startAsyncLet should have a type substitution");
  auto futureResultType = subs.getReplacementTypes()[0]->getCanonicalType();

  llvm::Value *futureResultTypeMetadata =
      llvm::ConstantPointerNull::get(IGF.IGM.Int8PtrTy);
  if (!IGF.IGM.Context.LangOpts.hasFeature(Feature::Embedded)) {
    futureResultTypeMetadata =
        IGF.emitTypeMetadataRef(futureResultType);
  }

  // The concurrency runtime for older Apple OSes has a bug in task formation
  // for `async let`s that may manifest when trying to use room in the
  // parent task's preallocated `async let` buffer for the child task's
  // initial task allocator slab. If targeting those older OSes, pad the
  // context size for async let entry points to never fit in the preallocated
  // space, so that we don't run into that bug. We leave a note on the
  // declaration so that coroutine splitting can pad out the final context
  // size after splitting.
  auto deploymentAvailability =
      AvailabilityRange::forDeploymentTarget(IGF.IGM.Context);
  if (!deploymentAvailability.isContainedIn(
                                   IGF.IGM.Context.getSwift57Availability()))
  {
    auto taskAsyncFunctionPointer
                = cast<llvm::GlobalVariable>(taskFunction->stripPointerCasts());

    if (auto taskAsyncID
          = IGF.IGM.getAsyncCoroIDMapping(taskAsyncFunctionPointer)) {
      // If the entry point function has already been emitted, retroactively
      // pad out the initial context size in the async function pointer record
      // and ID intrinsic so that it will never fit in the preallocated space.
      uint64_t origSize = cast<llvm::ConstantInt>(taskAsyncID->getArgOperand(0))
        ->getValue().getLimitedValue();
      
      uint64_t paddedSize = std::max(origSize,
                     (NumWords_AsyncLet * IGF.IGM.getPointerSize()).getValue());
      auto paddedSizeVal = llvm::ConstantInt::get(IGF.IGM.Int32Ty, paddedSize);
      taskAsyncID->setArgOperand(0, paddedSizeVal);
      
      auto origInit = taskAsyncFunctionPointer->getInitializer();
      auto newInit = llvm::ConstantStruct::get(
                                   cast<llvm::StructType>(origInit->getType()),
                                   origInit->getAggregateElement(0u),
                                   paddedSizeVal);
      taskAsyncFunctionPointer->setInitializer(newInit);
    } else {
      // If it hasn't been emitted yet, mark it to get the padding when it does
      // get emitted.
      IGF.IGM.markAsyncFunctionPointerForPadding(taskAsyncFunctionPointer);
    }
  }

  // In embedded Swift, create and pass result type info.
  taskOptions =
    maybeAddEmbeddedSwiftResultTypeInfo(IGF, taskOptions, futureResultType);
  
  // Call swift_asyncLet_begin. We no longer use swift_asyncLet_start.
  llvm::CallInst *call =
    IGF.Builder.CreateCall(IGF.IGM.getAsyncLetBeginFunctionPointer(),
                           {alet, taskOptions, futureResultTypeMetadata,
                            taskFunction, localContextInfo,
                            localResultBuffer});

  call->setDoesNotThrow();
  call->setCallingConv(IGF.IGM.SwiftCC);

  return alet;
}

llvm::Value *irgen::emitBuiltinTaskAddHandler(IRGenFunction &IGF,
                                              BuiltinValueKind kind,
                                              llvm::Value *func,
                                              llvm::Value *context) {
  auto callee = [&]() -> FunctionPointer {
    if (kind == BuiltinValueKind::TaskAddCancellationHandler) {
      return IGF.IGM.getTaskAddCancellationHandlerFunctionPointer();
    }
    if (kind == BuiltinValueKind::TaskAddCancellationHandlerWithReason) {
      return IGF.IGM.getTaskAddCancellationHandlerWithReasonFunctionPointer();
    }
    if (kind == BuiltinValueKind::TaskAddPriorityEscalationHandler) {
      return IGF.IGM.getTaskAddPriorityEscalationHandlerFunctionPointer();
    }
    llvm::report_fatal_error("Unhandled builtin");
  }();
  auto *call = IGF.Builder.CreateCall(callee, {func, context});
  call->setDoesNotThrow();
  call->setCallingConv(IGF.IGM.SwiftCC);
  return call;
}

void irgen::emitBuiltinTaskRemoveHandler(IRGenFunction &IGF,
                                         BuiltinValueKind kind,
                                         llvm::Value *record) {
  auto callee = [&]() -> FunctionPointer {
    if (kind == BuiltinValueKind::TaskRemoveCancellationHandler) {
      return IGF.IGM.getTaskRemoveCancellationHandlerFunctionPointer();
    }
    if (kind == BuiltinValueKind::TaskRemovePriorityEscalationHandler) {
      return IGF.IGM.getTaskRemovePriorityEscalationHandlerFunctionPointer();
    }
    llvm::report_fatal_error("Unhandled builtin");
  }();
  auto *call = IGF.Builder.CreateCall(callee, {record});
  call->setDoesNotThrow();
  call->setCallingConv(IGF.IGM.SwiftCC);
}

void irgen::emitBuiltinTaskLocalValuePush(IRGenFunction &IGF, llvm::Value *key,
                                          llvm::Value *value,
                                          llvm::Value *valueMetatype) {
  auto callee = IGF.IGM.getTaskLocalValuePushFunctionPointer();

  // We pass in Value at +1, but we are luckily given the value already at +1,
  // so the end lifetime is performed for us.
  auto *call = IGF.Builder.CreateCall(callee, {key, value, valueMetatype});
  call->setDoesNotThrow();
  call->setCallingConv(IGF.IGM.SwiftCC);
}

void irgen::emitBuiltinTaskLocalValuePop(IRGenFunction &IGF) {
  auto *call =
      IGF.Builder.CreateCall(IGF.IGM.getTaskLocalValuePopFunctionPointer(), {});
  call->setDoesNotThrow();
  call->setCallingConv(IGF.IGM.SwiftCC);
}

llvm::Value *irgen::emitBuiltinTaskCancellationShieldPush(IRGenFunction &IGF) {
  auto *call =
      IGF.Builder.CreateCall(IGF.IGM.getTaskCancellationShieldPushFunctionPointer(), {});
  call->setDoesNotThrow();
  call->setCallingConv(IGF.IGM.SwiftCC);
  return call;
}

void irgen::emitBuiltinTaskCancellationShieldPop(IRGenFunction &IGF) {
  auto *call =
      IGF.Builder.CreateCall(IGF.IGM.getTaskCancellationShieldPopFunctionPointer(), {});
  call->setDoesNotThrow();
  call->setCallingConv(IGF.IGM.SwiftCC);
}

llvm::Value *irgen::emitBuiltinTaskPushDeadline(IRGenFunction &IGF,
                                               llvm::Value *clockPtr,
                                               llvm::Value *instantPtr,
                                               llvm::Value *clockType,
                                               llvm::Value *instantType) {
  auto ty = llvm::ArrayType::get(IGF.IGM.Int8PtrTy, NumWords_TaskDeadline);
  auto address = IGF.createAlloca(ty, Alignment(Alignment_TaskDeadline),
                                  "task.deadline.record");
  auto record = IGF.Builder.CreateBitCast(address.getAddress(),
                                          IGF.IGM.Int8PtrTy);
  IGF.Builder.CreateLifetimeStart(record);

  // Runtime signature:
  //   void swift_task_pushDeadline(TaskDeadlineStatusRecord *record,
  //                                OpaqueValue *clock,
  //                                OpaqueValue *instant,
  //                                const Metadata *clockType,
  //                                const Metadata *instantType)
  auto *call = IGF.Builder.CreateCall(
      IGF.IGM.getTaskPushDeadlineFunctionPointer(),
      {record, clockPtr, instantPtr, clockType, instantType});
  call->setDoesNotThrow();
  call->setCallingConv(IGF.IGM.SwiftCC);

  return record;
}

void irgen::emitBuiltinTaskPopDeadline(IRGenFunction &IGF,
                                       llvm::Value *record) {
  auto *call = IGF.Builder.CreateCall(
      IGF.IGM.getTaskPopDeadlineFunctionPointer(), {record});
  call->setDoesNotThrow();
  call->setCallingConv(IGF.IGM.SwiftCC);

  IGF.Builder.CreateLifetimeEnd(record);
}

llvm::Value *irgen::emitBuiltinTaskCancellationScopePush(IRGenFunction &IGF) {
  auto *call = IGF.Builder.CreateCall(
      IGF.IGM.getTaskPushCancellationScopeFunctionPointer(), {});
  call->setDoesNotThrow();
  call->setCallingConv(IGF.IGM.SwiftCC);
  return call;
}

void irgen::emitBuiltinTaskCancellationScopePop(IRGenFunction &IGF,
                                            llvm::Value *record) {
  auto *call = IGF.Builder.CreateCall(
      IGF.IGM.getTaskPopCancellationScopeFunctionPointer(), {record});
  call->setDoesNotThrow();
  call->setCallingConv(IGF.IGM.SwiftCC);
}

void irgen::emitFinishAsyncLet(IRGenFunction &IGF,
                               llvm::Value *asyncLet,
                               llvm::Value *resultBuffer) {
  llvm::Constant *function = IGF.IGM.getAsyncLetFinishFn();
  auto callee = Callee::forBuiltinRuntimeFunction(IGF.IGM, function,
                        BuiltinValueKind::FinishAsyncLet, SubstitutionMap(),
                        FunctionPointerKind::SpecialKind::AsyncLetFinish);
  auto emission = getCallEmission(IGF, nullptr, std::move(callee));

  emission->begin();

  Explosion args;
  args.add(asyncLet);
  args.add(resultBuffer);
  emission->setArgs(args, /*outlined*/ false, /*witness metadata*/ nullptr);

  Explosion result;
  emission->emitToExplosion(result, false);

  emission->end();
}

llvm::Value *irgen::emitCreateTaskGroup(IRGenFunction &IGF,
                                        SubstitutionMap subs,
                                        llvm::Value *groupFlags) {
  auto ty = llvm::ArrayType::get(IGF.IGM.Int8PtrTy, NumWords_TaskGroup);
  auto address = IGF.createAlloca(ty, Alignment(Alignment_TaskGroup));
  auto group = IGF.Builder.CreateBitCast(address.getAddress(),
                                         IGF.IGM.Int8PtrTy);
  IGF.Builder.CreateLifetimeStart(group);
  assert(subs.getReplacementTypes().size() == 1 &&
         "createTaskGroup should have a type substitution");
  auto resultType = subs.getReplacementTypes()[0]->getCanonicalType();

  if (IGF.IGM.Context.LangOpts.hasFeature(Feature::Embedded)) {
    // In Embedded Swift, call swift_taskGroup_initializeWithOptions instead, to
    // avoid needing a Metadata argument.
    llvm::Value *options = llvm::ConstantPointerNull::get(IGF.IGM.Int8PtrTy);
    llvm::Value *resultTypeMetadata = llvm::ConstantPointerNull::get(IGF.IGM.Int8PtrTy);
    options = maybeAddEmbeddedSwiftResultTypeInfo(IGF, options, resultType);
    if (!groupFlags) groupFlags = llvm::ConstantInt::get(IGF.IGM.SizeTy, 0);
    llvm::CallInst *call = IGF.Builder.CreateCall(IGF.IGM.getTaskGroupInitializeWithOptionsFunctionPointer(),
                                  {groupFlags, group, resultTypeMetadata, options});
    call->setDoesNotThrow();
    call->setCallingConv(IGF.IGM.SwiftCC);
    return group;
  }

  auto resultTypeMetadata = IGF.emitTypeMetadataRef(resultType);

  llvm::CallInst *call;
  if (groupFlags) {
    call = IGF.Builder.CreateCall(IGF.IGM.getTaskGroupInitializeWithFlagsFunctionPointer(),
                                  {groupFlags, group, resultTypeMetadata});
  } else {
    call =
        IGF.Builder.CreateCall(IGF.IGM.getTaskGroupInitializeFunctionPointer(),
                               {group, resultTypeMetadata});
  }
  call->setDoesNotThrow();
  call->setCallingConv(IGF.IGM.SwiftCC);

  return group;
}

void irgen::emitDestroyTaskGroup(IRGenFunction &IGF, llvm::Value *group) {
  auto *call = IGF.Builder.CreateCall(
      IGF.IGM.getTaskGroupDestroyFunctionPointer(), {group});
  call->setDoesNotThrow();
  call->setCallingConv(IGF.IGM.SwiftCC);

  IGF.Builder.CreateLifetimeEnd(group);
}

llvm::Function *IRGenModule::getAwaitAsyncContinuationFn() {
  StringRef name = "__swift_continuation_await_point";
  if (llvm::GlobalValue *F = Module.getNamedValue(name))
    return cast<llvm::Function>(F);

  // The parameters here match the extra arguments passed to
  // @llvm.coro.suspend.async by emitAwaitAsyncContinuation.
  llvm::Type *argTys[] = { ContinuationAsyncContextPtrTy };
  auto *suspendFnTy =
    llvm::FunctionType::get(VoidTy, argTys, false /*vaargs*/);

  llvm::Function *suspendFn =
      llvm::Function::Create(suspendFnTy, llvm::Function::InternalLinkage,
                             name, &Module);
  suspendFn->setCallingConv(SwiftAsyncCC);
  suspendFn->setDoesNotThrow();
  IRGenFunction suspendIGF(*this, suspendFn);
  if (DebugInfo)
    DebugInfo->emitArtificialFunction(suspendIGF, suspendFn);
  auto &Builder = suspendIGF.Builder;

  llvm::Value *context = suspendFn->getArg(0);
  auto *call =
      Builder.CreateCall(getContinuationAwaitFunctionPointer(), {context});
  call->setCallingConv(SwiftAsyncCC);
  call->setDoesNotThrow();
  call->setTailCallKind(AsyncTailCallKind);

  Builder.CreateRetVoid();
  return suspendFn;
}

llvm::Function *IRGenModule::getAwaitSplitContinuationFn() {
  StringRef name = "__swift_continuation_await_split_point";
  if (llvm::GlobalValue *F = Module.getNamedValue(name))
    return cast<llvm::Function>(F);

  // The parameters here match the extra arguments passed to
  // @llvm.coro.suspend.async by emitAwaitSplitContinuation: the split
  // continuation and the record of each handler, or null.
  llvm::Type *argTys[] = {Int8PtrTy, Int8PtrTy, Int8PtrTy};
  auto *suspendFnTy =
    llvm::FunctionType::get(VoidTy, argTys, false /*vaargs*/);

  llvm::Function *suspendFn =
      llvm::Function::Create(suspendFnTy, llvm::Function::InternalLinkage,
                             name, &Module);
  suspendFn->setCallingConv(SwiftAsyncCC);
  suspendFn->setDoesNotThrow();
  IRGenFunction suspendIGF(*this, suspendFn);
  if (DebugInfo)
    DebugInfo->emitArtificialFunction(suspendIGF, suspendFn);
  auto &Builder = suspendIGF.Builder;

  SmallVector<llvm::Value *, 6> args;
  for (auto &arg : suspendFn->args())
    args.push_back(&arg);
  auto *call = Builder.CreateCall(
      getContinuationAwaitSplitFunctionPointer(), args);
  call->setCallingConv(SwiftAsyncCC);
  call->setDoesNotThrow();
  call->setTailCallKind(AsyncTailCallKind);

  Builder.CreateRetVoid();
  return suspendFn;
}

void irgen::emitTaskRunInline(IRGenFunction &IGF, SubstitutionMap subs,
                              llvm::Value *result, llvm::Value *closure,
                              llvm::Value *closureContext) {
  assert(subs.getReplacementTypes().size() == 1 &&
         "taskRunInline should have a type substitution");
  auto resultType = subs.getReplacementTypes()[0]->getCanonicalType();
  auto resultTypeMetadata = IGF.emitTypeMetadataRef(resultType);

  auto *call = IGF.Builder.CreateCall(
      IGF.IGM.getTaskRunInlineFunctionPointer(),
      {result, closure, closureContext, resultTypeMetadata});
  call->setDoesNotThrow();
  call->setCallingConv(IGF.IGM.SwiftCC);
}



template <class RecordTraits>
static Address allocateOptionRecord(IRGenFunction &IGF,
                                    const RecordTraits &traits) {
  return IGF.createAlloca(RecordTraits::getRecordType(IGF.IGM),
                          IGF.IGM.getPointerAlignment(),
                          traits.getLabel() + "_record");
}

static void initializeOptionRecordHeader(IRGenFunction &IGF,
                                         Address recordAddr,
                                         TaskOptionRecordFlags flags,
                                         llvm::Value *curRecordPointer) {
  auto baseRecordAddr =
    IGF.Builder.CreateStructGEP(recordAddr, 0, Size(0));

  // Flags
  auto flagsValue =
    llvm::ConstantInt::get(IGF.IGM.SizeTy, flags.getOpaqueValue());
  IGF.Builder.CreateStore(flagsValue,
    IGF.Builder.CreateStructGEP(baseRecordAddr, 0, Size(0)));

  // Parent
  IGF.Builder.CreateStore(curRecordPointer,
    IGF.Builder.CreateStructGEP(baseRecordAddr, 1, IGF.IGM.getPointerSize()));
}


template <class RecordTraits, class... Args>
static llvm::Value *initializeOptionRecord(IRGenFunction &IGF,
                                           Address recordAddr,
                                           llvm::Value *curRecordPointer,
                                           const RecordTraits &traits,
                                           Args &&... args) {
  initializeOptionRecordHeader(IGF, recordAddr, traits.getRecordFlags(),
                               curRecordPointer);

  traits.initialize(IGF, recordAddr, std::forward<Args>(args)...);

  llvm::Value *newRecordPointer = IGF.Builder.CreateBitOrPointerCast(
      recordAddr.getAddress(), IGF.IGM.SwiftTaskOptionRecordPtrTy);
  return newRecordPointer;
}

template <class RecordTraits, class... Args>
static llvm::Value *addOptionRecord(IRGenFunction &IGF,
                                    llvm::Value *curRecordPointer,
                                    const RecordTraits &traits,
                                    Args &&... args) {
  auto recordAddr = allocateOptionRecord(IGF, traits);
  return initializeOptionRecord(IGF, recordAddr, curRecordPointer, traits,
                                std::forward<Args>(args)...);
}

/// Produce `emit(payload)` if `input` is present, or `defaultOutput` if it
/// isn't, with no branch when that is known statically.
static llvm::Value *
emitIfPresent(IRGenFunction &IGF, llvm::Value *defaultOutput,
              OptionalExplosion &input, SILType valueType,
              const llvm::Twine &label,
              llvm::function_ref<llvm::Value *(Explosion &value)> emit) {
  if (input.isNone())
    return defaultOutput;
  if (input.isSome())
    return emit(input.getSomeExplosion());

  // Otherwise, we have to check whether the value is nil dynamically.
  llvm::BasicBlock *contBB = IGF.createBasicBlock(label + ".cont");
  llvm::BasicBlock *someBB = IGF.createBasicBlock(label + ".some");

  auto &ctx = IGF.IGM.Context;
  SILType optionalType = valueType.wrapInOptionalType();
  auto &optionalStrategy = getEnumImplStrategy(IGF.IGM, optionalType);

  // Branch based on whether the value is nil.  We're going to use the
  // value twice, so borrow it the first time.
  input.getOptionalExplosion().borrowing([&](Explosion &borrowedValue) {
    optionalStrategy.emitValueSwitch(IGF, borrowedValue,
                                     {{ctx.getOptionalSomeDecl(), someBB},
                                      {ctx.getOptionalNoneDecl(), contBB}},
                                     /*default*/ nullptr);
  });
  auto noneOriginBB = IGF.Builder.GetInsertBlock();

  // Enter the block for the case where the value is non-nil.
  IGF.Builder.emitBlock(someBB);

  // Project the payload from the optional value.
  Explosion value;
  optionalStrategy.emitValueProject(IGF, input.getOptionalExplosion(),
                                    ctx.getOptionalSomeDecl(), value);
  llvm::Value *someOutput = emit(value);

  auto someOriginBB = IGF.Builder.GetInsertBlock();
  IGF.Builder.CreateBr(contBB);

  // Enter the continuation block and create a phi to merge the two cases.
  IGF.Builder.emitBlock(contBB);
  auto outputPHI =
      IGF.Builder.CreatePHI(defaultOutput->getType(), /*num cases*/ 2);
  outputPHI->addIncoming(defaultOutput, noneOriginBB);
  outputPHI->addIncoming(someOutput, someOriginBB);
  return outputPHI;
}

/// Add a task option record to the options list if the given value
/// is present.
template <class RecordTraits>
static llvm::Value *maybeAddOptionRecord(IRGenFunction &IGF,
                                         llvm::Value *curRecordPointer,
                                         const RecordTraits &traits,
                                         OptionalExplosion &value) {
  SILType valueType =
      IGF.IGM.getLoweredType(traits.getValueType(IGF.IGM.Context));
  std::optional<Address> recordAddr;
  if (!value.isNone())
    recordAddr = allocateOptionRecord(IGF, traits);
  return emitIfPresent(IGF, curRecordPointer, value, valueType,
                       traits.getLabel(), [&](Explosion &value) {
                         return initializeOptionRecord(
                             IGF, *recordAddr, curRecordPointer, traits, value);
                       });
}

/// Emit the record buffer of a split continuation handler, with the handler's
/// function and context stored where the runtime expects them. Produces the
/// buffer, or null if the handler is nil.
static llvm::Value *emitSplitContinuationHandlerRecord(
    IRGenFunction &IGF, OptionalExplosion &handler, SILType handlerType,
    unsigned numWords, size_t alignment, unsigned functionWord,
    unsigned contextWord, const PointerAuthSchema &functionSchema,
    const llvm::Twine &label, std::optional<StackAddress> &buffer) {
  auto &IGM = IGF.IGM;
  if (!handler.isNone())
    buffer = IGF.emitStaticArrayAlloca(
        IGM.Int8PtrTy, IGM.getPointerSize(), IGM.getSize(Size(numWords)),
        Alignment(alignment), label + ".record");

  SILType functionType = handlerType.getOptionalObjectType();
  auto *none = llvm::ConstantPointerNull::get(IGM.PtrTy);
  return emitIfPresent(
      IGF, none, handler, functionType, label, [&](Explosion &closure) {
        llvm::Value *function = closure.claimNext();
        llvm::Value *context = closure.claimNext();
        Address record = buffer->getAddress();

        // The closure's function is signed for its type, but the runtime
        // expects it signed with the address of its word in the record, like
        // the field of the record it builds there.
        Address functionAddr = IGF.Builder.CreateConstArrayGEP(
            record, functionWord, IGM.getPointerSize());
        if (functionSchema) {
          auto oldAuth = PointerAuthInfo::forFunctionPointer(
              IGM, functionType.castTo<SILFunctionType>());
          auto newAuth = PointerAuthInfo::emit(
              IGF, functionSchema, functionAddr.getAddress(),
              PointerAuthEntity());
          function = emitPointerAuthResign(IGF, function, oldAuth, newAuth);
        }
        IGF.Builder.CreateStore(
            IGF.Builder.CreateBitOrPointerCast(function, IGM.Int8PtrTy),
            functionAddr);

        Address contextAddr = IGF.Builder.CreateConstArrayGEP(
            record, contextWord, IGM.getPointerSize());
        IGF.Builder.CreateStore(
            IGF.Builder.CreateBitOrPointerCast(context, IGM.Int8PtrTy),
            contextAddr);
        return record.getAddress();
      });
}

void IRGenFunction::emitAwaitSplitContinuation(
    llvm::Value *continuation, OptionalExplosion &cancellationHandler,
    SILType cancellationHandlerType, OptionalExplosion &escalationHandler,
    SILType escalationHandlerType, Address resumeBuffer, SILType resumeTy,
    Address errorBuffer, SILType errorTy, llvm::BasicBlock *normalBB,
    llvm::BasicBlock *optionalErrorBB) {
  // The records of the handlers live in this frame, in buffers of a fixed size
  // that the runtime builds them in. The task removes them again when it
  // resumes, before the code below runs. A handler that is known statically to
  // be nil needs no buffer.
  auto &schemas = IGM.getOptions().PointerAuth;
  std::optional<StackAddress> cancellationBuffer;
  llvm::Value *cancellationRecord = emitSplitContinuationHandlerRecord(
      *this, cancellationHandler, cancellationHandlerType,
      NumWords_TaskCancellationHandler, Alignment_TaskCancellationHandler,
      WordOffset_TaskCancellationHandlerFunction,
      WordOffset_TaskCancellationHandlerContext,
      schemas.CancellationNotificationWithReasonFunction,
      "split.cancellation", cancellationBuffer);
  std::optional<StackAddress> escalationBuffer;
  llvm::Value *escalationRecord = emitSplitContinuationHandlerRecord(
      *this, escalationHandler, escalationHandlerType,
      NumWords_TaskEscalationHandler, Alignment_TaskEscalationHandler,
      WordOffset_TaskEscalationHandlerFunction,
      WordOffset_TaskEscalationHandlerContext,
      schemas.EscalationNotificationFunction, "split.escalation",
      escalationBuffer);

  // This continuation was created separately (in another frame) via
  // swift_continuation_initSplit. It is shaped like a task, so its context
  // is loaded out of it exactly as it would be out of a task.
  llvm::Value *continuationAsTask =
      Builder.CreateBitCast(continuation, IGM.SwiftTaskPtrTy);
  Address continuationContext =
      emitLoadOfContinuationContext(*this, continuationAsTask);
  AsyncCoroutineCurrentContinuationContext = continuationContext.getAddress();

  // Bind the resume-point to this function. Create did not bind anything, so
  // we store the current async context as Parent and a fresh
  // @llvm.coro.async.resume as ResumeParent; the runtime's
  // swift_continuation_awaitSplit re-establishes task->ResumeContext from
  // these immediately before the Pending->Awaited CAS.
  auto contextBase = Builder.CreateStructGEP(continuationContext, 0, Size(0));
  auto parentContextAddr = Builder.CreateStructGEP(contextBase, 0, Size(0));
  llvm::Value *asyncContextValue =
      Builder.CreateBitCast(getAsyncContext(), IGM.SwiftContextPtrTy);
  if (auto schema = schemas.AsyncContextParent) {
    auto authInfo = PointerAuthInfo::emit(*this, schema,
                                          parentContextAddr.getAddress(),
                                          PointerAuthEntity());
    asyncContextValue = emitPointerAuthSign(*this, asyncContextValue, authInfo);
  }
  Builder.CreateStore(asyncContextValue, parentContextAddr);

  auto coroResume =
      Builder.CreateIntrinsicCall(llvm::Intrinsic::coro_async_resume, {});
  auto resumeFunctionAddr =
      Builder.CreateStructGEP(contextBase, 1, IGM.getPointerSize());
  llvm::Value *coroResumeValue = Builder.CreateBitOrPointerCast(
      coroResume, IGM.TaskContinuationFunctionPtrTy);
  if (auto schema = schemas.AsyncContextResume) {
    auto authInfo = PointerAuthInfo::emit(*this, schema,
                                          resumeFunctionAddr.getAddress(),
                                          PointerAuthEntity());
    coroResumeValue = emitPointerAuthSign(*this, coroResumeValue, authInfo);
  }
  Builder.CreateStore(coroResumeValue, resumeFunctionAddr);

  assert(AsyncCoroutineCurrentResume == nullptr &&
         "Don't support nested await_split_continuation");
  AsyncCoroutineCurrentResume = coroResume;

  {
    // Set up the suspend point, using swift_continuation_awaitSplit as the
    // await function.
    SmallVector<llvm::Value *, 8> arguments;
    unsigned swiftAsyncContextIndex = 0;
    arguments.push_back(IGM.getInt32(swiftAsyncContextIndex));
    arguments.push_back(AsyncCoroutineCurrentResume);
    auto resumeProjFn = getOrCreateResumePrjFn();
    arguments.push_back(
        Builder.CreateBitOrPointerCast(resumeProjFn, IGM.Int8PtrTy));
    auto awaitFnPtr = IGM.getAwaitSplitContinuationFn();
    arguments.push_back(
        Builder.CreateBitOrPointerCast(awaitFnPtr, IGM.Int8PtrTy));
    for (auto *value :
         {continuationAsTask, cancellationRecord, escalationRecord})
      arguments.push_back(Builder.CreateBitOrPointerCast(value, IGM.Int8PtrTy));

    auto resultTy = llvm::StructType::get(IGM.getLLVMContext(), {IGM.Int8PtrTy},
                                          false /*packed*/);
    emitSuspendAsyncCall(swiftAsyncContextIndex, resultTy, arguments);
  }

  if (cancellationBuffer)
    emitDeallocateStaticAlloca(*cancellationBuffer);
  if (escalationBuffer)
    emitDeallocateStaticAlloca(*escalationBuffer);

  // If the continuation can throw, branch on whether it did, which the type
  // word of its unboxed error records. The error slot points at the error in
  // the creator's error buffer; move it into the caller-provided error buffer.
  // An error type that is uninhabited, like Never, can't be thrown, so there is
  // nothing to check.
  if (optionalErrorBB &&
      !errorTy.getASTType()->isUninhabited(IGM.getSwiftModule(),
                                           ResilienceExpansion::Maximal)) {
    auto normalContBB = createBasicBlock("await.split.normal");
    auto errorContBB = createBasicBlock("await.split.error");
    auto typeWord = Builder.CreateLoad(
        emitAddrOfContinuationErrorType(*this, continuationContext));
    llvm::Value *hasError = Builder.CreateICmpNE(
        Builder.CreateAnd(typeWord, ContinuationUnboxedErrorThrew),
        llvm::ConstantInt::get(IGM.SizeTy, 0));

    hasError = getSILModule().getOptions().EnableThrowsPrediction
                   ? Builder.CreateExpectCond(IGM, hasError, false)
                   : hasError;

    Builder.CreateCondBr(hasError, errorContBB, normalContBB);

    Builder.emitBlock(errorContBB);
    {
      ConditionalDominanceScope condition(*this);
      auto errorRes = Builder.CreateLoad(
          emitAddrOfContinuationErrorResultPointer(*this, continuationContext));
      auto &errorTI = getTypeInfo(errorTy);
      Address errorSrc = errorTI.getAddressForPointer(
          Builder.CreateBitOrPointerCast(errorRes, IGM.PtrTy));
      errorTI.initializeWithTake(*this, errorBuffer, errorSrc, errorTy,
                                 /*outlined*/ false,
                                 /*zeroizeIfSensitive=*/false);
    }
    Builder.CreateBr(optionalErrorBB);

    Builder.emitBlock(normalContBB);
  }

  // Normal path: the resumer stored the value into the context's own result
  // storage (NormalResult was bound to it at create time). Move it into the
  // caller-provided resume buffer, which is the final destination of the value
  // when it can be.  Using initializeWithTake handles both loadable and
  // address-only result types uniformly.
  {
    auto contResultAddrAddr =
        emitAddrOfContinuationNormalResultPointer(*this, continuationContext);
    auto resultAddrVal = Builder.CreateLoad(contResultAddrAddr);
    auto &resumeTI = getTypeInfo(resumeTy);
    Address srcAddr = resumeTI.getAddressForPointer(
        Builder.CreateBitOrPointerCast(resultAddrVal, IGM.PtrTy));
    resumeTI.initializeWithTake(*this, resumeBuffer, srcAddr, resumeTy,
                                /*outlined*/ false,
                                /*zeroizeIfSensitive=*/false);
  }

  Builder.CreateBr(normalBB);
  AsyncCoroutineCurrentResume = nullptr;
  AsyncCoroutineCurrentContinuationContext = nullptr;
}

void irgen::emitInitializeContinuationError(IRGenFunction &IGF,
                                            llvm::Value *continuation,
                                            llvm::Value *error) {
  continuation =
      IGF.Builder.CreateBitCast(continuation, IGF.IGM.SwiftTaskPtrTy);
  Address context = emitLoadOfContinuationContext(IGF, continuation);
  IGF.Builder.CreateStore(
      IGF.Builder.CreateBitOrPointerCast(error, IGF.IGM.ErrorPtrTy),
      emitAddrOfContinuationErrorResultPointer(IGF, context));
}

void irgen::emitInitializeContinuationUnboxedError(IRGenFunction &IGF,
                                                   llvm::Value *continuation,
                                                   llvm::Value *errorPtr,
                                                   SILType errorTy) {
  auto &IGM = IGF.IGM;
  auto &errorTI = IGF.getTypeInfo(errorTy);
  Address context = emitLoadOfContinuationContext(
      IGF, IGF.Builder.CreateBitCast(continuation, IGM.SwiftTaskPtrTy));

  // The error slot points at the buffer for the error. It is never null, even
  // for an error type without storage.
  llvm::Value *buffer = IGF.Builder.CreateBitOrPointerCast(
      IGF.Builder.CreateLoad(
          emitAddrOfContinuationErrorResultPointer(IGF, context)),
      IGM.PtrTy);
  errorTI.initializeWithTake(IGF, errorTI.getAddressForPointer(buffer),
                             errorTI.getAddressForPointer(errorPtr), errorTy,
                             /*outlined*/ false, /*zeroizeIfSensitive=*/true);

  // Record that it threw in the type word.
  Address typeWord = emitAddrOfContinuationErrorType(IGF, context);
  IGF.Builder.CreateStore(
      IGF.Builder.CreateOr(IGF.Builder.CreateLoad(typeWord),
                           ContinuationUnboxedErrorThrew),
      typeWord);
}

llvm::Value *irgen::emitContinuationHasUnboxedError(IRGenFunction &IGF,
                                                    llvm::Value *continuation) {
  auto &IGM = IGF.IGM;
  Address context = emitLoadOfContinuationContext(
      IGF, IGF.Builder.CreateBitCast(continuation, IGM.SwiftTaskPtrTy));
  return IGF.Builder.CreateICmpUGE(
      IGF.Builder.CreateLoad(emitAddrOfContinuationErrorType(IGF, context)),
      llvm::ConstantInt::get(IGM.SizeTy, ContinuationUnboxedErrorTypeMinimum));
}

namespace {
struct EmbeddedSwiftResultTypeOptionRecordTraits {
  CanType formalResultType;

  static StringRef getLabel() {
    return "result_type_info";
  }
  static llvm::StructType *getRecordType(IRGenModule &IGM) {
    return IGM.SwiftResultTypeInfoTaskOptionRecordTy;
  }
  static TaskOptionRecordFlags getRecordFlags() {
    return TaskOptionRecordFlags(TaskOptionRecordKind::ResultTypeInfo);
  }

  void initialize(IRGenFunction &IGF, Address optionsRecord) const {
    SILType lowered = IGF.IGM.getLoweredType(formalResultType);
    const TypeInfo &TI = IGF.IGM.getTypeInfo(lowered);
    CanType canType = lowered.getASTType();
    FixedPacking packing = TI.getFixedPacking(IGF.IGM);

    // Size
    IGF.Builder.CreateStore(
        TI.getStaticSize(IGF.IGM),
        IGF.Builder.CreateStructGEP(optionsRecord, 1, Size()));
    // Align mask
    IGF.Builder.CreateStore(
        TI.getStaticAlignmentMask(IGF.IGM),
        IGF.Builder.CreateStructGEP(optionsRecord, 2, Size()));

    auto schema = IGF.getOptions().PointerAuth.ValueWitnesses;
    // initializeWithCopy witness
    {
      auto gep = IGF.Builder.CreateStructGEP(optionsRecord, 3, Size());
      llvm::Value *witness = IGF.IGM.getOrCreateValueWitnessFunction(
          ValueWitness::InitializeWithCopy, packing, canType, lowered, TI);
      auto discriminator = llvm::ConstantInt::get(
          IGF.IGM.Int64Ty,
          SpecialPointerAuthDiscriminators::InitializeWithCopy);
      auto storageAddress = gep.getAddress();
      auto info =
          PointerAuthInfo::emit(IGF, schema, storageAddress, discriminator);
      if (schema) witness = emitPointerAuthSign(IGF, witness, info);
      IGF.Builder.CreateStore(witness, gep);
    }
    // storeEnumTagSinglePayload witness
    {
      auto gep = IGF.Builder.CreateStructGEP(optionsRecord, 4, Size());
      llvm::Value *witness = IGF.IGM.getOrCreateValueWitnessFunction(
          ValueWitness::StoreEnumTagSinglePayload, packing, canType, lowered,
          TI);
      auto discriminator = llvm::ConstantInt::get(
          IGF.IGM.Int64Ty,
          SpecialPointerAuthDiscriminators::StoreEnumTagSinglePayload);
      auto storageAddress = gep.getAddress();
      auto info =
          PointerAuthInfo::emit(IGF, schema, storageAddress, discriminator);
      if (schema) witness = emitPointerAuthSign(IGF, witness, info);
      IGF.Builder.CreateStore(witness, gep);
    }
    // destroy witness
    {
      auto gep = IGF.Builder.CreateStructGEP(optionsRecord, 5, Size());
      llvm::Value *witness = IGF.IGM.getOrCreateValueWitnessFunction(
          ValueWitness::Destroy, packing, canType, lowered, TI);
      auto discriminator = llvm::ConstantInt::get(
          IGF.IGM.Int64Ty, SpecialPointerAuthDiscriminators::Destroy);
      auto storageAddress = gep.getAddress();
      auto info =
          PointerAuthInfo::emit(IGF, schema, storageAddress, discriminator);
      if (schema) witness = emitPointerAuthSign(IGF, witness, info);
      IGF.Builder.CreateStore(witness, gep);
    }
  }
};
} // end anonymous namespace

llvm::Value *irgen::maybeAddEmbeddedSwiftResultTypeInfo(IRGenFunction &IGF,
                                                        llvm::Value *taskOptions,
                                                        CanType formalResultType) {
  if (!IGF.IGM.Context.LangOpts.hasFeature(Feature::Embedded))
    return taskOptions;

  EmbeddedSwiftResultTypeOptionRecordTraits traits{formalResultType};
  return addOptionRecord(IGF, taskOptions, traits);
}

namespace {

struct InitialSerialExecutorRecordTraits {
  static StringRef getLabel() {
    return "initial_serial_executor";
  }
  static llvm::StructType *getRecordType(IRGenModule &IGM) {
    return IGM.SwiftInitialSerialExecutorTaskOptionRecordTy;
  }
  static TaskOptionRecordFlags getRecordFlags() {
    return TaskOptionRecordFlags(TaskOptionRecordKind::InitialSerialExecutor);
  }
  static CanType getValueType(ASTContext &ctx) {
    return ctx.TheExecutorType;
  }

  void initialize(IRGenFunction &IGF, Address recordAddr,
                  Explosion &serialExecutor) const {
    auto executorRecord =
      IGF.Builder.CreateStructGEP(recordAddr, 1, 2 * IGF.IGM.getPointerSize());
    IGF.Builder.CreateStore(serialExecutor.claimNext(),
      IGF.Builder.CreateStructGEP(executorRecord, 0, Size()));
    IGF.Builder.CreateStore(serialExecutor.claimNext(),
      IGF.Builder.CreateStructGEP(executorRecord, 1, Size()));
  }
};

struct TaskGroupRecordTraits {
  static StringRef getLabel() {
    return "task_group";
  }
  static llvm::StructType *getRecordType(IRGenModule &IGM) {
    return IGM.SwiftTaskGroupTaskOptionRecordTy;
  }
  static TaskOptionRecordFlags getRecordFlags() {
    return TaskOptionRecordFlags(TaskOptionRecordKind::TaskGroup);
  }
  static CanType getValueType(ASTContext &ctx) {
    return ctx.TheRawPointerType;
  }

  void initialize(IRGenFunction &IGF, Address recordAddr,
                  Explosion &taskGroup) const {
    IGF.Builder.CreateStore(
        taskGroup.claimNext(),
        IGF.Builder.CreateStructGEP(recordAddr, 1, 2 * IGF.IGM.getPointerSize()));
  }
};

struct InitialTaskExecutorUnownedRecordTraits {
  static StringRef getLabel() {
    return "task_executor_unowned";
  }
  static llvm::StructType *getRecordType(IRGenModule &IGM) {
    return IGM.SwiftInitialTaskExecutorUnownedPreferenceTaskOptionRecordTy;
  }
  static TaskOptionRecordFlags getRecordFlags() {
    return TaskOptionRecordFlags(TaskOptionRecordKind::InitialTaskExecutorUnowned);
  }
  static CanType getValueType(ASTContext &ctx) {
    return ctx.TheExecutorType;
  }

  void initialize(IRGenFunction &IGF, Address recordAddr,
                  Explosion &taskExecutor) const {
    auto executorRecord =
      IGF.Builder.CreateStructGEP(recordAddr, 1, 2 * IGF.IGM.getPointerSize());
    IGF.Builder.CreateStore(taskExecutor.claimNext(),
      IGF.Builder.CreateStructGEP(executorRecord, 0, Size()));
    IGF.Builder.CreateStore(taskExecutor.claimNext(),
      IGF.Builder.CreateStructGEP(executorRecord, 1, Size()));
  }
};

struct InitialTaskExecutorOwnedRecordTraits {
  static StringRef getLabel() {
    return "task_executor_owned";
  }
  static llvm::StructType *getRecordType(IRGenModule &IGM) {
    return IGM.SwiftInitialTaskExecutorOwnedPreferenceTaskOptionRecordTy;
  }
  static TaskOptionRecordFlags getRecordFlags() {
    return TaskOptionRecordFlags(TaskOptionRecordKind::InitialTaskExecutorOwned);
  }
  static CanType getValueType(ASTContext &ctx) {
    return OptionalType::get(ctx.getProtocol(KnownProtocolKind::TaskExecutor)
                                 ->getDeclaredInterfaceType())
        ->getCanonicalType();
  }

  void initialize(IRGenFunction &IGF, Address recordAddr,
                  Explosion &taskExecutor) const {
    auto executorRecord =
      IGF.Builder.CreateStructGEP(recordAddr, 1, 2 * IGF.IGM.getPointerSize());

    // This relies on the fact that the HeapObject is directly followed by a
    // pointer to the witness table.
    IGF.Builder.CreateStore(taskExecutor.claimNext(),
        IGF.Builder.CreateStructGEP(executorRecord, 0, Size()));
    IGF.Builder.CreateStore(taskExecutor.claimNext(),
        IGF.Builder.CreateStructGEP(executorRecord, 1, Size()));
  }
};

struct InitialTaskNameRecordTraits {
  static StringRef getLabel() {
    return "task_name";
  }
  static llvm::StructType *getRecordType(IRGenModule &IGM) {
    return IGM.SwiftInitialTaskNameTaskOptionRecordTy;
  }
  static TaskOptionRecordFlags getRecordFlags() {
    return TaskOptionRecordFlags(TaskOptionRecordKind::InitialTaskName);
  }
  static CanType getValueType(ASTContext &ctx) {
      return ctx.TheRawPointerType;
  }

  // Create 'InitialTaskNameTaskOptionRecord'
  void initialize(IRGenFunction &IGF, Address recordAddr,
                  Explosion &taskName) const {
    auto record =
      IGF.Builder.CreateStructGEP(recordAddr, 1, 2 * IGF.IGM.getPointerSize());
    IGF.Builder.CreateStore(taskName.claimNext(), record);
  }
};

} // end anonymous namespace

static llvm::Value *
maybeAddInitialSerialExecutorOptionRecord(IRGenFunction &IGF,
                                          llvm::Value *prevOptions,
                                          OptionalExplosion &serialExecutor) {
  return maybeAddOptionRecord(IGF, prevOptions,
                              InitialSerialExecutorRecordTraits(),
                              serialExecutor);
}

static llvm::Value *
maybeAddTaskGroupOptionRecord(IRGenFunction &IGF, llvm::Value *prevOptions,
                              OptionalExplosion &taskGroup) {
  return maybeAddOptionRecord(IGF, prevOptions, TaskGroupRecordTraits(),
                              taskGroup);
}

static llvm::Value *
maybeAddInitialTaskExecutorOptionRecord(IRGenFunction &IGF,
                                        llvm::Value *prevOptions,
                                        OptionalExplosion &taskExecutor) {
  return maybeAddOptionRecord(IGF, prevOptions,
                              InitialTaskExecutorUnownedRecordTraits(),
                              taskExecutor);
}

static llvm::Value *
maybeAddInitialTaskExecutorOwnedOptionRecord(IRGenFunction &IGF,
                                        llvm::Value *prevOptions,
                                        OptionalExplosion &taskExecutorExistential) {
  return maybeAddOptionRecord(IGF, prevOptions,
                              InitialTaskExecutorOwnedRecordTraits(),
                              taskExecutorExistential);
}

static llvm::Value *
maybeAddTaskNameOptionRecord(IRGenFunction &IGF, llvm::Value *prevOptions,
                             OptionalExplosion &taskName) {
  return maybeAddOptionRecord(IGF, prevOptions, InitialTaskNameRecordTraits(),
                              taskName);
}

std::pair<llvm::Value *, llvm::Value *>
irgen::emitTaskCreate(IRGenFunction &IGF, llvm::Value *flags,
                      OptionalExplosion &serialExecutor,
                      OptionalExplosion &taskGroup,
                      OptionalExplosion &taskExecutorUnowned,
                      OptionalExplosion &taskExecutorExistential,
                      OptionalExplosion &taskName,
                      Explosion &taskFunction,
                      SubstitutionMap subs) {
  llvm::Value *taskOptions =
    llvm::ConstantPointerNull::get(IGF.IGM.SwiftTaskOptionRecordPtrTy);

  CanType resultType;
  if (subs) {
    resultType = subs.getReplacementTypes()[0]->getCanonicalType();
  } else {
    resultType = IGF.IGM.Context.TheEmptyTupleType;
  }

  llvm::Value *resultTypeMetadata;
  if (IGF.IGM.Context.LangOpts.hasFeature(Feature::Embedded)) {
    resultTypeMetadata = llvm::ConstantPointerNull::get(IGF.IGM.Int8PtrTy);
  } else {
    resultTypeMetadata = IGF.emitTypeMetadataRef(resultType);
  }

  // Add an option record for the initial serial executor, if present.
  taskOptions =
    maybeAddInitialSerialExecutorOptionRecord(IGF, taskOptions, serialExecutor);

  // Add an option record for the task group, if present.
  taskOptions = maybeAddTaskGroupOptionRecord(IGF, taskOptions, taskGroup);

  // Add an option record for the initial task executor, if present.
  {
    // Deprecated: This is the UnownedTaskExecutor? which is NOT consuming
    taskOptions = maybeAddInitialTaskExecutorOptionRecord(
        IGF, taskOptions, taskExecutorUnowned);
    // Take an (any TaskExecutor)? which we retain until task has completed
    taskOptions = maybeAddInitialTaskExecutorOwnedOptionRecord(
        IGF, taskOptions, taskExecutorExistential);
  }

  // Add an option record for the initial task name, if present.
  taskOptions = maybeAddTaskNameOptionRecord(IGF, taskOptions, taskName);

  // In embedded Swift, create and pass result type info.
  taskOptions = maybeAddEmbeddedSwiftResultTypeInfo(IGF, taskOptions, resultType);

  auto taskFunctionPtr = taskFunction.claimNext();
  auto taskFunctionContext = taskFunction.claimNext();

  llvm::CallInst *result = IGF.Builder.CreateCall(
      IGF.IGM.getTaskCreateFunctionPointer(),
      {flags, taskOptions, resultTypeMetadata,
       taskFunctionPtr, taskFunctionContext});
  result->setDoesNotThrow();
  result->setCallingConv(IGF.IGM.SwiftCC);

  // Cast back to NativeObject/RawPointer.
  auto newTask = IGF.Builder.CreateExtractValue(result, { 0 });
  newTask = IGF.Builder.CreateBitCast(newTask, IGF.IGM.RefCountedPtrTy);
  auto newContext = IGF.Builder.CreateExtractValue(result, { 1 });
  newContext = IGF.Builder.CreateBitCast(newContext, IGF.IGM.Int8PtrTy);
  return { newTask, newContext };
}

namespace {

/// A TypeInfo implementation for Builtin.ImplicitActor.
class ImplicitActorTypeInfo final
    : public ScalarPairTypeInfo<ImplicitActorTypeInfo, LoadableTypeInfo> {

public:
  ImplicitActorTypeInfo(llvm::StructType *storageType, Size size,
                        Alignment align, SpareBitVector &&spareBits)
      : ScalarPairTypeInfo(storageType, size, std::move(spareBits), align,
                           IsNotTriviallyDestroyable, IsCopyable, IsFixedSize,
                           IsABIAccessible) {}

  void printForAbstractTypeLayoutInfo(
      IRGenModule &IGM, llvm::raw_ostream &OS,
      unsigned indentation) const override {
    printForAbstractTypeLayoutInfoBase(IGM, OS, indentation, this);
  }

  std::unique_ptr<SerializableHiddenTypeInfoRepresentation>
  createSerializableHiddenTypeInfoRepresentation(
      IRGenModule &) const override {
    unsupportedSerializableHiddenTypeInfoRepresentation();
  }

  TypeLayoutEntry *buildTypeLayoutEntry(IRGenModule &IGM, SILType T,
                                        bool useStructLayouts) const override {
    if (!useStructLayouts) {
      return IGM.typeLayoutCache.getOrCreateTypeInfoBasedEntry(*this, T);
    }
    return IGM.typeLayoutCache.getOrCreateScalarEntry(
        *this, T, ScalarKind::NativeStrongReference);
  }

  static Size getFirstElementSize(IRGenModule &IGM) {
    return IGM.getPointerSize();
  }

  static StringRef getFirstElementLabel() { return ".actor"; }

  static bool isFirstElementTrivial() { return false; }

  void emitRetainFirstElement(
      IRGenFunction &IGF, llvm::Value *data,
      std::optional<Atomicity> atomicity = std::nullopt) const {
    if (!atomicity)
      atomicity = IGF.getDefaultAtomicity();
    IGF.emitNativeStrongRetain(data, *atomicity);
  }

  void emitReleaseFirstElement(
      IRGenFunction &IGF, llvm::Value *data,
      std::optional<Atomicity> atomicity = std::nullopt) const {
    if (!atomicity)
      atomicity = IGF.getDefaultAtomicity();
    IGF.emitNativeStrongRelease(data, *atomicity);
  }

  void emitAssignFirstElement(IRGenFunction &IGF, llvm::Value *data,
                              Address address) const {
    IGF.emitNativeStrongAssign(data, address);
  }

  static Size getSecondElementOffset(IRGenModule &IGM) {
    return IGM.getPointerSize();
  }
  static Size getSecondElementSize(IRGenModule &IGM) {
    return IGM.getPointerSize();
  }
  static StringRef getSecondElementLabel() { return ".witness_table_pointer"; }
  bool isSecondElementTrivial() const { return true; }

  void emitRetainSecondElement(
      IRGenFunction &IGF, llvm::Value *data,
      std::optional<Atomicity> atomicity = std::nullopt) const {}
  void emitReleaseSecondElement(
      IRGenFunction &IGF, llvm::Value *data,
      std::optional<Atomicity> atomicity = std::nullopt) const {}
  void emitAssignSecondElement(IRGenFunction &IGF, llvm::Value *context,
                               Address dataAddr) const {
    IGF.Builder.CreateStore(context, dataAddr);
  }

  bool mayHaveExtraInhabitants(IRGenModule &IGM) const override {
    return false;
  }
  PointerInfo getPointerInfo(IRGenModule &IGM) const {
    return PointerInfo::forHeapObject(IGM);
  }
  unsigned getFixedExtraInhabitantCount(IRGenModule &IGM) const override {
    return 0;
  }
  APInt getFixedExtraInhabitantValue(IRGenModule &IGM, unsigned bits,
                                     unsigned index) const override {

    llvm_unreachable("no extra inhabitants");
  }
  llvm::Value *getExtraInhabitantIndex(IRGenFunction &IGF, Address src,
                                       SILType T,
                                       bool isOutlined) const override {
    llvm_unreachable("no extra inhabitants");
  }
  void storeExtraInhabitant(IRGenFunction &IGF, llvm::Value *index,
                            Address dest, SILType T,
                            bool isOutlined) const override {
    llvm_unreachable("no extra inhabitants");
  }
};

} // end anonymous namespace

const LoadableTypeInfo &IRGenModule::getImplicitActorTypeInfo() {
  return Types.getImplicitActorTypeInfo();
}

const LoadableTypeInfo &TypeConverter::getImplicitActorTypeInfo() {
  if (ImplicitActorTI)
    return *ImplicitActorTI;

  auto ty = IGM.SwiftImplicitActorType;

  // No spare bits
  SpareBitVector spareBits;
  spareBits.appendClearBits(IGM.getPointerSize().getValueInBits());
  spareBits.appendClearBits(IGM.getPointerSize().getValueInBits());

  ImplicitActorTI = new ImplicitActorTypeInfo(ty, IGM.getPointerSize() * 2,
                                              IGM.getPointerAlignment(),
                                              std::move(spareBits));
  ImplicitActorTI->NextConverted = FirstType;
  FirstType = ImplicitActorTI;
  return *ImplicitActorTI;
}

llvm::Value *irgen::clearImplicitIsolatedActorBits(IRGenFunction &IGF,
                                                   llvm::Value *value) {
  auto *cast = IGF.Builder.CreateBitOrPointerCast(value, IGF.IGM.IntPtrTy);
  // When TBI is enabled, we use the bottom two bits of the upper nibble of the
  // TBI bit, implying a mask of 0xCFFFFFFFFFFFFFFF. If TBI is disabled, then we
  // mask the bottom two tagged pointer bits.
  auto *bitMask =
      IGF.getOptions().HasAArch64TBI
          ? llvm::ConstantInt::get(IGF.IGM.IntPtrTy, 0xCFFFFFFFFFFFFFFFull)
          : llvm::ConstantInt::getSigned(IGF.IGM.IntPtrTy, -4);
  auto *result = IGF.Builder.CreateAnd(cast, bitMask);
  return IGF.Builder.CreateBitOrPointerCast(result, value->getType());
}
