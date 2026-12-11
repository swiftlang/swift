//===--- GenConcurrency.h - IRGen for concurrency features ------*- C++ -*-===//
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
// This file defines interfaces for emitting code for various concurrency
// features.
//
//===----------------------------------------------------------------------===//

#ifndef SWIFT_IRGEN_GENCONCURRENCY_H
#define SWIFT_IRGEN_GENCONCURRENCY_H

#include "swift/AST/Types.h"
#include "swift/Basic/LLVM.h"
#include "swift/SIL/ApplySite.h"
#include "llvm/IR/CallingConv.h"

#include "Callee.h"
#include "GenHeap.h"
#include "IRGenModule.h"

namespace llvm {
class Value;
}

namespace swift {
class CanType;
class ProtocolConformanceRef;
class SILType;

namespace irgen {
class Explosion;
class OptionalExplosion;
class IRGenFunction;

/// Emit the buildMainActorExecutorRef builtin.
void emitBuildMainActorExecutorRef(IRGenFunction &IGF, Explosion &out);

/// Emit the buildDefaultActorExecutorRef builtin.
void emitBuildDefaultActorExecutorRef(IRGenFunction &IGF, llvm::Value *actor,
                                      Explosion &out);

/// Emit the buildOrdinaryTaskExecutorRef builtin.
void emitBuildOrdinaryTaskExecutorRef(
    IRGenFunction &IGF, llvm::Value *executor, CanType executorType,
    ProtocolConformanceRef executorConformance, Explosion &out);

/// Emit the buildOrdinarySerialExecutorRef builtin.
void emitBuildOrdinarySerialExecutorRef(IRGenFunction &IGF,
                                        llvm::Value *executor,
                                        CanType executorType,
                                        ProtocolConformanceRef executorConformance,
                                        Explosion &out);

/// Emit the buildComplexEqualitySerialExecutorRef builtin.
void emitBuildComplexEqualitySerialExecutorRef(IRGenFunction &IGF,
                                        llvm::Value *executor,
                                        CanType executorType,
                                        ProtocolConformanceRef executorConformance,
                                        Explosion &out);

/// Emit the getCurrentExecutor builtin.
void emitGetCurrentExecutor(IRGenFunction &IGF, Explosion &out);

/// Emit the createAsyncLet builtin.
llvm::Value *emitBuiltinStartAsyncLet(IRGenFunction &IGF,
                                      llvm::Value *taskOptions,
                                      llvm::Value *taskFunction,
                                      llvm::Value *localContextInfo,
                                      llvm::Value *resultBuffer,
                                      SubstitutionMap subs);

/// Emit the finishAsyncLet builtin.
void emitFinishAsyncLet(IRGenFunction &IGF,
                        llvm::Value *asyncLet,
                        llvm::Value *resultBuffer);

/// Emit the createTaskGroup builtin.
llvm::Value *emitCreateTaskGroup(IRGenFunction &IGF, SubstitutionMap subs,
                                 llvm::Value *groupFlags);

/// Emit the destroyTaskGroup builtin.
void emitDestroyTaskGroup(IRGenFunction &IGF, llvm::Value *group);

void emitTaskRunInline(IRGenFunction &IGF, SubstitutionMap subs,
                       llvm::Value *result, llvm::Value *closure,
                       llvm::Value *closureContext);

llvm::Value *maybeAddEmbeddedSwiftResultTypeInfo(IRGenFunction &IGF,
                                                 llvm::Value *taskOptions,
                                                 CanType formalResultType);

/// Emit a call to swift_task_create[_f] with the given flags, options, and
/// task function.
std::pair<llvm::Value *, llvm::Value *>
emitTaskCreate(IRGenFunction &IGF, llvm::Value *flags,
               OptionalExplosion &initialExecutor,
               OptionalExplosion &taskGroup,
               OptionalExplosion &taskExecutorUnowned,
               OptionalExplosion &taskExecutorExistential,
               OptionalExplosion &taskName,
               Explosion &taskFunction,
               SubstitutionMap subs);

llvm::Value *clearImplicitIsolatedActorBits(IRGenFunction &IGF,
                                            llvm::Value *value);

/// Emit IR for a builtin that adds a handler to the Task's task record.
///
/// \returns the record that can be used to refer to and cancel the handler.
///
/// Currently supports TaskAddCancellationHandler,
/// TaskAddCancellationHandlerWithReason, and
/// TaskAddPriorityEscalationHandler.
llvm::Value *emitBuiltinTaskAddHandler(IRGenFunction &IGF,
                                       BuiltinValueKind kind, llvm::Value *func,
                                       llvm::Value *context);

/// Emit IR for a builtin that cancels some sort of handler by calling an ABI
/// entry point. Record is a value that was returned by the handler creator.
///
/// E.x.: TaskRemoveCancellationHandler, TaskRemovePriorityEscalationHandler.
void emitBuiltinTaskRemoveHandler(IRGenFunction &IGF, BuiltinValueKind kind,
                                  llvm::Value *record);

void emitBuiltinTaskLocalValuePush(IRGenFunction &IGF, llvm::Value *key,
                                   llvm::Value *value,
                                   llvm::Value *valueMetatype);

void emitBuiltinTaskLocalValuePop(IRGenFunction &IGF);

llvm::Value *emitBuiltinTaskCancellationShieldPush(IRGenFunction &IGF);

void emitBuiltinTaskCancellationShieldPop(IRGenFunction &IGF);

/// Emit IR for the taskPushDeadline builtin.
///
/// \returns the record pointer to hand back to emitBuiltinTaskPopDeadline.
llvm::Value *emitBuiltinTaskPushDeadline(IRGenFunction &IGF,
                                         llvm::Value *clockPtr,
                                         llvm::Value *instantPtr,
                                         llvm::Value *clockType,
                                         llvm::Value *instantType);

/// Emit IR for the taskPopDeadline builtin.
void emitBuiltinTaskPopDeadline(IRGenFunction &IGF, llvm::Value *record);

/// Emit IR for the taskCancellationScopePush builtin.
///
/// \returns the record pointer to hand back to
/// emitBuiltinTaskCancellationScopePop.
llvm::Value *emitBuiltinTaskCancellationScopePush(IRGenFunction &IGF);

/// Emit IR for the taskCancellationScopePop builtin.
void emitBuiltinTaskCancellationScopePop(IRGenFunction &IGF, llvm::Value *record);

/// Store the boxed error of a normal continuation without resuming it.
void emitInitializeContinuationError(IRGenFunction &IGF,
                                     llvm::Value *continuation,
                                     llvm::Value *error);

/// Move the error at `errorPtr` into the error buffer of a continuation that
/// expects an unboxed error, and record that it threw, without resuming it.
void emitInitializeContinuationUnboxedError(IRGenFunction &IGF,
                                            llvm::Value *continuation,
                                            llvm::Value *errorPtr,
                                            SILType errorTy);

/// Whether a continuation expects an unboxed error rather than a box.
llvm::Value *emitContinuationHasUnboxedError(IRGenFunction &IGF,
                                             llvm::Value *continuation);

/// Load the context of a continuation, which is a task or a split
/// continuation.
Address emitLoadOfContinuationContext(IRGenFunction &IGF,
                                      llvm::Value *continuation);

/// The address of the error type word in a continuation context. See
/// ContinuationAsyncContext::ErrorType.
Address emitAddrOfContinuationErrorType(IRGenFunction &IGF, Address context);

/// The address of the pointer to the normal result in a continuation context.
Address emitAddrOfContinuationNormalResultPointer(IRGenFunction &IGF,
                                                  Address context);

/// The address of the error result in a continuation context.
Address emitAddrOfContinuationErrorResultPointer(IRGenFunction &IGF,
                                                 Address context);

} // end namespace irgen
} // end namespace swift

#endif
