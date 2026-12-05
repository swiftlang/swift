//===--- SplitContinuation.cpp - Split continuation implementation ---------===//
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
//
// The runtime implementation of split continuations, whose create, await and
// resume operations can happen in different functions and on different threads.
//
//===----------------------------------------------------------------------===//

#include "TaskPrivate.h"
#include "Tracing.h"
#include "swift/ABI/Metadata.h"
#include "swift/ABI/Task.h"
#include "swift/Runtime/Concurrency.h"
#include "swift/Runtime/Error.h"
#include "swift/Threading/ConditionVariable.h"
#include <atomic>
#include <cstddef>
#include <cstring>

using namespace swift;

using AwaitStatus = ContinuationAsyncContext::AwaitStatus;

// A split continuation decouples the *create*, *await*, and *resume* operations
// of a continuation so they can happen in different functions and on different
// threads. Unlike swift_continuation_init/await/resume, which assume create and
// await are adjacent on one task with nothing in between, a split continuation:
//
//   * create (swift_continuation_initSplit): initializes the storage and the
//     context in the NumWords_SplitContinuation words the compiler allocated,
//     points the context at the result and error buffers the compiler also
//     allocated, and sets the state to Pending; does NOT bind a resume-point
//     and does NOT touch task execution state. The storage is shaped like the front of a
//     task, so one Continuation type can carry either flavour and a resume
//     works for both.
//   * await (swift_continuation_awaitSplit): binds the resume-point to the
//     *current* task, records the awaiting task on the context, and performs
//     the Pending->Awaited transition. The records of the cancellation and
//     escalation handlers are built in buffers in the waiting frame, around the
//     function and context the compiler stored in them, published in the same
//     status update that suspends the task, and removed by the task when it
//     resumes.
//   * resume: the regular swift_continuation_resume* entry points and
//     swift_continuation_resumeOnExecutors, which read the marker word and
//     route to the split implementation. The compiler moves a typed error into
//     the error buffer; the runtime unboxes a boxed error from code compiled
//     before typed errors into it. The resume works *by context* (the
//     value/error is stored into the context first), because
//     task->ResumeContext cannot be relied on: a resume may arrive before the
//     await. It enqueues the recorded awaiting task, or donates the resuming
//     thread if one was offered and it belongs to the executor the task
//     resumes on.

namespace {

/// The handler records that a wait published, which the task removes again
/// when it resumes. Null for a handler that isn't published. The records live
/// in buffers in the frame of the waiting function, which outlive the wait.
struct SplitContinuationHandlers {
  CancellationNotificationStatusRecord *Cancellation;
  EscalationNotificationStatusRecord *Escalation;

  /// The record the wait links last, or null if there is none. `linkRecords`
  /// links the cancellation record first, then the escalation record.
  TaskStatusRecord *innermost() const {
    if (Escalation)
      return Escalation;
    return Cancellation;
  }

  /// The record the wait links first, or null if there is none.
  TaskStatusRecord *outermost() const {
    if (Cancellation)
      return Cancellation;
    return Escalation;
  }
};

/// The storage backing a split continuation. A raw continuation referring to a
/// split continuation is the address of one of these. The compiler allocates
/// NumWords_SplitContinuation words in the frame of the function that creates
/// the continuation, which hold this storage and then the context, at
/// `splitContextOffset()`.
///
/// It is a Job, of a kind of its own, in the space that a task keeps its own
/// job header in.  Resuming a continuation that has a Void result is just what
/// running such a job does, so a sleeping task can hand its continuation
/// straight to an executor as the job that wakes it, with no stand-in job to
/// allocate.  Executors must run the job, rather than resuming the
/// continuation themselves, since the job may have been cancelled, in which
/// case running it resumes the continuation by throwing.  All that running it
/// does is resume the continuation, which enqueues the awaiting task.  The job's
/// priority is fixed when the continuation is created, and the task may have
/// been escalated since, which is why the runtime tells the scheduler (see
/// `JobCanceller.escalate`).
///
/// Code compiled before split continuations can resume one, because it reads
/// `ResumeContext` at the offset an AsyncTask keeps its own, and the context's
/// `NormalResult`. The inline await and resume also use the context's
/// `Parent`, `ResumeParent`, `ErrorResult` and the type word of its unboxed
/// error. These are the only ABI.  A regular continuation is a task, so the
/// job's kind is enough to tell the two apart.
///
/// AsyncTask isn't standard-layout, so `offsetof` on it warns; we rely on its
/// layout deliberately and assert it below.
#pragma clang diagnostic push
#pragma clang diagnostic ignored "-Winvalid-offsetof"
struct SplitContinuationStorage : public Job {
  /// Points at the ContinuationAsyncContext that follows in this storage.
  AsyncContext * __ptrauth_swift_task_resume_context ResumeContext;

  /// The task awaiting the continuation, recorded at await time so that a
  /// resume-by-context can make it runnable. Null until then, which is also how
  /// we recognize a resume that races ahead of the await.
  AsyncTask *AwaitingTask;

  /// The handler records the wait published.
  SplitContinuationHandlers PublishedHandlers;

  /// Decides, for a continuation that has been scheduled as a job, whether
  /// running the job resumes it normally or by throwing: null until one or the
  /// other happens, then either `fired()` (the job ran first) or the error that
  /// `swift_continuation_cancelScheduled` claimed it with, at +1.
  std::atomic<SwiftError *> Outcome;

  /// Storage for the scheduler of a job that has been scheduled, which is
  /// allocated by `swift_continuation_allocScheduledStorage` and freed by
  /// `swift_continuation_freeScheduledStorage`, or null.
  void *ScheduledStorage;

  /// The value of `Outcome` once the job has run without being cancelled.
  static SwiftError *fired() { return reinterpret_cast<SwiftError *>(1); }

  /// Whether the continuation has been prepared to be run as a job, which it
  /// can only be if its result is empty (a job has no way to supply a value).
  /// We keep it in the job's `Id`, which nothing else uses.
  bool canBeRunAsJob() const { return Id != 0; }
  void setCanBeRunAsJob() { Id = 1; }

  explicit SplitContinuationStorage(JobPriority priority)
      : Job({JobKind::SplitContinuation, priority}, &process,
            jobHeapMetadataPtr, /*captureCurrentVoucher=*/false),
        ResumeContext(nullptr), AwaitingTask(nullptr), PublishedHandlers{},
        Outcome(nullptr), ScheduledStorage(nullptr) {
    Id = 0;
  }

  /// Running the job resumes the continuation: normally, unless it was
  /// cancelled first, in which case by throwing the error it was cancelled
  /// with.
  SWIFT_CC(swiftasync)
  static void process(Job *job) {
    auto *storage = cast<SplitContinuationStorage>(job);
    if (!storage->canBeRunAsJob())
      swift_Concurrency_fatalError(
          0, "a split continuation can only be run as a job if it was "
             "prepared for it, which requires its result to be empty");
    auto *continuation = reinterpret_cast<AsyncTask *>(storage);
    SwiftError *error = storage->Outcome.exchange(fired(),
                                                  std::memory_order_acquire);
    // `fired()` here means that the timer claimed the job first (see
    // swift_job_claimForTimer), which resumes it normally.
    if (error && error != fired())
      swift_continuation_throwingResumeWithError(continuation, error);
    else
      swift_continuation_resume(continuation);
  }

  static bool classof(const Job *job) {
    return job->Flags.getKind() == JobKind::SplitContinuation;
  }
};

static_assert(offsetof(SplitContinuationStorage, ResumeContext) ==
                  offsetof(AsyncTask, ResumeContext),
              "a split continuation must be loadable as if it were a "
              "task, so its ResumeContext must sit at the task's offset");
#pragma clang diagnostic pop

/// The context follows the storage, at the context's alignment.
static constexpr size_t splitContextOffset() {
  return (sizeof(SplitContinuationStorage) + alignof(ContinuationAsyncContext) -
          1) /
         alignof(ContinuationAsyncContext) * alignof(ContinuationAsyncContext);
}

// The compiler allocates these sizes in the frames of clients, so they must not
// grow once shipped.
static_assert(splitContextOffset() + sizeof(ContinuationAsyncContext) <=
                  NumWords_SplitContinuation * sizeof(void *),
              "a split continuation doesn't fit NumWords_SplitContinuation");
static_assert(alignof(ContinuationAsyncContext) <= Alignment_SplitContinuation,
              "a split continuation needs more than "
              "Alignment_SplitContinuation");
static_assert(sizeof(CancellationNotificationStatusRecord) <=
                  NumWords_TaskCancellationHandler * sizeof(void *),
              "a cancellation handler record doesn't fit "
              "NumWords_TaskCancellationHandler");
static_assert(sizeof(EscalationNotificationStatusRecord) <=
                  NumWords_TaskEscalationHandler * sizeof(void *),
              "an escalation handler record doesn't fit "
              "NumWords_TaskEscalationHandler");
static_assert(alignof(CancellationNotificationStatusRecord) <=
                  Alignment_TaskCancellationHandler,
              "a cancellation handler record needs more than "
              "Alignment_TaskCancellationHandler");
static_assert(alignof(EscalationNotificationStatusRecord) <=
                  Alignment_TaskEscalationHandler,
              "an escalation handler record needs more than "
              "Alignment_TaskEscalationHandler");

/// The function and context of a cancellation handler, which the compiler
/// stores in the record buffer before the await.
struct SplitContinuationCancellationHandler {
  void *Header[WordOffset_TaskCancellationHandlerFunction];
  CancellationNotificationStatusRecord::FunctionTypeWithReason
      *__ptrauth_swift_cancellation_notification_with_reason_function Function;
  void *Context;
};

/// The function and context of a priority escalation handler, which the
/// compiler stores in the record buffer before the await.
struct SplitContinuationEscalationHandler {
  void *Header[WordOffset_TaskEscalationHandlerFunction];
  EscalationNotificationStatusRecord::FunctionType
      *__ptrauth_swift_escalation_notification_function Function;
  void *Context;
};

static_assert(offsetof(SplitContinuationCancellationHandler, Function) ==
                  WordOffset_TaskCancellationHandlerFunction * sizeof(void *),
              "the compiler stores the cancellation handler's function at "
              "WordOffset_TaskCancellationHandlerFunction");
static_assert(offsetof(SplitContinuationEscalationHandler, Function) ==
                  WordOffset_TaskEscalationHandlerFunction * sizeof(void *),
              "the compiler stores the escalation handler's function at "
              "WordOffset_TaskEscalationHandlerFunction");
static_assert(offsetof(SplitContinuationCancellationHandler, Context) ==
                  WordOffset_TaskCancellationHandlerContext * sizeof(void *),
              "the compiler stores the cancellation handler's context at "
              "WordOffset_TaskCancellationHandlerContext");
static_assert(offsetof(SplitContinuationEscalationHandler, Context) ==
                  WordOffset_TaskEscalationHandlerContext * sizeof(void *),
              "the compiler stores the escalation handler's context at "
              "WordOffset_TaskEscalationHandlerContext");
static_assert(sizeof(SplitContinuationCancellationHandler) <=
                  NumWords_TaskCancellationHandler * sizeof(void *),
              "the cancellation handler doesn't fit its record buffer");
static_assert(sizeof(SplitContinuationEscalationHandler) <=
                  NumWords_TaskEscalationHandler * sizeof(void *),
              "the escalation handler doesn't fit its record buffer");

/// Whether `continuation` is a split continuation rather than a task.  Either
/// way it is a job, so we can ask it what kind it is.
static bool isSplitContinuation(const void *continuation) {
  return isa<SplitContinuationStorage>(
      reinterpret_cast<const Job *>(continuation));
}

/// The storage a split continuation refers to.
static SplitContinuationStorage *storageOfContinuation(const void *continuation) {
  return reinterpret_cast<SplitContinuationStorage *>(
      const_cast<void *>(continuation));
}

static ContinuationAsyncContext *
contextOfStorage(SplitContinuationStorage *storage) {
  return static_cast<ContinuationAsyncContext *>(storage->ResumeContext);
}

static SplitContinuationStorage *
storageOfContext(ContinuationAsyncContext *context) {
  return reinterpret_cast<SplitContinuationStorage *>(
      reinterpret_cast<char *>(context) - splitContextOffset());
}

} // end anonymous namespace

/// Perform the Pending/Awaited -> Resumed transition and, if a task was
/// awaiting, make it runnable. Mirrors resumeTaskAfterContinuation, but works
/// purely from the context (there is no task->ResumeContext to recover) and
/// tolerates the resume-before-await race where no awaiting task has been
/// recorded yet.
void swift::resumeSplitContinuation(
    ContinuationAsyncContext *context,
    const ContinuationResumingExecutors *resumingExecutors) {
  auto &sync = context->AwaitSynchronization;

  auto status = sync.load(std::memory_order_acquire);
  assert(status != AwaitStatus::Resumed &&
         "continuation was already resumed");

  // Case 1: Pending -- nobody is awaiting yet. Record Resumed and return. A later
  // awaitSplit will observe Resumed and continue inline.  Note that no awaiting
  // task exists in this case, so we must do this *before* touching
  // context->AwaitingTask.
  if (status == AwaitStatus::Pending &&
      sync.compare_exchange_strong(status, AwaitStatus::Resumed,
                                   /*success*/ std::memory_order_release,
                                   /*failure*/ std::memory_order_acquire)) {
    return;
  }

  // Case 2: Awaited -- a task recorded itself at await time and suspended.
  assert(status == AwaitStatus::Awaited &&
         "detected concurrent attempt to resume continuation");

  auto *storage = storageOfContext(context);
  auto task = storage->AwaitingTask;
  assert(task && "awaited split continuation has no awaiting task");

  // Make sure TSan knows that the resume call happens-before the task
  // restarting.
  _swift_tsan_release(static_cast<Job *>(task));

#if SWIFT_CONCURRENCY_TASK_TO_THREAD_MODEL
  assert(context->Cond != nullptr);
  sync.store(AwaitStatus::Resumed, std::memory_order_relaxed);
  context->Cond->signal();
#else
  // Which executor the task resumes on is decided at *await* time, and the
  // resumer learns which executors it is on when it is handed the
  // continuation, which is necessarily earlier. So the two can disagree when
  // the awaiting side has moved isolation, or taken a task executor
  // preference, between being handed the continuation and awaiting it. That is
  // not a misuse: the offered thread simply cannot be used, and the task is
  // enqueued instead.
  makeResumedTaskRunnable(task, context->ResumeToExecutor, resumingExecutors);
#endif /* SWIFT_CONCURRENCY_TASK_TO_THREAD_MODEL */
}


SWIFT_CC(swift)
void swift::swift_continuation_initSplit(SplitContinuation *continuation,
                                         OpaqueValue *result,
                                         OpaqueValue *error,
                                         const Metadata *errorType,
                                         TaskOptionRecord *options) {
  // The compiler allocated the storage and the result and error buffers in the
  // frame of the function that creates the continuation. The buffers have to
  // exist from now on rather than only in the awaiting frame, because a resume
  // can arrive before the await does and needs somewhere to write the value.
  //
  // No options are defined yet. A later runtime can define some, so we ignore
  // the ones we don't know.
  (void)options;
  auto *task = swift_task_getCurrent();
  assert(task && "creating a split continuation outside of a task");

  // The job takes the priority of the task that creates it, which is also
  // the task that will await it.  It doesn't capture a voucher, since the
  // great majority of split continuations are never scheduled as jobs, and the
  // task that is awaiting the continuation carries its own.
  auto *storage = ::new (continuation)
      SplitContinuationStorage(task->getPriority());
  auto *context = reinterpret_cast<ContinuationAsyncContext *>(
      reinterpret_cast<char *>(storage) + splitContextOffset());

  // Initialize the fields we own. We deliberately do *not* run a constructor
  // (the base AsyncContext's Parent/ResumeParent are bound later, at await) and
  // do *not* write any task execution state.
  //
  // A split continuation always expects an unboxed error, so its error type
  // word holds the type of the error and its error slot the buffer for it. It
  // sets no flag bits in AwaitSynchronization: awaitSplit always sets
  // ResumeToExecutor and never forces an executor switch.
  //
  // Platforms where nothing compiled before typed errors can throw a box don't
  // pass the type. An error type with no storage, like an empty struct, has no
  // buffer; the slot then points at itself, which such a type never reads or
  // writes.
  context->ErrorType = errorType ? reinterpret_cast<uintptr_t>(errorType)
                                 : ContinuationUnboxedErrorUnknownType;
  context->ErrorResult = error ? reinterpret_cast<SwiftError *>(error)
                               : reinterpret_cast<SwiftError *>(
                                     &context->ErrorResult);
  context->NormalResult = result;
  // Overwritten by the await.
  context->ResumeToExecutor = SerialExecutorRef::generic();
#if SWIFT_CONCURRENCY_TASK_TO_THREAD_MODEL
  context->Cond = nullptr;
#endif

  // Relaxed is fine: resumption must happen-after this call returns and the
  // continuation is handed to the executor.
  context->Flags = ContinuationAsyncContext::FlagsType();
  context->AwaitSynchronization.store(AwaitStatus::Pending,
                                      std::memory_order_relaxed);

  storage->ResumeContext = context;

  concurrency::trace::task_continuation_init(task, context);
}

/// Remove the records that a wait published from `task`.
static void removeSplitContinuationHandlers(
    AsyncTask *task, SplitContinuationHandlers &published) {
  auto handlers = published;
  published = {};
  TaskStatusRecord *innermost = handlers.innermost();
  TaskStatusRecord *outermost = handlers.outermost();
  if (!innermost)
    return;

  // The task pushed nothing while it was suspended, so the records are
  // usually still the innermost ones and come off in a single update.
  auto status = task->_private()._status().load(std::memory_order_relaxed);
  while (!status.isStatusRecordLocked() &&
         status.getInnermostRecord() == innermost) {
    auto newStatus = status.withInnermostRecord(outermost->getParent());
    if (task->_private()._status().compare_exchange_weak(
            status, newStatus,
            /*success*/ std::memory_order_relaxed,
            /*failure*/ std::memory_order_relaxed)) {
      newStatus.traceStatusChanged(task, status, false);
      return;
    }
  }

  // Someone holds the lock, for example to run a handler. Wait for them.
  if (handlers.Escalation)
    removeStatusRecord(task, handlers.Escalation);
  if (handlers.Cancellation)
    removeStatusRecord(task, handlers.Cancellation);
}

/// The resume function of a task that waits with handlers: removes them before
/// the wait returns.
SWIFT_CC(swiftasync)
static void split_continuation_remove_handlers_resume_adapter(
    SWIFT_ASYNC_CONTEXT AsyncContext *_context) {
  auto *context = static_cast<ContinuationAsyncContext *>(_context);
  removeSplitContinuationHandlers(swift_task_getCurrent(),
                                  storageOfContext(context)->PublishedHandlers);
  return context->ResumeParent(context);
}

SWIFT_CC(swiftasync)
void swift::swift_continuation_awaitSplit(
    SplitContinuation *continuation,
    TaskCancellationHandlerRecord *cancellationRecord,
    TaskEscalationHandlerRecord *escalationRecord) {
  auto *storage =
      reinterpret_cast<SplitContinuationStorage *>(continuation);
  auto *context = contextOfStorage(storage);
  auto task = swift_task_getCurrent();
  assert(task && "awaiting a split continuation without a task");

  // Bind the resume-point to the current task. IRGen has already stored this
  // frame's Parent and ResumeParent into the context immediately before calling
  // us, so (re-)establish the task's resume state to point at them.
  task->ResumeContext = context;
  task->ResumeTask = context->ResumeParent;

  // Record where this task resumes: the executor it is suspending on. This
  // happens here rather than at create, because the task may change isolation
  // in between.
  context->ResumeToExecutor = getCurrentContinuationResumeExecutor();

  // Record ourselves as the awaiting task *before* transitioning to Awaited, so
  // that a racing resume that observes Awaited finds a valid task to enqueue.
  // The store is published by the release CAS below.
  storage->AwaitingTask = task;

  concurrency::trace::task_continuation_await(context);

  auto &sync = context->AwaitSynchronization;

  auto oldStatus = sync.load(std::memory_order_acquire);
  assert((oldStatus == AwaitStatus::Pending ||
          oldStatus == AwaitStatus::Resumed) &&
         "awaiting a corrupt or already-awaited continuation");

  // If the status is already Resumed (resume raced ahead), continue inline
  // without suspending. The handlers don't run, because the wait doesn't
  // suspend.
  if (oldStatus == AwaitStatus::Resumed)
    return context->ResumeParent(context);

  // Build the records of the handlers in the buffers the compiler allocated
  // for them in the waiting frame, around the function and context it stored
  // there. We read them out first, because the record overwrites the buffer.
  CancellationNotificationStatusRecord *cancellation = nullptr;
  if (cancellationRecord) {
    auto *handler =
        reinterpret_cast<SplitContinuationCancellationHandler *>(
            cancellationRecord);
    auto *function = handler->Function;
    auto *functionContext = handler->Context;
    cancellation = ::new (cancellationRecord)
        CancellationNotificationStatusRecord(function, functionContext);
  }
  EscalationNotificationStatusRecord *escalation = nullptr;
  if (escalationRecord) {
    auto *handler =
        reinterpret_cast<SplitContinuationEscalationHandler *>(
            escalationRecord);
    auto *function = handler->Function;
    auto *functionContext = handler->Context;
    escalation = ::new (escalationRecord)
        EscalationNotificationStatusRecord(function, functionContext);
  }
  bool hasHandlers = cancellation || escalation;

  // The handlers run inline for what happened before their records are
  // published: the cancellation handler if the task is already cancelled, and
  // the escalation handler with the current priority. The records are then
  // published.
  //
  // The inline calls don't hold the status record lock. If the task is
  // escalated before its records are published, publishing fails and the
  // escalation handler runs inline again, so it can see `(p, p)` and then
  // `(p, p2)`. This avoids us needing to run the handlers while holding the
  // lock.
  std::optional<JobPriority> reportedPriority;

  auto runHandlersInline = [&] {
    if (cancellation) {
      if (auto reason = getObservedCancellationReason(task)) {
        cancellation->run(*reason);
        // Cancelled is a final state so we don't have to publish a handler
        // record if we already ran the handler.
        cancellation = nullptr;
      }
    }
    if (escalation) {
      auto priority = task->_private()
                          ._status()
                          .load(std::memory_order_relaxed)
                          .getStoredPriority();
      if (!reportedPriority) {
        escalation->run(priority, priority);
        reportedPriority = priority;
      } else if (*reportedPriority != priority) {
        escalation->run(*reportedPriority, priority);
        reportedPriority = priority;
      }
    }
  };

  // Link the records to publish between `above` and the innermost record of
  // `status`, or return false if `status` doesn't match with what the handlers
  // were told. Called inside the status update, so it must not run them.
  auto linkRecords = [&](const ActiveTaskStatus &status,
                         TaskStatusRecord *above) {
    if (cancellation && getObservedCancellationReason(status))
      return false;
    if (escalation && status.getStoredPriority() != *reportedPriority)
      return false;

    TaskStatusRecord *parent = status.getInnermostRecord();
    if (cancellation) {
      cancellation->resetParent(parent);
      parent = cancellation;
    }
    if (escalation) {
      escalation->resetParent(parent);
      parent = escalation;
    }
    if (above)
      above->resetParent(parent);
    return true;
  };

  // Publishing takes the status record lock if the cancellation record is still
  // to be published and the task has a cancellation scope, because a scope can
  // be cancelled concurrently without a change to the task's status.
  auto publishNeedsLock = [&] {
    return cancellation && task->_private()
                               ._status()
                               .load(std::memory_order_relaxed)
                               .hasTaskCancellationScope();
  };

  auto markPublished = [&] {
    storage->PublishedHandlers = {cancellation, escalation};
  };

#if SWIFT_CONCURRENCY_TASK_TO_THREAD_MODEL
  if (hasHandlers) {
    while (true) {
      runHandlersInline();
      TaskStatusRecord *innermost =
          SplitContinuationHandlers{cancellation, escalation}.innermost();
      if (!innermost)
        break;
      // addStatusRecord already made `innermost` the innermost record.
      auto link = [&](ActiveTaskStatus status, ActiveTaskStatus &) {
        return linkRecords(status, nullptr);
      };
      auto status = task->_private()._status().load(std::memory_order_relaxed);
      if (publishNeedsLock()
              ? addStatusRecordWithLock(task, innermost, status, link)
              : addStatusRecord(task, innermost, status, link)) {
        markPublished();
        break;
      }
    }
  }

  do {
  ConditionVariable Cond;
  context->Cond = &Cond;
#else
  // Flag the task as suspended on the continuation. Any handlers are published
  // in the same status update, and removed again when the task resumes.
  if (hasHandlers) {
    while (true) {
      runHandlersInline();
      if (!cancellation && !escalation) {
        task->flagAsSuspendedOnContinuation(context);
        break;
      }
      if (task->flagAsSuspendedOnContinuation(context, publishNeedsLock(),
                                              linkRecords)) {
        markPublished();
        task->ResumeTask = split_continuation_remove_handlers_resume_adapter;
        break;
      }
    }
  } else {
    task->flagAsSuspendedOnContinuation(context);
  }
#endif

  // Try to transition to Awaited.
  bool success =
    sync.compare_exchange_strong(oldStatus, AwaitStatus::Awaited,
                                 /*success*/ std::memory_order_release,
                                 /*failure*/ std::memory_order_acquire);

  if (success) {
#if SWIFT_CONCURRENCY_TASK_TO_THREAD_MODEL
    Cond.lock();
    do {
      Cond.wait();
      oldStatus = sync.load(std::memory_order_relaxed);
    } while (oldStatus != AwaitStatus::Resumed);
    Cond.unlock();
#else
    // Successfully suspended.
    _swift_task_clearCurrent();
    return;
#endif
  }

  // The CAS failed, which (given a strong exchange) means a resume raced and
  // won.
  assert(oldStatus == AwaitStatus::Resumed &&
         "continuation was concurrently corrupted or awaited");

#if SWIFT_CONCURRENCY_TASK_TO_THREAD_MODEL
  } while (false);
#else
  task->resumeRunningAfterFailedSuspend();
#endif

  removeSplitContinuationHandlers(task, storage->PublishedHandlers);
  return context->ResumeParent(context);
}

ContinuationAsyncContext *swift::getSplitContinuationContext(void *continuation) {
  if (!isSplitContinuation(continuation))
    return nullptr;
  return contextOfStorage(storageOfContinuation(continuation));
}

// MARK: - Scheduling a continuation as a job

/// How much storage there is for the scheduler of a continuation that has been
/// prepared to be scheduled: eight words.
///
/// The size is part of the API (see `ExecutorJob.withUnsafeScheduledPrivateData`
/// and `swift_job_getScheduledPrivateData`, which gets it from here), so the
/// code has only this to change; the documentation of that method, and the
/// proposal, say how big it is, and will need to change with it.
static constexpr size_t ScheduledPrivateDataSize = 8 * sizeof(void *);

SWIFT_CC(swift)
void swift::swift_continuation_allocScheduledStorage(
    SplitContinuation *continuation) {
  auto *storage = reinterpret_cast<SplitContinuationStorage *>(continuation);
  assert(!storage->ScheduledStorage && "scheduled storage allocated twice");
  // The storage for the scheduler comes from the task's allocator, and so has
  // to be freed in the reverse order, which is to say before anything that was
  // allocated before it.  The caller, which is the sleeping task, frees it
  // after the wait.
  void *scheduled = swift_task_alloc(ScheduledPrivateDataSize);
  memset(scheduled, 0, ScheduledPrivateDataSize);
  storage->ScheduledStorage = scheduled;
  // Only a continuation that this has been called for can be run as a job, and
  // the caller does so only for one with an empty result.
  storage->setCanBeRunAsJob();
}

SWIFT_CC(swift)
void swift::swift_continuation_freeScheduledStorage(
    SplitContinuation *continuation) {
  auto *storage = reinterpret_cast<SplitContinuationStorage *>(continuation);
  void *scheduled = storage->ScheduledStorage;
  assert(scheduled && "scheduled storage freed without being allocated");
  storage->ScheduledStorage = nullptr;
  swift_task_dealloc(scheduled);
}

SWIFT_CC(swift)
bool swift::swift_continuation_cancelScheduled(SplitContinuation *continuation,
                                               SwiftError *error) {
  auto *storage = reinterpret_cast<SplitContinuationStorage *>(continuation);
  SwiftError *expected = nullptr;
  // Release, so that the job sees the error that it is to throw.
  if (storage->Outcome.compare_exchange_strong(expected, error,
                                               std::memory_order_release,
                                               std::memory_order_relaxed))
    return true;

  // The job has already run, or another cancellation got there first.
  swift_errorRelease(error);
  return false;
}

/// Run a continuation that an executor has given back as a job, which resumes
/// it (throwing the error that `swift_continuation_cancelScheduled` recorded).
extern "C" SWIFT_CC(swift)
void swift_continuation_runCancelled(SplitContinuation *continuation) {
  swift_job_run(reinterpret_cast<Job *>(continuation),
                SerialExecutorRef::generic());
}

/// Called by a scheduler when the timer for a job has fired, before it runs or
/// enqueues the job.  See `ExecutorJob.claimForTimer()`.
extern "C" SWIFT_CC(swift)
bool swift_job_claimForTimer(Job *job) {
  // Only a split continuation has any state to arbitrate with; for any other
  // job it is up to the scheduler to make sure that the timer and
  // cancellation don't both run it.
  if (!SplitContinuationStorage::classof(job))
    return true;

  auto *storage = cast<SplitContinuationStorage>(job);
  SwiftError *expected = nullptr;
  if (storage->Outcome.compare_exchange_strong(
          expected, SplitContinuationStorage::fired(),
          std::memory_order_acq_rel, std::memory_order_acquire))
    return true;

  // Claiming twice is harmless; anything else is a cancellation.
  return expected == SplitContinuationStorage::fired();
}

/// The storage that an executor can use for a continuation that it has been
/// asked to schedule, and its size in bytes: `nullptr` (and a size of zero) if
/// the job is not a split continuation that has been prepared for scheduling,
/// and so doesn't have any.
extern "C" SWIFT_CC(swift)
void *swift_job_getScheduledPrivateData(Job *job, size_t *size) {
  if (!SplitContinuationStorage::classof(job)) {
    *size = 0;
    return nullptr;
  }
  auto *storage = cast<SplitContinuationStorage>(job);
  if (!storage->ScheduledStorage) {
    *size = 0;
    return nullptr;
  }
  *size = ScheduledPrivateDataSize;
  return storage->ScheduledStorage;
}
