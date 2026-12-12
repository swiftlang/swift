//===--- Task.cpp - Task object and management ----------------------------===//
//
// This source file is part of the Swift.org open source project
//
// Copyright (c) 2014 - 2020 Apple Inc. and the Swift project authors
// Licensed under Apache License v2.0 with Runtime Library Exception
//
// See https://swift.org/LICENSE.txt for license information
// See https://swift.org/CONTRIBUTORS.txt for the list of Swift project authors
//
//===----------------------------------------------------------------------===//
//
// Object management routines for asynchronous task objects.
//
//===----------------------------------------------------------------------===//

#ifdef _WIN32
#define WIN32_LEAN_AND_MEAN
#define NOMINMAX
#include <windows.h>
#endif

#include "../CompatibilityOverride/CompatibilityOverride.h"
#include "Debug.h"
#include "Error.h"
#include "ExecutorTracking.h"
#include "TaskGroupPrivate.h"
#include "TaskLocal.h"
#include "TaskPrivate.h"
#include "TaskRegistry.h"
#include "Tracing.h"
#include "swift/ABI/Metadata.h"
#include "swift/ABI/Task.h"
#include "swift/ABI/TaskOptions.h"
#include "swift/Basic/Casting.h"
#include "swift/Basic/Lazy.h"
#include "swift/Runtime/Casting.h"
#include "swift/Runtime/Concurrency.h"
#include "swift/Runtime/Error.h"
#include "swift/Runtime/EnvironmentVariables.h"
#include "swift/Runtime/HeapObject.h"
#include "swift/Runtime/Heap.h"
#include "swift/Threading/Mutex.h"

#if SWIFT_CONCURRENCY_EMBEDDED
#include "SwiftPlatform/Concurrency.h"
#endif
#include <atomic>
#include <cstring>
#include <new>

// <unordered_set> cannot be included at all under -ffreestanding (its own
// header hard-errors), and its only use below (ActiveContinuations) is
// already hosted-only.
#if !SWIFT_CONCURRENCY_EMBEDDED
#include <unordered_set>
#endif

#if SWIFT_CONCURRENCY_ENABLE_DISPATCH
#include <dispatch/dispatch.h>
#endif

#if !defined(_WIN32) && !defined(__wasi__) && __has_include(<dlfcn.h>)
#include <dlfcn.h>
#endif

#if defined(SWIFT_CONCURRENCY_BACK_DEPLOYMENT)
#include <Availability.h>
#include <TargetConditionals.h>
#if TARGET_OS_WATCH
// Bitcode compilation for the watch device precludes defining the following asm
// symbols, so we don't use them... but simulators are okay.
#if TARGET_OS_SIMULATOR
asm("\n .globl _swift_async_extendedFramePointerFlags" \
    "\n _swift_async_extendedFramePointerFlags = 0x0");
#endif
#else
asm("\n .globl _swift_async_extendedFramePointerFlags" \
    "\n _swift_async_extendedFramePointerFlags = 0x0");
#endif
#else
#ifdef __APPLE__
#if __POINTER_WIDTH__ == 64
asm("\n .globl _swift_async_extendedFramePointerFlags" \
    "\n _swift_async_extendedFramePointerFlags = 0x1000000000000000");
#elif __ARM64_ARCH_8_32__
asm("\n .globl _swift_async_extendedFramePointerFlags" \
    "\n _swift_async_extendedFramePointerFlags = 0x10000000");
#else
asm("\n .globl _swift_async_extendedFramePointerFlags" \
    "\n _swift_async_extendedFramePointerFlags = 0x0");
#endif
#endif // __APPLE__
#endif // !defined(SWIFT_CONCURRENCY_BACK_DEPLOYMENT)

using namespace swift;
using AwaitStatus = ContinuationAsyncContext::AwaitStatus;
using FutureFragment = AsyncTask::FutureFragment;
using TaskGroup = swift::TaskGroup;

Metadata swift::TaskAllocatorSlabMetadata;
const void *const swift::_swift_concurrency_debug_asyncTaskSlabMetadata =
    &TaskAllocatorSlabMetadata;

bool swift::_swift_concurrency_debug_supportsPriorityEscalation =
    SWIFT_CONCURRENCY_ENABLE_PRIORITY_ESCALATION;

// ==== AsyncTask state transitions -------------------------------------------

#if SWIFT_CONCURRENCY_ENABLE_PRIORITY_ESCALATION
namespace {
struct ThreadPriorityManager {
  dispatch_thread_override_info_s threadOverrideInfo;
  qos_class_t overrideFloor;
  qos_class_t taskBasePriority;
  swift_dispatch_priority_token_s opaquePriority;

  ThreadPriorityManager(AsyncTask const &task) {
    threadOverrideInfo = swift_dispatch_thread_get_current_override_qos_floor();
    overrideFloor = threadOverrideInfo.override_qos_floor;
    taskBasePriority = (qos_class_t)task._private().BasePriority;
    opaquePriority = {};
  }
  ThreadPriorityManager(ThreadPriorityManager &&) = delete;

  void overrideIfNeeded(JobPriority storedPriority) {
    // If the base priority is not equal to the current override
    // floor then dispqatch may need to apply the base priority
    // to the thread. If the current priority is higher than
    // the override floor, then dispatch may need to apply a
    // self-override. In either case, call into dispatch to do this.
    qos_class_t maxTaskPriority = (qos_class_t)storedPriority;
    if (threadOverrideInfo.can_override &&
        (taskBasePriority != qos_class_self() ||
         maxTaskPriority > overrideFloor)) {
      SWIFT_TASK_DEBUG_LOG(
          "[Override] Self-override thread with oq_floor %#x to match task's "
          "max priority %#x and base priority %#x",
          overrideFloor, maxTaskPriority, taskBasePriority);

      auto previousPriority = swift_dispatch_thread_override_self_with_base(
          maxTaskPriority, taskBasePriority);
      // Dispatch will only return a value if the base priority had to
      // be set which should only happen the first time. Let's make sure
      // that we don't overwrite it and that our assumption is correct.
      if (!opaquePriority.isSet()) {
        opaquePriority = previousPriority;
      }
      overrideFloor = maxTaskPriority;
    }
  }

  void resetIfNeeded() {
    // At this point, we may have run the above update code
    // so we might need to undo setting the base priority
    if (opaquePriority.isSet()) {
      swift_dispatch_thread_reset_override_self(opaquePriority);
      opaquePriority = {0};
    }
  }
};
} // end anonymous namespace
#endif

void AsyncTask::taskRemoveEnqueued() {
  SWIFT_TASK_DEBUG_LOG("Removing enqueued bit from Task %p", this);
  // In theory, we could do plumbing so that this happens as a part of a later
  // CAS when possible (and prevents a single forced CAS fail in some cases).
  if (ActiveTaskStatus::atomicRemoveIntrusivelyLinked(
          _private().StatusStorage)) {
#if SWIFT_CONCURRENCY_ENABLE_PRIORITY_ESCALATION
    // This balances with the retain in swift_task_getSelfOrStealerForEnqueue
    // which happens when adding the first stealer after a direct enqueue.
    // See the comment on HasRetainForIntrusiveLinkage in ActiveTaskStatus.
    swift_release(this);
#endif
  }
}

uint32_t AsyncTask::taskFlagAsRunningWithoutDependency(
    AsyncTask::InvokeFlags invokeFlags) {
#if SWIFT_CONCURRENCY_ENABLE_PRIORITY_ESCALATION
  auto threadPriorityManager = ThreadPriorityManager(*this);
#endif

  auto oldStatus = _private()._status().load(std::memory_order_relaxed);
  assert(!oldStatus.isRunning());
  assert(!oldStatus.isComplete());
  // This function isn't meant to be called if the function has
  // been enqueued onto an executor since the last suspension
  assert(!oldStatus.hasTaskDependency());

  SWIFT_TASK_DEBUG_LOG("%p->taskFlagAsRunningWithoutDependency()", this);
  assert(_private().dependencyRecord == nullptr);

  while (true) {
#if SWIFT_CONCURRENCY_ENABLE_PRIORITY_ESCALATION
    threadPriorityManager.overrideIfNeeded(oldStatus.getStoredPriority());
#endif
    // Set self as executor and remove escalation bit if any - the task's
    // priority escalation has already been reflected on the thread.
    auto newStatus = oldStatus.withRunning(true);
    if (!(invokeFlags & AsyncTask::InvokeFlagsFromStealer)) {
      newStatus = newStatus.withoutIntrusivelyLinked();
    }
    newStatus = newStatus.withoutStoredPriorityEscalation();

    if (_private()._status().compare_exchange_weak(
            oldStatus, newStatus,
            /* success */ std::memory_order_relaxed,
            /* failure */ std::memory_order_relaxed)) {
      newStatus.traceStatusChanged(this, oldStatus, true);
      adoptTaskVoucher(this);
      swift_task_enterThreadLocalContext(
          (char *)&_private().ExclusivityAccessSet[0]);
      break;
    }
  }
#if SWIFT_CONCURRENCY_ENABLE_PRIORITY_ESCALATION
  return threadPriorityManager.opaquePriority.priority;
#else
  return 0;
#endif
}

void AsyncTask::resumeRunningAfterFailedSuspend(
    [[maybe_unused]] InvokeFlags invokeFlags) {

#if SWIFT_CONCURRENCY_ENABLE_PRIORITY_ESCALATION
  // The intention of this function is to only be called in
  // places where the thread is already set up for the correct
  // base priority so we shouldn't need to call resetIfNeeded
  auto threadPriorityManager = ThreadPriorityManager(*this);
  // It shouldn't be possible for newer stealers to have been enqueued but we
  // don't know what the original exclusion value was when this task started
  // running so we can't double check in an assert that it's still accurate
#endif

  auto oldStatus = _private()._status().load(std::memory_order_relaxed);

  assert(!oldStatus.isRunning());
  assert(!oldStatus.isComplete());

  // We asserted above that the exclusion value is correct
  // for oldStatus so the dependency record is correct
  if (!oldStatus.hasTaskDependency()) {
    assert(_private().dependencyRecord == nullptr);
    [[maybe_unused]]
    uint32_t opaque = taskFlagAsRunningWithoutDependency(invokeFlags);
    // In this function, we should always see zero
    assert(opaque == 0);
    return;
  }

  // In this function, the dependency record will always be
  // accurate and is always a dependency on something other than an
  // executor. If it was a dependency on an executor, that would
  // make our assumptions about not racing with stealers invalid
  auto dependencyRecord = _private().dependencyRecord;
  SWIFT_TASK_DEBUG_LOG("[Dependency] %p->resumeRunningAfterFailedSuspend() and "
                       "remove dependencyRecord %p",
                       this, dependencyRecord);
  // We can't directly assert that dependencyRecord->DependencyKind
  // != EnqueuedOnExecutor but that is the expected condition here

  removeStatusRecord(
      this, dependencyRecord, oldStatus,
      [&](ActiveTaskStatus oldStatus, ActiveTaskStatus &newStatus) {
#if SWIFT_CONCURRENCY_ENABLE_PRIORITY_ESCALATION
        threadPriorityManager.overrideIfNeeded(oldStatus.getStoredPriority());
        assert(!threadPriorityManager.opaquePriority.isSet());
#endif
        // Set self as executor and remove escalation bit if any - the task's
        // priority escalation has already been reflected on the thread.
        newStatus = newStatus.withRunning(true);
        newStatus = newStatus.withoutStoredPriorityEscalation();
        newStatus = newStatus.withoutTaskDependency();
      });

  this->destroyTaskDependency(dependencyRecord);

  adoptTaskVoucher(this);
  swift_task_enterThreadLocalContext(
      (char *)&_private().ExclusivityAccessSet[0]);

  return;
}

std::pair<bool, uint32_t>
AsyncTask::tryStartRunning(AsyncTask::ExclusionValue allowedExclusionValue,
                           AsyncTask::InvokeFlags invokeFlags) {
#if SWIFT_CONCURRENCY_ENABLE_PRIORITY_ESCALATION
  auto threadPriorityManager = ThreadPriorityManager(*this);
  SWIFT_TASK_DEBUG_LOG("%p run with flags %x, exclusion value %d", this,
                       invokeFlags, allowedExclusionValue);

  // Stealers are only enabled with priority escalation
  auto oldStatus = _private()._status().load(std::memory_order_relaxed);
  if (oldStatus.getStealerExclusionValue() != allowedExclusionValue) {
    if (!(invokeFlags & AsyncTask::InvokeFlagsFromStealer))
      taskRemoveEnqueued();
    return {false, 0};
  }
#else
  auto oldStatus = _private()._status().load(std::memory_order_relaxed);
#endif

  assert(!oldStatus.isRunning());
  assert(!oldStatus.isComplete());

  // We've already checked that the exclusion value is correct for oldStatus
  // so whether we have a task dependency is correct. If we do not have
  // one, then we haven't been enqueued so no newer stealer can exist
  if (!oldStatus.hasTaskDependency()) {
    assert(_private().dependencyRecord == nullptr);
#if SWIFT_CONCURRENCY_ENABLE_PRIORITY_ESCALATION
    assert(oldStatus.getStealerExclusionValue() == allowedExclusionValue);
#endif
    SWIFT_TASK_DEBUG_LOG(
        "tryStartRunning succeeds for %p with no dependency record", this);
    return {true, taskFlagAsRunningWithoutDependency(invokeFlags)};
  }

  // In this case, we were enqueued so we may
  // race with a stealer and have to bail out

  // The dependency record could be invalid here. If the exclusion value
  // is allowed, then it will be valid and there will be no races. Thus,
  // we can't even assert that the record isn't null here (because this
  // value isn't atomic, if it was, we could bail out early if it was null).
  auto dependencyRecord = _private().dependencyRecord;
  SWIFT_TASK_DEBUG_LOG("[Dependency] %p->tryStartRunning() and "
                       "remove dependencyRecord %p",
                       this, dependencyRecord);

  if (!removeStatusRecordIf(
          this, dependencyRecord, oldStatus,
          [&](ActiveTaskStatus oldStatus, ActiveTaskStatus &newStatus) {
#if SWIFT_CONCURRENCY_ENABLE_PRIORITY_ESCALATION
            threadPriorityManager.overrideIfNeeded(
                oldStatus.getStoredPriority());
#endif
            // Set self as executor and remove escalation bit if any - the
            // task's priority escalation has already been reflected on the
            // thread.
            newStatus = newStatus.withRunning(true);
            newStatus = newStatus.withoutStoredPriorityEscalation();
            newStatus = newStatus.withoutTaskDependency();
#if SWIFT_CONCURRENCY_ENABLE_PRIORITY_ESCALATION
            if (oldStatus.hasActiveStealers()) {
              newStatus = newStatus.withNextStealerExclusionValue();
            }
            newStatus = newStatus.withoutActiveStealers();
#endif
          },
          [&](ActiveTaskStatus toCheck) {
#if SWIFT_CONCURRENCY_ENABLE_PRIORITY_ESCALATION
            return toCheck.getStealerExclusionValue() == allowedExclusionValue;
#else
            return true;
#endif
          })) {
    // Status record not removed
#if SWIFT_CONCURRENCY_ENABLE_PRIORITY_ESCALATION
    threadPriorityManager.resetIfNeeded();
#endif
    if (!(invokeFlags & AsyncTask::InvokeFlagsFromStealer)) {
      taskRemoveEnqueued();
    }
    SWIFT_TASK_DEBUG_LOG("tryStartRunning fails for %p on record removal",
                         this);
    return {false, 0};
  }

  // Because we got here, we did not bail out early. Thus, the exclusion
  // value is allowed meaning that the dependencyRecord that we
  // obtained is correct and has been removed and may now be destroyed
  this->destroyTaskDependency(dependencyRecord);

  adoptTaskVoucher(this);
  swift_task_enterThreadLocalContext(
      (char *)&_private().ExclusivityAccessSet[0]);

  if (!(invokeFlags & AsyncTask::InvokeFlagsFromStealer)) {
    taskRemoveEnqueued();
  }
  SWIFT_TASK_DEBUG_LOG("tryStartRunning succeeds for %p", this);
#if SWIFT_CONCURRENCY_ENABLE_PRIORITY_ESCALATION
  return {true, threadPriorityManager.opaquePriority.priority};
#else
  return {true, 0};
#endif
}

Job *swift::swift_task_getSelfOrStealerForEnqueue(AsyncTask *task,
                                                  EnqueueFlags flags) {
#if SWIFT_CONCURRENCY_ENABLE_PRIORITY_ESCALATION
  // Assertions / Logging, these initial values need not have
  // strong synchronization with other callers as it is for
  // debug purposes only. They will be set again in the CAS loop
  SWIFT_TASK_DEBUG_LOG("Starting enqueue for %p", (void *)task);
  auto oldStatus = task->_private()._status().load(std::memory_order_relaxed);
  auto needsStealer = oldStatus.isDirectlyEnqueued();
  auto isAsyncLet = task->Flags.task_isAsyncLetTask();
  if (isAsyncLet) {
    // Async let Tasks are allocated on the async stack of their parent task,
    // so their Task objects can't outlive the scope of their let binding. Task
    // Stealers can allow the Task to finish while the Task object itself is
    // still enqueued somewhere. When the async let Task finishes, its parent
    // may leave the scope of the let binding, freeing the memory that is still
    // in use by the Task object being enqueued. We don't want to delay waking
    // up the parent Task an exiting the async let's scope until all these extra
    // references resolve themselves either. For now, just don't ever enqueue
    // task stealers for async let tasks, even though this means we can still
    // have priority inversions when they're enqueued. Thus, if we are on the
    // escalation path, return nullptr so the caller skips the enqueue entirely.
    if (flags & EnqueueFlagsForEscalation) {
      SWIFT_TASK_DEBUG_LOG(
          "AsyncLet Task %p, skipping stealer enqueue from escalate", task);
      return nullptr;
    }
    // Assert that we didn't get into a situation where we needed a stealer
    assert(!needsStealer);
  }
  SWIFT_TASK_DEBUG_LOG("needsStealer: %d", needsStealer);

  auto needsExtraRetain = false;
  // CAS loop to determine if the behaviour of this function
  // will be to use a stealer object or to enqueue the Task
  // directly. This synchronizes with concurrent callers
  ActiveTaskStatus newStatus = oldStatus;
  do {
    newStatus = oldStatus;
    if (!oldStatus.isDirectlyEnqueued()) {
      newStatus = newStatus.withIntrusivelyLinked();
      needsStealer = false;
    } else {
      needsStealer = true;
      newStatus = newStatus.withRetainForIntrusiveLinkage();
      if (!oldStatus.hasRetainForIntrusiveLinkage()) {
        needsExtraRetain = true;
      } else {
        needsExtraRetain = false;
      }
    }

    if (flags & EnqueueFlagsForEscalation) {
      newStatus = newStatus.withActiveStealers();
    }

    SWIFT_TASK_DEBUG_LOG(
        "Needs to update based on %d || %d. Needs stealer %d. Exclusion value "
        "is %d. Setting active stealers from %d to %d",
        flags, !oldStatus.isDirectlyEnqueued(), needsStealer,
        newStatus.getStealerExclusionValue(), oldStatus.hasActiveStealers(),
        newStatus.hasActiveStealers());
    // This can always be relaxed because it only needs to be read
    // either by a thread synchronizing with the status lock or someone
    // reading the stealer which we will later publish on this thread.
  } while ((newStatus != oldStatus) &&
           !task->_private()._status().compare_exchange_weak(
               oldStatus, newStatus,
               /*success*/ std::memory_order_relaxed,
               /*failure*/ std::memory_order_relaxed));

  SWIFT_TASK_DEBUG_LOG("Update value: %d, needsStealer: %d", flags,
                       needsStealer);

  if (needsStealer) {
    if (needsExtraRetain) {
      // This balances with the release in taskRemoveEnqueued since
      // enqueuing a stealer means that the direct enqueue may live
      // after the Task completes. We only add a retain the first
      // time we add a stealer and decrement it once the intrusive
      // linkage is dequeued and observes that this bit was set.
      swift_retain(task);
    }

    auto *stealer = swift_cxx_newObject<AsyncTaskStealer>(
        task, static_cast<JobPriority>(newStatus.getStoredPriority()),
        newStatus.getStealerExclusionValue());
    SWIFT_TASK_DEBUG_LOG(
        "Enqueuing stealer %p at priority %#x with exclusion value %d",
        (void *)stealer, newStatus.getStoredPriority(),
        stealer->ExclusionValue);
    return stealer;
  } else {
    // Enqueuing the Task's Job directly
    // Update the priority in the Task's Job
    task->Flags.setPriority(newStatus.getStoredPriority());
    concurrency::trace::task_flags_changed(
        task, static_cast<uint8_t>(task->Flags.getPriority()),
        task->Flags.task_isChildTask(), task->Flags.task_isFuture(),
        task->Flags.task_isGroupChildTask(), task->Flags.task_isAsyncLetTask());
    // Update the exclusion value represented by the Task's Job
    task->_private().LocalStealerExclusionValue =
        newStatus.getStealerExclusionValue();
    return task;
  }
#else
  auto status = task->_private()._status().load(std::memory_order_relaxed);
  task->Flags.setPriority(status.getStoredPriority());
  concurrency::trace::task_flags_changed(
      task, static_cast<uint8_t>(task->Flags.getPriority()),
      task->Flags.task_isChildTask(), task->Flags.task_isFuture(),
      task->Flags.task_isGroupChildTask(), task->Flags.task_isAsyncLetTask());
  return task;
#endif
}

/// TODO (rokhinip): We need the handoff of the thread to the next executor to
/// be done while the current thread still holds the voucher and the priority
/// from the task. Otherwise, if we reset the voucher and priority escalation
/// too early, the thread may be preempted immediately before we can finish the
/// enqueue of the high priority task to the next location. We will then have a
/// priority inversion of waiting for a low priority thread to enqueue a high
/// priority task.
///
/// In order to do this correctly, we need enqueue-ing of a task to the next
/// executor, to have a "hand-over-hand locking" type of behaviour - until the
/// enqueue completes to the new location, the original thread does not let go
/// of the task and the execution properties of the task. This involves
/// rethinking some of the enqueue logic and being able to handle races of a new
/// thread expecting to execute an enqueued task, while the task is still held
/// onto by the original enqueueing thread.
///
/// rdar://88366470 (Direct handoff behaviour when tasks switch executors)
void AsyncTask::flagAsAndEnqueueOnExecutor(SerialExecutorRef newExecutor) {
#if SWIFT_CONCURRENCY_TASK_TO_THREAD_MODEL
  assert(false && "Should not enqueue any tasks to execute in task-to-thread model");
#else /* SWIFT_CONCURRENCY_TASK_TO_THREAD_MODEL */
  swift_task_enqueue(flagAsEnqueuedOnExecutor(newExecutor), newExecutor);
#endif /* SWIFT_CONCURRENCY_TASK_TO_THREAD_MODEL */
}

Job *AsyncTask::flagAsEnqueuedOnExecutor(SerialExecutorRef newExecutor) {
#if SWIFT_CONCURRENCY_TASK_TO_THREAD_MODEL
  assert(false && "Should not enqueue any tasks to execute in task-to-thread model");
  return nullptr;
#else /* SWIFT_CONCURRENCY_TASK_TO_THREAD_MODEL */
  // swift_task_escalate increases the priority in the ActiveTaskStatus
  // without taking the Task Status Lock only while the task has no records.
  // Otherwise it takes the lock, then increases the priority and iterates the
  // dependency records. So we need to take the lock, add or modify the
  // dependency record, and decide (under the lock) which Job to enqueue
  // and at what priority. The actual swift_task_enqueue is then done AFTER
  // releasing the lock. It has to be that way because the Task Status
  // Lock is a hybrid lock and clears its "is-locked" bit before releasing
  // the underlying mutex. If we enqueued under the lock, another thread
  // could pick up the Task, run it to completion, and start disposing
  // it during that window, leaving us operating on a freed task. See
  // the doc block on swift_task_getSelfOrStealerForEnqueue for details.

  // This is the Job that we will be enqueuing at the end of the function.
  Job *job = nullptr;

  // First, check which transition we are making thus
  // determining if we are updating or adding a dependency record
  auto oldStatus = _private()._status().load(std::memory_order_relaxed);
  if (!oldStatus.isRunning() && oldStatus.hasTaskDependency()) {
    // Task went from suspended --> enqueued and has a previous dependency
    // record. Update it to indicate the executor we are now suspended on
    TaskDependencyStatusRecord *dependencyRecord = _private().dependencyRecord;
    assert(dependencyRecord != nullptr);

    SWIFT_TASK_DEBUG_LOG("[Dependency] %p->flagAsAndEnqueueOnExecutor() and update dependencyRecord %p",
      this, dependencyRecord);

    updateStatusRecord(
        this, dependencyRecord,
        [&](ActiveTaskStatus lockedStatus) {
          // Update dependency record to the new dependency
          dependencyRecord->updateDependencyToEnqueuedOn(newExecutor);

          // Even though we are not in the "enqueue stealer" path, this may
          // still hand back a stealer to enqueue because we may have previously
          // run from a stealer and the original Task is still enqueued.
          job = swift_task_getSelfOrStealerForEnqueue(this, EnqueueFlagsRegular);
        },
        oldStatus,
        [&](ActiveTaskStatus unused, ActiveTaskStatus &newStatus) {
          // Remove escalation bits + set enqueued bit
          newStatus = newStatus.withoutStoredPriorityEscalation();
#if !SWIFT_CONCURRENCY_ENABLE_PRIORITY_ESCALATION
          newStatus = newStatus.withIntrusivelyLinked();
#endif
          assert(newStatus.hasTaskDependency());
        });
  } else {
    // 2 subcases:
    // * Task went from running on this thread --> enqueued on executor
    // * Task went from suspended to enqueued on this executor and has no
    // dependency record (Eg. newly created)
    assert(_private().dependencyRecord == nullptr);

    // Allocate a new dependency record since we don't have one
    void *allocation = _swift_task_alloc_specific(this, sizeof(class TaskDependencyStatusRecord));
    TaskDependencyStatusRecord *dependencyRecord = _private().dependencyRecord =
        ::new (allocation) TaskDependencyStatusRecord(newExecutor);
    SWIFT_TASK_DEBUG_LOG("[Dependency] %p->flagAsAndEnqueueOnExecutor() with dependencyRecord %p", this,
      dependencyRecord);

    withStatusRecordLock(this, oldStatus, [&](ActiveTaskStatus lockedStatus) {
      addStatusRecord(
          this, dependencyRecord, oldStatus,
          [&](ActiveTaskStatus unused, ActiveTaskStatus &newStatus) {
            newStatus = newStatus.withRunning(false);
            newStatus = newStatus.withoutStoredPriorityEscalation();
            newStatus = newStatus.withTaskDependency();
#if !SWIFT_CONCURRENCY_ENABLE_PRIORITY_ESCALATION
            newStatus = newStatus.withIntrusivelyLinked();
#endif
            return true;
          });

      if (oldStatus.isRunning()) {
#if SWIFT_CONCURRENCY_ENABLE_PRIORITY_ESCALATION
        // The thread was previously running the task, now that we aren't and
        // we've successfully escalated the thing the task is waiting on. We
        // need to remove any task escalation on the thread as a result of the
        // task.
        if (oldStatus.isStoredPriorityEscalated()) {
          SWIFT_TASK_DEBUG_LOG(
              "[Override] Reset override %#x on thread from task %p",
              oldStatus.getStoredPriority(), this);
          swift_dispatch_lock_override_end(
              (qos_class_t)oldStatus.getStoredPriority());
        }
#endif /* SWIFT_CONCURRENCY_ENABLE_PRIORITY_ESCALATION */
        swift_task_exitThreadLocalContext(
            (char *)&_private().ExclusivityAccessSet[0]);
        restoreTaskVoucher(this);
      }

      // Even though we are not in the "enqueue stealer" path, this may
      // still hand back a stealer to enqueue because we may have previously
      // run from a stealer and the original Task is still enqueued.
      job = swift_task_getSelfOrStealerForEnqueue(this, EnqueueFlagsRegular);
    });
  }
  assert(job && "Should have populated a Job to enqueue in one of the branches");
  return job;
#endif /* SWIFT_CONCURRENCY_TASK_TO_THREAD_MODEL */
}

// Always and only called by the task on itself. Publishes the records that
// `linkRecords` links below `dependencyStatusRecord` in the same status update,
// and doesn't suspend if `linkRecords` returns false.
static bool flagTaskAsSuspended(
    AsyncTask *task, TaskDependencyStatusRecord *dependencyStatusRecord,
    bool withLock,
    llvm::function_ref<bool(const ActiveTaskStatus &, TaskStatusRecord *)>
        linkRecords) {
  SWIFT_TASK_DEBUG_LOG("[Dependency] %p->flagAsSuspended() with dependencyRecord %p", task,
                  dependencyStatusRecord);
  assert(dependencyStatusRecord != NULL);

  auto oldStatus = task->_private()._status().load(std::memory_order_relaxed);
  // We can only be suspended if we were previously running. See state
  // transitions listed out in Task.h
  assert(oldStatus.isRunning());

  auto suspend = [&](ActiveTaskStatus status, ActiveTaskStatus &newStatus) {
    if (linkRecords && !linkRecords(status, dependencyStatusRecord))
      return false;

    newStatus = newStatus.withRunning(false);
    newStatus = newStatus.withoutStoredPriorityEscalation();
    newStatus = newStatus.withTaskDependency();

    // Escalate the thing we are dependent on to have the max priority that we
    // see at the time of publishing the record. If there is another concurrent
    // escalator of the task, we will still converge since escalation is a
    // maxing function and the other escalator will end up escalating the
    // dependency record we publish here.
    //
    // Note that we have to do this escalation while adding the status record
    // and not after - we are not guaranteed to be able to have a valid
    // reference to the dependencyStatusRecord or its contents, once we have
    // published it in the ActiveTaskStatus since someone else could
    // concurrently made us runnable.
    dependencyStatusRecord->performEscalationAction(
        task, status.getStoredPriority(), newStatus.getStoredPriority());

    // Keep the status the record is published in for the override below.
    oldStatus = status;
    return true;
  };
  bool added =
      withLock ? addStatusRecordWithLock(task, dependencyStatusRecord,
                                         oldStatus, suspend)
               : addStatusRecord(task, dependencyStatusRecord, oldStatus,
                                 suspend);
  if (!added)
    return false;

#if SWIFT_CONCURRENCY_ENABLE_PRIORITY_ESCALATION
  // Successfully dropped task drain lock, make sure to remove override on
  // thread due to task
  if (oldStatus.isStoredPriorityEscalated()) {
     SWIFT_TASK_DEBUG_LOG("[Override] Reset override %#x on thread from task %p",
       oldStatus.getStoredPriority(), task);
     swift_dispatch_lock_override_end((qos_class_t) oldStatus.getStoredPriority());
  }
#endif

  swift_task_exitThreadLocalContext(
      (char *)&task->_private().ExclusivityAccessSet[0]);
  restoreTaskVoucher(task);
  return true;
}

void AsyncTask::flagAsSuspended(TaskDependencyStatusRecord *dependencyStatusRecord) {
  [[maybe_unused]] bool suspended =
      flagTaskAsSuspended(this, dependencyStatusRecord, /*withLock=*/false,
                          /*linkRecords=*/nullptr);
  assert(suspended);
}

void AsyncTask::destroyTaskDependency(TaskDependencyStatusRecord *dependencyRecord) {
  assert(_private().dependencyRecord == dependencyRecord);
  _swift_task_dealloc_specific(this, dependencyRecord);

  _private().dependencyRecord = nullptr;
}

AsyncTask *AsyncTask::getNextWaitingTask() {
#ifndef NDEBUG
  auto status = _private()._status().load(std::memory_order_relaxed);
  assert(status.hasTaskDependency());
#endif
  auto *dependency = _private().dependencyRecord;
  assert(dependency != nullptr);
  return dependency->getNextWaitingTask();
}

void AsyncTask::setNextWaitingTask(AsyncTask *task) {
#ifndef NDEBUG
  auto status = _private()._status().load(std::memory_order_relaxed);
  assert(status.hasTaskDependency());
#endif
  auto *dependency = _private().dependencyRecord;
  assert(dependency != nullptr);
  dependency->setNextWaitingTask(task);
}

// this -> task which is suspending
// Input task -> task we are waiting on
void AsyncTask::flagAsSuspendedOnTask(AsyncTask *task) {
  assert(_private().dependencyRecord == nullptr);

  void *allocation = _swift_task_alloc_specific(this, sizeof(class TaskDependencyStatusRecord));
  auto record = ::new (allocation) TaskDependencyStatusRecord(task);
  SWIFT_TASK_DEBUG_LOG("[Dependency] Create a dependencyRecord %p for dependency on task %p", allocation, task);
  _private().dependencyRecord = record;

  this->flagAsSuspended(record);
}

void AsyncTask::flagAsSuspendedOnContinuation(ContinuationAsyncContext *context) {
  [[maybe_unused]] bool suspended = flagAsSuspendedOnContinuation(
      context, /*withLock=*/false, /*linkRecords=*/nullptr);
  assert(suspended);
}

bool AsyncTask::flagAsSuspendedOnContinuation(
    ContinuationAsyncContext *context, bool withLock,
    llvm::function_ref<bool(const ActiveTaskStatus &, TaskStatusRecord *)>
        linkRecords) {
  assert(_private().dependencyRecord == nullptr);

  void *allocation = _swift_task_alloc_specific(this, sizeof(class TaskDependencyStatusRecord));
  auto record = ::new (allocation) TaskDependencyStatusRecord(context);
  SWIFT_TASK_DEBUG_LOG("[Dependency] Create a dependencyRecord %p for dependency on continuation %p", allocation, context);
  _private().dependencyRecord = record;

  if (flagTaskAsSuspended(this, record, withLock, linkRecords))
    return true;
  destroyTaskDependency(record);
  return false;
}

void AsyncTask::flagAsSuspendedOnTaskGroup(TaskGroup *taskGroup) {
  assert(_private().dependencyRecord == nullptr);

  void *allocation = _swift_task_alloc_specific(this, sizeof(class TaskDependencyStatusRecord));
  auto record = ::new (allocation) TaskDependencyStatusRecord(taskGroup);
  SWIFT_TASK_DEBUG_LOG("[Dependency] Create a dependencyRecord %p for dependency on taskGroup %p", allocation, taskGroup);
  _private().dependencyRecord = record;

  this->flagAsSuspended(record);
}

void AsyncTask::PrivateStorage::complete(AsyncTask *task) {
  // If during task creation we created a any Initial* records, destroy them.
  //
  // Initial records are task-local allocated, so we must do so specifically
  // here, before the task-local storage elements are destroyed; in order to
  // respect stack-discipline of the task-local allocator.
  {
    if (task->hasInitialTaskExecutorPreferenceRecord()) {
      task->dropInitialTaskExecutorPreferenceRecord();
    }
    // The task name lives in the tail-allocated NameFragment slot now,
    // not on the status-record chain — there is no record to drop here.
  }

  // Drain unlock the task and remove any overrides on thread as a
  // result of the task
  auto oldStatus = task->_private()._status().load(std::memory_order_relaxed);
  while (true) {
    #ifndef NDEBUG
    assert(oldStatus.getInnermostRecord() == NULL &&
           "Status records should have been removed by this time!");
    #endif
    assert(oldStatus.isRunning());

    // Remove drainer, enqueued and override bit if any
    auto newStatus = oldStatus.withRunning(false);
    newStatus = newStatus.withoutStoredPriorityEscalation();
    newStatus = newStatus.withComplete();

    // This can fail since the task can still get concurrently cancelled or
    // escalated.
    if (task->_private()._status().compare_exchange_weak(oldStatus, newStatus,
            /* success */ std::memory_order_relaxed,
            /* failure */ std::memory_order_relaxed)) {
#if SWIFT_CONCURRENCY_ENABLE_PRIORITY_ESCALATION
      if (oldStatus.isStoredPriorityEscalated()) {
        SWIFT_TASK_DEBUG_LOG("[Override] Reset override %#x on thread from task %p", oldStatus.getStoredPriority(), this);
        swift_dispatch_lock_override_end((qos_class_t) oldStatus.getStoredPriority());
      }
#endif
      break;
    }
  }

  _swift_tsan_release(task);

  // Destroy and deallocate any remaining task local items since the task is
  // completed. We need to do this before we destroy the task local
  // deallocator.
  Local.destroy(task);

  // Task is completed, it can no longer have a dependency.
  assert(dependencyRecord == nullptr);

  // Don't destroy the task private storage as a whole since others who have
  // a reference to the task might still need to access the ActiveTaskStatus.
  // It is destroyed when task is destroyed.
}

bool AsyncTask::isTaskCancelled() const {
  auto status = _private()._status().load(std::memory_order_relaxed);
  return status.isTaskCancelled();
}

bool AsyncTask::isCancelledInCurrentContext() const {
  return getCancellationReasonInCurrentContext().has_value();
}

std::optional<size_t> AsyncTask::getCancellationReasonInCurrentContext() const {
  // Only the task itself can observe its shields and scopes. For any other
  // caller they describe an unrelated point of execution and might be popped
  // concurrently, so it observes the cancellation of the task itself, like
  // `swift_task_is_cancelled_flag_TaskOnly`.
  if (this != swift_task_getCurrent()) {
    auto status = _private()._status().load(std::memory_order_relaxed);
    if (status.isTaskCancelled())
      return status.getCancellationReason();
    return std::nullopt;
  }
  return getObservedCancellationReason(const_cast<AsyncTask *>(this));
}

void FutureFragment::destroy() {
  auto queueHead = waitQueue.load(std::memory_order_acquire);
  switch (queueHead.getStatus()) {
  case Status::Executing:
    swift_unreachable("destroying a task that never completed");

  case Status::Success:
    resultType.vw_destroy(getStoragePtr());
    break;

  case Status::Error:
    swift_errorRelease(getError());
    break;
  }
}

FutureFragment::Status AsyncTask::waitFuture(AsyncTask *waitingTask,
                                             AsyncContext *waitingTaskContext,
                                             TaskContinuationFunction *resumeFn,
                                             AsyncContext *callerContext,
                                             OpaqueValue *result) {
  using Status = FutureFragment::Status;
  using WaitQueueItem = FutureFragment::WaitQueueItem;

  assert(isFuture());
  auto fragment = futureFragment();

  // NOTE: this acquire synchronizes with `completeFuture`.
  auto queueHead = fragment->waitQueue.load(std::memory_order_acquire);
  bool suspendedWaiter = false;
  while (true) {
    switch (queueHead.getStatus()) {
    case Status::Error:
    case Status::Success:
      SWIFT_TASK_DEBUG_LOG("task %p waiting on task %p, completed immediately",
                           waitingTask, this);
      _swift_tsan_acquire(static_cast<Job *>(this));
      if (suspendedWaiter) {
        waitingTask->resumeRunningAfterFailedSuspend();
      }
      // The task is done; we don't need to wait.
      return queueHead.getStatus();

    case Status::Executing:
      SWIFT_TASK_DEBUG_LOG("task %p waiting on task %p, going to sleep",
                           waitingTask, this);
      _swift_tsan_release(static_cast<Job *>(waitingTask));
      concurrency::trace::task_wait(
          waitingTask, this, static_cast<uintptr_t>(queueHead.getStatus()));
      // Task is not complete. We'll need to add ourselves to the queue.
      break;
    }

    if (!suspendedWaiter) {
      suspendedWaiter = true;
      auto context =
          reinterpret_cast<TaskFutureWaitAsyncContext *>(waitingTaskContext);
      context->errorResult = nullptr;
      context->successResultPointer = result;
      context->ResumeParent = resumeFn;
      context->Parent = callerContext;
      waitingTask->flagAsSuspendedOnTask(this);
    }

#if SWIFT_CONCURRENCY_TASK_TO_THREAD_MODEL
    // In the task to thread model, we will execute the task that we are waiting
    // on, on the current thread itself. As a result, do not bother adding the
    // waitingTask to any thread queue. Instead, we will clear the old task, run
    // the new one and then reattempt to continue running the old task

    auto oldTask = _swift_task_clearCurrent();
    assert(oldTask == waitingTask);

    SWIFT_TASK_DEBUG_LOG("[RunInline] Switching away from running %p to now running %p", oldTask, this);
    // Run the new task on the same thread now - this should run the new task to
    // completion. All swift tasks in task-to-thread model run on generic
    // executor
    swift_job_run(this, SerialExecutorRef::generic());

    SWIFT_TASK_DEBUG_LOG("[RunInline] Switching back from running %p to now running %p", this, oldTask);

    // We now are back in the context of the waiting task and need to reevaluate
    // our state
    _swift_task_setCurrent(oldTask);
    queueHead = fragment->waitQueue.load(std::memory_order_acquire);
    continue;
#else
    // Put the waiting task at the beginning of the wait queue.
    // NOTE: this acquire-release synchronizes with `completeFuture`.
    auto nextWaitingTask = queueHead.getTask(&fragment->waitQueue);
    waitingTask->setNextWaitingTask(nextWaitingTask);
    auto newQueueHead = WaitQueueItem::get(Status::Executing, waitingTask,
                                           &fragment->waitQueue);
    if (fragment->waitQueue.compare_exchange_weak(
            queueHead, newQueueHead,
            /*success*/ std::memory_order_release,
            /*failure*/ std::memory_order_acquire)) {

      _swift_task_clearCurrent();
      SWIFT_TASK_DEBUG_LOG("Task %p added to wait queue of Task %p. Next Task "
                           "in the queue is %p",
                           waitingTask, this, nextWaitingTask);
      return FutureFragment::Status::Executing;
    }
#endif /* SWIFT_CONCURRENCY_TASK_TO_THREAD_MODEL */
  }
}

// Implemented in Swift because we need to obtain the user-defined flags on the executor ref.
//
// We could inline this with effort, though.
#pragma clang diagnostic push
#pragma clang diagnostic ignored "-Wreturn-type-c-linkage"
extern "C" SWIFT_CC(swift)
TaskExecutorRef _task_taskExecutor_getTaskExecutorRef(
    HeapObject *executor, const Metadata *selfType,
    const TaskExecutorWitnessTable *wtable);
#pragma clang diagnostic pop

TaskExecutorRef
InitialTaskExecutorOwnedPreferenceTaskOptionRecord::getExecutorRefFromUnownedTaskExecutor() const {
  if (!Identity) return TaskExecutorRef::undefined();

  TaskExecutorRef executorRef = _task_taskExecutor_getTaskExecutorRef(
      Identity,
      /*selfType=*/swift_getObjectType(Identity),
      /*wtable=*/WitnessTable);
    return executorRef;
}

void NullaryContinuationJob::process(Job *_job) {
  auto *job = cast<NullaryContinuationJob>(_job);

  auto *continuation = job->Continuation;

  swift_cxx_deleteObject(job);

  auto *context =
    static_cast<ContinuationAsyncContext*>(continuation->ResumeContext);

  context->setErrorResult(nullptr);
  swift_continuation_resume(continuation);
}

void AsyncTask::completeFuture(AsyncContext *context) {
  using Status = FutureFragment::Status;
  using WaitQueueItem = FutureFragment::WaitQueueItem;
  SWIFT_TASK_DEBUG_LOG("complete future = %p", this);
  assert(isFuture());
  auto fragment = futureFragment();

  // If an error was thrown, save it in the future fragment.
  auto asyncContextPrefix = reinterpret_cast<FutureAsyncContextPrefix *>(
      reinterpret_cast<char *>(context) - sizeof(FutureAsyncContextPrefix));
  bool hadErrorResult = false;
  auto errorObject = asyncContextPrefix->errorResult;
  fragment->getError() = errorObject;
  if (errorObject) {
    hadErrorResult = true;
  }

  _swift_tsan_release(static_cast<Job *>(this));

  // If this is task group child, notify the parent group about the completion.
  if (hasGroupChildFragment()) {
    // then we must offer into the parent group that we completed,
    // so it may `next()` poll completed child tasks in completion order.
    auto group = groupChildFragment()->getGroup();
    group->offer(this, context);
  }

  // Update the status to signal completion.
  auto newQueueHead =
      WaitQueueItem::get(hadErrorResult ? Status::Error : Status::Success,
                         nullptr, &fragment->waitQueue);

  // NOTE: this acquire-release synchronizes with `waitFuture`.
  auto queueHead = fragment->waitQueue.exchange(
      newQueueHead, std::memory_order_acq_rel);
  assert(queueHead.getStatus() == Status::Executing);

  // Once we signal completion, an async let task may be destroyed. We must not
  // access `this` after this point in that case.

  // Schedule every waiting task on the executor.
  auto waitingTask = queueHead.getTask(&fragment->waitQueue);

  if (!waitingTask) {
    SWIFT_TASK_DEBUG_LOG("task %p had no waiting tasks", this);
  } else {
#if SWIFT_CONCURRENCY_TASK_TO_THREAD_MODEL
    assert(false && "Task should have no waiters in task-to-thread model");
#endif
  }

  while (waitingTask) {
    // Find the next waiting task before we invalidate it by resuming
    // the task.
    auto nextWaitingTask = waitingTask->getNextWaitingTask();

    SWIFT_TASK_DEBUG_LOG("waking task %p from future of task %p", waitingTask,
                         this);

    // Fill in the return context.
    auto waitingContext =
      static_cast<TaskFutureWaitAsyncContext *>(waitingTask->ResumeContext);
    if (hadErrorResult) {
      waitingContext->fillWithError(fragment);
    } else {
      waitingContext->fillWithSuccess(fragment);
    }

    _swift_tsan_acquire(static_cast<Job *>(waitingTask));

    concurrency::trace::task_resume(waitingTask);

    // Enqueue the waiter on the global executor.
    // TODO: allow waiters to fill in a suggested executor
    waitingTask->flagAsAndEnqueueOnExecutor(SerialExecutorRef::generic());

    // Move to the next task.
    waitingTask = nextWaitingTask;
  }
}

SWIFT_CC(swift)
static void destroyJob(SWIFT_CONTEXT HeapObject *obj) {
  assert(false && "A non-task job should never be destroyed as heap metadata.");
}

AsyncTask::~AsyncTask() {
  flagAsDestroyed();

  // For a future, destroy the result.
  if (isFuture()) {
    futureFragment()->destroy();
  }

  // The task name characters live in the task's slab as the FIRST slab
  // allocation. Free them last (i.e. here) so that the LIFO discipline
  // holds — `task.name` is allowed to be read off a completed task right
  // up until destruction.
  if (hasTaskName()) {
    if (const char *name = nameFragment()->getName()) {
      _swift_task_dealloc_specific(this, const_cast<char*>(name));
      nameFragment()->setName(nullptr, 0);
    }

    #ifndef NDEBUG
    auto oldStatus = _private()._status().load(std::memory_order_relaxed);
    assert(oldStatus.getInnermostRecord() == NULL &&
         "Status records should have been removed by this time!");
    #endif
  }

#if SWIFT_CONCURRENCY_ENABLE_TASK_REGISTRY
  taskRegistryRemove(this);
#endif

  Private.destroy();

  concurrency::trace::task_destroy(this);
}

void AsyncTask::setTaskId() {
  static std::atomic<uint64_t> NextId(1);

  // We want the 32-bit Job::Id to be non-zero, so loop if we happen upon zero.
  uint64_t Fetched;
  do {
    Fetched = NextId.fetch_add(1, std::memory_order_relaxed);
    Id = Fetched & 0xffffffff;
  } while (Id == 0);

  _private().Id = (Fetched >> 32) & 0xffffffff;
}

uint64_t AsyncTask::getTaskId() const {
  // Reconstitute a full 64-bit task ID from the 32-bit job ID and the upper
  // 32 bits held in _private().
  return ((uint64_t)_private().Id << 32) | (uint64_t)Id;
}

/// Gets the 32-bit Job ID from the job or the 64-bit
/// Task ID if this is an AsyncTask or AsyncTaskStealer
uint64_t Job::getJobTaskId() const {
  if (auto task = dyn_cast<AsyncTask>(this)) {
    // TaskID is actually:
    //   32bits of Job's Id
    // + 32bits stored in the AsyncTask
    return task->getTaskId();
  } else if (auto stealer = dyn_cast<AsyncTaskStealer>(this)) {
    return stealer->Task->getTaskId();
  } else {
    return this->getJobId();
  }
}

SWIFT_CC(swift)
static void destroyTask(SWIFT_CONTEXT HeapObject *obj) {
  auto task = static_cast<AsyncTask*>(obj);
  task->~AsyncTask();

  // The task execution itself should always hold a reference to it, so
  // if we get here, we know the task has finished running, which means
  // swift_task_complete should have been run, which will have torn down
  // the task-local allocator.  There's actually nothing else to clean up
  // here.

  SWIFT_TASK_DEBUG_LOG("Destroyed task %p", task);
  swift_slowDealloc(task, 0, alignof(AsyncTask) - 1);
}

#if !SWIFT_CONCURRENCY_EMBEDDED

static SerialExecutorRef executorForEnqueuedJob(Job *job) {
#if !SWIFT_CONCURRENCY_ENABLE_DISPATCH
  return SerialExecutorRef::generic();
#else
  void *jobQueue = job->SchedulerPrivate[Job::DispatchQueueIndex];
  if (jobQueue == DISPATCH_QUEUE_GLOBAL_EXECUTOR) {
    return SerialExecutorRef::generic();
  }

  if (jobQueue == (void *)dispatch_get_main_queue()) {
    return swift_task_getMainExecutor();
  }

  if (auto identity = reinterpret_cast<HeapObject *>(jobQueue)) {
    return SerialExecutorRef::forOrdinary(
      identity, _swift_task_getDispatchQueueSerialExecutorWitnessTable());
  }

  return SerialExecutorRef::generic();
#endif
}

static void jobInvoke(void *obj, void *unused, uint32_t flags) {
  (void)unused;
  Job *job = reinterpret_cast<Job *>(obj);

  swift_job_run(job, executorForEnqueuedJob(job));
}

// Magic constant to identify Swift Job vtables to Dispatch.
static const unsigned long dispatchSwiftObjectType = 1;

static FullMetadata<DispatchClassMetadata> jobHeapMetadata = {
  {
    {
      /*type layout*/ nullptr,
    },
    {
      &destroyJob
    },
    {
      /*value witness table*/ nullptr
    }
  },
  {
    MetadataKind::Job,
    dispatchSwiftObjectType,
    jobInvoke
  }
};

/// Heap metadata for an asynchronous task.
static FullMetadata<DispatchClassMetadata> taskHeapMetadata = {
  {
    {
      /*type layout*/ nullptr
    },
    {
      &destroyTask
    },
    {
      /*value witness table*/ nullptr
    }
  },
  {
    MetadataKind::Task,
    dispatchSwiftObjectType,
    jobInvoke
  }
};


const void *const swift::_swift_concurrency_debug_jobMetadata =
    static_cast<Metadata *>(&jobHeapMetadata);
const void *const swift::_swift_concurrency_debug_asyncTaskMetadata =
    static_cast<Metadata *>(&taskHeapMetadata);

const HeapMetadata *swift::jobHeapMetadataPtr =
    static_cast<HeapMetadata *>(&jobHeapMetadata);
const HeapMetadata *swift::taskHeapMetadataPtr =
    static_cast<HeapMetadata *>(&taskHeapMetadata);

#else // SWIFT_CONCURRENCY_EMBEDDED

// This matches the embedded class metadata layout in IRGen and in
// EmbeddedRuntime.swift.
typedef struct EmbeddedClassMetadata {
  void *superclass;
  HeapObjectDestroyer *__ptrauth_swift_heap_object_destructor destroy;
  void *ivar_destroyer;
} EmbeddedHeapObject;

static EmbeddedClassMetadata jobHeapMetadata = {
  0, &destroyJob, 0,
};

static EmbeddedClassMetadata taskHeapMetadata = {
  0, &destroyTask, 0,
};

const void *const swift::_swift_concurrency_debug_jobMetadata =
    (Metadata *)(&jobHeapMetadata);
const void *const swift::_swift_concurrency_debug_asyncTaskMetadata =
    (Metadata *)(&taskHeapMetadata);

const HeapMetadata *swift::jobHeapMetadataPtr =
    (HeapMetadata *)(&jobHeapMetadata);
const HeapMetadata *swift::taskHeapMetadataPtr =
    (HeapMetadata *)(&taskHeapMetadata);

#endif

[[gnu::used, gnu::retain]]
const size_t swift::_swift_concurrency_debug_asyncTaskSize = sizeof(AsyncTask);

[[gnu::used, gnu::retain]]
const size_t swift::_swift_concurrency_debug_asyncTaskNameOffset =
    sizeof(AsyncTask);

static void completeTaskImpl(AsyncTask *task,
                             AsyncContext *context,
                             SwiftError *error) {
  assert(task && "completing task, but there is no active task registered");

  // Store the error result.
  auto asyncContextPrefix = reinterpret_cast<AsyncContextPrefix *>(
      reinterpret_cast<char *>(context) - sizeof(AsyncContextPrefix));
  asyncContextPrefix->errorResult = error;

  task->Private.complete(task);

  SWIFT_TASK_DEBUG_LOG("task %p completed", task);

  // Complete the future.
  // Warning: This deallocates the task in case it's an async let task.
  // The task must not be accessed afterwards.
  if (task->isFuture()) {
    task->completeFuture(context);
  }

  // TODO: set something in the status?
  // if (task->hasChildFragment()) {
    // TODO: notify the parent somehow?
    // TODO: remove this task from the child-task chain?
  // }
}

/// The function that we put in the context of a simple task
/// to handle the final return.
SWIFT_CC(swiftasync)
static void completeTask(SWIFT_ASYNC_CONTEXT AsyncContext *context,
                         SWIFT_CONTEXT SwiftError *error) {
  // Set that there's no longer a running task in the current thread.
  auto task = _swift_task_clearCurrent();
  assert(task && "completing task, but there is no active task registered");

  completeTaskImpl(task, context, error);
}

/// The function that we put in the context of a simple task
/// to handle the final return.
SWIFT_CC(swiftasync)
static void completeTaskAndRelease(SWIFT_ASYNC_CONTEXT AsyncContext *context,
                                   SWIFT_CONTEXT SwiftError *error) {
  // Set that there's no longer a running task in the current thread.
  auto task = _swift_task_clearCurrent();
  assert(task && "completing task, but there is no active task registered");

  completeTaskImpl(task, context, error);

  // Release the task, balancing the retain that a running task has on itself.
  // If it was a group child task, it will remain until the group returns it.
  swift_release(task);
}

/// Similar to 'completeTaskAndRelease' however specifically for tasks with a
/// synchronous operation.
SWIFT_CC(swiftasync)
static void completeSynchronousOperationTaskAndRelease(
    SWIFT_ASYNC_CONTEXT AsyncContext *context) {
  // Set that there's no longer a running task in the current thread
  auto task = _swift_task_clearCurrent();
  assert(task && "completing task, but there is no active task registered");
  assert(task->hasSynchronousOperation() && !task->isFuture());

  // The task has no result or error to store, and no future to complete
  task->Private.complete(task);

  SWIFT_TASK_DEBUG_LOG("synchronous operation task %p completed", task);

  // Release the task, balancing the retain that a running task has on itself
  swift_release(task);
}

/// The function that we put in the context of a simple task
/// to handle the final return from a closure.
SWIFT_CC(swiftasync)
static void completeTaskWithClosure(SWIFT_ASYNC_CONTEXT AsyncContext *context,
                                    SWIFT_CONTEXT SwiftError *error) {
  // Release the closure context.
  auto asyncContextPrefix = reinterpret_cast<AsyncContextPrefix *>(
      reinterpret_cast<char *>(context) - sizeof(AsyncContextPrefix));

  swift_release((HeapObject *)asyncContextPrefix->closureContext);

  // Clean up the rest of the task.
  return completeTaskAndRelease(context, error);
}

SWIFT_CC(swiftasync)
static void completeSynchronousOperationTaskWithClosure(
    SWIFT_ASYNC_CONTEXT AsyncContext *context) {
  auto prefix = reinterpret_cast<SynchronousDiscardingContextPrefix *>(
      reinterpret_cast<char *>(context) -
      sizeof(SynchronousDiscardingContextPrefix));
  swift_release((HeapObject *)prefix->closureContext);

  return completeSynchronousOperationTaskAndRelease(context);
}

/// The function that we put in the context of an inline task to handle the
/// final return.
///
/// Because inline tasks can't produce errors, this function doesn't have an
/// error parameter.
///
/// Because inline tasks' closures are noescaping, their closure contexts are
/// stack allocated; so this function doesn't release them.
SWIFT_CC(swiftasync)
static void completeInlineTask(SWIFT_ASYNC_CONTEXT AsyncContext *context) {
  // Set that there's no longer a running task in the current thread.
  auto task = _swift_task_clearCurrent();
  assert(task && "completing task, but there is no active task registered");

  completeTaskImpl(task, context, /*error=*/nullptr);
}

SWIFT_CC(swiftasync)
static void non_future_adapter(SWIFT_ASYNC_CONTEXT AsyncContext *_context) {
  auto asyncContextPrefix = reinterpret_cast<AsyncContextPrefix *>(
      reinterpret_cast<char *>(_context) - sizeof(AsyncContextPrefix));
  return asyncContextPrefix->asyncEntryPoint(
      _context, asyncContextPrefix->closureContext);
}

SWIFT_CC(swiftasync)
static void future_adapter(SWIFT_ASYNC_CONTEXT AsyncContext *_context) {
  auto asyncContextPrefix = reinterpret_cast<FutureAsyncContextPrefix *>(
      reinterpret_cast<char *>(_context) - sizeof(FutureAsyncContextPrefix));
  return asyncContextPrefix->asyncEntryPoint(
      asyncContextPrefix->indirectResult, _context,
      asyncContextPrefix->closureContext);
}

/// The resume function of a synchronous operation task: call the operation,
/// then complete the task. It never suspends.
SWIFT_CC(swiftasync)
static void
synchronous_operation_adapter(SWIFT_ASYNC_CONTEXT AsyncContext *context) {
  auto prefix = reinterpret_cast<SynchronousDiscardingContextPrefix *>(
      reinterpret_cast<char *>(context) -
      sizeof(SynchronousDiscardingContextPrefix));
  prefix->function(prefix->closureContext);
  return context->ResumeParent(context);
}

SWIFT_CC(swiftasync)
static void task_wait_throwing_resume_adapter(SWIFT_ASYNC_CONTEXT AsyncContext *_context) {

  auto context = static_cast<TaskFutureWaitAsyncContext *>(_context);
#pragma clang diagnostic push
#pragma clang diagnostic ignored "-Wcast-function-type-mismatch"
  auto resumeWithError =
      reinterpret_cast<AsyncVoidClosureEntryPoint *>(context->ResumeParent);
#pragma clang diagnostic pop
  return resumeWithError(context->Parent, context->errorResult);
}

SWIFT_CC(swiftasync)
static void
task_future_wait_resume_adapter(SWIFT_ASYNC_CONTEXT AsyncContext *_context) {
  return _context->ResumeParent(_context->Parent);
}

[[gnu::used, gnu::retain]]
const void *const swift::_swift_concurrency_debug_non_future_adapter =
    reinterpret_cast<void *>(non_future_adapter);
[[gnu::used, gnu::retain]]
const void *const swift::_swift_concurrency_debug_future_adapter =
    reinterpret_cast<void *>(future_adapter);
[[gnu::used, gnu::retain]]
const void
    *const swift::_swift_concurrency_debug_task_wait_throwing_resume_adapter =
        reinterpret_cast<void *>(task_wait_throwing_resume_adapter);
[[gnu::used, gnu::retain]]
const void
    *const swift::_swift_concurrency_debug_task_future_wait_resume_adapter =
        reinterpret_cast<void *>(task_future_wait_resume_adapter);
[[gnu::used, gnu::retain]]
const void
    *const swift::_swift_concurrency_debug_synchronous_operation_adapter =
        reinterpret_cast<void *>(synchronous_operation_adapter);

const void *AsyncTask::getResumeFunctionForLogging(bool isStarting) {
  auto resumeTask = ResumeTask;
  const void *result = reinterpret_cast<const void *>(resumeTask);

  // When the task isn't starting, another thread may be changing ResumeTask
  // and ResumeContext, so don't look through the adapters.
  if (!isStarting)
    return __ptrauth_swift_runtime_function_entry_strip(result);

  if (resumeTask == non_future_adapter) {
    auto asyncContextPrefix = reinterpret_cast<AsyncContextPrefix *>(
        reinterpret_cast<char *>(ResumeContext) - sizeof(AsyncContextPrefix));
    result =
        reinterpret_cast<const void *>(asyncContextPrefix->asyncEntryPoint);
  } else if (resumeTask == future_adapter) {
    auto asyncContextPrefix = reinterpret_cast<FutureAsyncContextPrefix *>(
        reinterpret_cast<char *>(ResumeContext) -
        sizeof(FutureAsyncContextPrefix));
    result =
        reinterpret_cast<const void *>(asyncContextPrefix->asyncEntryPoint);
  } else if (resumeTask == task_wait_throwing_resume_adapter) {
    auto context = static_cast<TaskFutureWaitAsyncContext *>(ResumeContext);
    result = reinterpret_cast<const void *>(context->ResumeParent);
  } else if (resumeTask == task_future_wait_resume_adapter) {
    result = reinterpret_cast<const void *>(ResumeContext->ResumeParent);
  } else if (resumeTask == synchronous_operation_adapter) {
    auto syncPrefix = reinterpret_cast<SynchronousDiscardingContextPrefix *>(
        reinterpret_cast<char *>(ResumeContext) -
        sizeof(SynchronousDiscardingContextPrefix));
    result = reinterpret_cast<const void *>(syncPrefix->function);
  }

  return __ptrauth_swift_runtime_function_entry_strip(result);
}

JobPriority swift::swift_task_currentPriority(AsyncTask *task) {
  // This is racey but this is to be used in an API is inherently racey anyways.
  auto oldStatus = task->_private()._status().load(std::memory_order_relaxed);
  return oldStatus.getStoredPriority();
}

JobPriority swift::swift_task_basePriority(AsyncTask *task) {
  JobPriority pri = task->_private().BasePriority;
  SWIFT_TASK_DEBUG_LOG("Task %p has base priority = %zu", task, pri);
  return pri;
}

JobPriority swift::swift_concurrency_jobPriority(Job *job) {
  return job->getPriority();
}

static inline bool isUnspecified(JobPriority priority) {
  return priority == JobPriority::Unspecified;
}

static inline bool taskIsStructured(JobFlags jobFlags) {
  return jobFlags.task_isAsyncLetTask() || jobFlags.task_isGroupChildTask();
}

static inline bool taskIsUnstructured(TaskCreateFlags createFlags, JobFlags jobFlags) {
  return !taskIsStructured(jobFlags) && !createFlags.isInlineTask();
}

static inline bool taskIsDetached(TaskCreateFlags createFlags, JobFlags jobFlags) {
  return taskIsUnstructured(createFlags, jobFlags) && !createFlags.copyTaskLocals();
}

static std::pair<size_t, size_t> amountToAllocateForHeaderAndTask(
    const AsyncTask *parent, const TaskGroup *group,
    ResultTypeInfo futureResultType, size_t initialContextSize,
    TaskCreateFlags taskCreateFlags, JobFlags jobFlags) {
  // Figure out the size of the header.
  size_t headerSize = sizeof(AsyncTask);
  if (jobFlags.task_hasInitialTaskName()) {
    // The NameFragment must be the FIRST tail-allocated fragment so that
    // its slot lives at the constant offset `sizeof(AsyncTask)` (exported
    // as `_swift_concurrency_debug_asyncTaskNameOffset`).
    headerSize += sizeof(AsyncTask::NameFragment);
  }
  if (parent) {
    headerSize += sizeof(AsyncTask::ChildFragment);
  }
  if (group) {
    headerSize += sizeof(AsyncTask::GroupChildFragment);
  }

  if (taskCreateFlags.hasSynchronousOperation()) {
    assert(futureResultType.isNull() &&
           "a synchronous operation task must not have a result");
    assert(initialContextSize == sizeof(AsyncContext));
    headerSize += sizeof(SynchronousDiscardingContextPrefix);
  } else if (!futureResultType.isNull()) {
    headerSize += FutureFragment::fragmentSize(headerSize, futureResultType);
    // Add the future async context prefix.
    headerSize += sizeof(FutureAsyncContextPrefix);
  } else {
    // Add the async context prefix.
    headerSize += sizeof(AsyncContextPrefix);
  }

  headerSize = llvm::alignTo(headerSize, llvm::Align(alignof(AsyncContext)));
  // Allocate the initial context together with the job.
  // This means that we never get rid of this allocation.
  size_t amountToAllocate = headerSize + initialContextSize;

  assert(amountToAllocate % MaximumAlignment == 0);

  return {headerSize, amountToAllocate};
}

/// Implementation of task creation.
SWIFT_CC(swift)
static AsyncTaskAndContext
swift_task_create_commonImpl(size_t rawTaskCreateFlags,
                             TaskOptionRecord *options,
                             const Metadata *futureResultTypeMetadata,
                             TaskContinuationFunction *function,
                             void *closureContext, size_t initialContextSize) {
  TaskCreateFlags taskCreateFlags(rawTaskCreateFlags);
  JobFlags jobFlags(JobKind::Task, JobPriority::Unspecified);

  // Propagate task-creation flags to job flags as appropriate.
  jobFlags.task_setIsChildTask(taskCreateFlags.isChildTask());

  ResultTypeInfo futureResultType;
  #if !SWIFT_CONCURRENCY_EMBEDDED
  futureResultType.metadata = futureResultTypeMetadata;
  #endif

  // Collect the options we know about.
  SerialExecutorRef serialExecutor = SerialExecutorRef::generic();
  TaskExecutorRef taskExecutor = TaskExecutorRef::undefined();
  const char* taskName = nullptr;
  bool taskExecutorIsOwned = false;
  TaskGroup *group = nullptr;
  AsyncLet *asyncLet = nullptr;
  bool hasAsyncLetResultBuffer = false;
  RunInlineTaskOptionRecord *runInlineOption = nullptr;
  for (auto option = options; option; option = option->getParent()) {
    switch (option->getKind()) {
    case TaskOptionRecordKind::InitialSerialExecutor:
      serialExecutor = cast<InitialSerialExecutorTaskOptionRecord>(option)
                          ->getExecutorRef();
      break;

    case TaskOptionRecordKind::InitialTaskExecutorUnowned:
      taskExecutor = cast<InitialTaskExecutorRefPreferenceTaskOptionRecord>(option)
                         ->getExecutorRef();
      taskExecutorIsOwned = false;
      jobFlags.task_setHasInitialTaskExecutorPreference(true);
      break;

    case TaskOptionRecordKind::InitialTaskExecutorOwned:
      #if SWIFT_CONCURRENCY_EMBEDDED
      if (!cast<InitialTaskExecutorOwnedPreferenceTaskOptionRecord>(option)
               ->hasExecutor())
        break;
      swift_unreachable("owned TaskExecutor cannot be used in embedded Swift");
      #else
      taskExecutor = cast<InitialTaskExecutorOwnedPreferenceTaskOptionRecord>(option)
                         ->getExecutorRefFromUnownedTaskExecutor();
      taskExecutorIsOwned = true;
      jobFlags.task_setHasInitialTaskExecutorPreference(true);
      #endif
      break;

    case TaskOptionRecordKind::InitialTaskName:
      taskName = cast<InitialTaskNameTaskOptionRecord>(option)
                         ->getTaskName();
      jobFlags.task_setHasInitialTaskName(true);
      break;

    case TaskOptionRecordKind::TaskGroup:
      group = cast<TaskGroupTaskOptionRecord>(option)->getGroup();
      assert(group && "Missing group");
      jobFlags.task_setIsGroupChildTask(true);
      break;

    case TaskOptionRecordKind::AsyncLetWithBuffer: {
      auto *aletRecord = cast<AsyncLetWithBufferTaskOptionRecord>(option);
      asyncLet = aletRecord->getAsyncLet();
      // TODO: Actually digest the result buffer into the async let task
      // context, so that we can emplace the eventual result there instead
      // of in a FutureFragment.
      hasAsyncLetResultBuffer = true;
      assert(asyncLet && "Missing async let storage");

      jobFlags.task_setIsAsyncLetTask(true);
      jobFlags.task_setIsChildTask(true);
      break;
    }
    case TaskOptionRecordKind::RunInline: {
      runInlineOption = cast<RunInlineTaskOptionRecord>(option);
      // TODO (rokhinip): We seem to be creating runInline tasks like detached
      // tasks but they need to maintain the voucher and priority of calling
      // thread and therefore need to behave a bit more like SC child tasks.
      break;
    }
    case TaskOptionRecordKind::ResultTypeInfo: {
#if SWIFT_CONCURRENCY_EMBEDDED
      auto *typeInfo = cast<ResultTypeInfoTaskOptionRecord>(option);
      futureResultType = {
          .size = typeInfo->size,
          .alignMask = typeInfo->alignMask,
          .initializeWithCopy = typeInfo->initializeWithCopy,
          .storeEnumTagSinglePayload = typeInfo->storeEnumTagSinglePayload,
          .destroy = typeInfo->destroy,
      };
      break;
#else
      swift_unreachable("ResultTypeInfo in non-embedded");
#endif
    }
    }
  }

  // Validate 'synchronous operation' task
  bool hasSyncOperation = taskCreateFlags.hasSynchronousOperation();
  if (hasSyncOperation) {
    // TODO: we could relax using synchronous operation tasks to more situations
    //       and use this to optimize tasks where the operation closure is synchronous,
    //       for some reason.
    assert(taskCreateFlags.isDiscardingTask() &&
           "Currently, only discarding synchronous operation tasks are supported");
    // The task has no result. Like for any discarding task the compiler may
    // still pass a result type (e.g. Embedded Swift's result type record),
    // which is not used
    futureResultType = ResultTypeInfo();
    assert(!group && !asyncLet && !runInlineOption &&
           !taskCreateFlags.isChildTask() &&
           !taskCreateFlags.isImmediateTask() &&
           "Currently, synchronous operation task must be unstructured");
    jobFlags.task_setHasSynchronousOperation(true);
  }

  #if SWIFT_CONCURRENCY_EMBEDDED
  assert((hasSyncOperation || !futureResultType.isNull()) &&
         "embedded task without result type info");
  #endif

  if (!futureResultType.isNull()) {
    jobFlags.task_setIsFuture(true);
    assert(initialContextSize >= sizeof(FutureAsyncContext));
  }

  AsyncTask *currentTask = swift_task_getCurrent();
  AsyncTask *parent = jobFlags.task_isChildTask() ? currentTask : nullptr;

  if (group) {
    assert(parent && "a task created in a group must be a child task");
    // Add to the task group, if requested.
    if (taskCreateFlags.addPendingGroupTaskUnconditionally()) {
      assert(group && "Missing group");
      swift_taskGroup_addPending(group, /*unconditionally=*/true);
    }
  }

  // Start with user specified priority at creation time (if any)
  JobPriority basePriority = (taskCreateFlags.getRequestedPriority());

  if (taskCreateFlags.isInlineTask()) {
     SWIFT_TASK_DEBUG_LOG("Creating an inline task from %p", currentTask);

     // We'll take the current priority and set it as base and escalated
     // priority of the task. No UI->IN downgrade needed.
     basePriority = swift_task_getCurrentThreadPriority();

  } else if (taskIsDetached(taskCreateFlags, jobFlags)) {
     SWIFT_TASK_DEBUG_LOG("Creating a detached task from %p", currentTask);
     // Case 1: No priority specified
     //    Base priority = UN
     //    Escalated priority = UN
     // Case 2: Priority specified
     //    Base priority = user specified priority
     //    Escalated priority = UN
     //
     // Task will be created with max priority = max(base priority, UN) = base
     // priority. We shouldn't need to do any additional manipulations here since
     // basePriority should already be the right value

  } else if (taskIsUnstructured(taskCreateFlags, jobFlags)) {
     SWIFT_TASK_DEBUG_LOG("Creating an unstructured task from %p%s", currentTask,
                          taskCreateFlags.isImmediateTask() ? " [immediate]" : "");

    if (isUnspecified(basePriority)) {
      // Case 1: No priority specified
      //    Base priority = Base priority of parent with a UI -> IN downgrade
      //    Escalated priority = UN
      if (currentTask) {
        basePriority = currentTask->_private().BasePriority;
      } else {
        basePriority = swift_task_getCurrentThreadPriority();
      }
      basePriority = withUserInteractivePriorityDowngrade(basePriority);
    } else {
      // Case 2: User specified a priority
      //    Base priority = user specified priority
      //    Escalated priority = UN
    }

    // Task will be created with max priority = max(base priority, UN) = base
    // priority
  } else {
    // Is a structured concurrency child task. Must have a parent.
    assert((asyncLet || group) && parent);
    SWIFT_TASK_DEBUG_LOG("Creating an structured concurrency task from %p", currentTask);

    if (isUnspecified(basePriority)) {
      // Case 1: No priority specified
      //    Base priority = Base priority of parent with a UI -> IN downgrade
      //    Escalated priority = Escalated priority of parent with a UI -> IN
      //    downgrade
      JobPriority parentBasePri = parent->_private().BasePriority;
      basePriority = withUserInteractivePriorityDowngrade(parentBasePri);
    } else {
      // Case 2: User priority specified
      //    Base priority = User specified priority
      //    Escalated priority = Escalated priority of parent with a UI -> IN
      //    downgrade
    }

    // Task will be created with escalated priority = base priority. We will
    // update the escalated priority with the right rules in
    // updateNewChildWithParentAndGroupState when we link the child into
    // the parent task/task group since we'll have the right
    // synchronization then.
  }

  if (isUnspecified(basePriority)) {
     basePriority = JobPriority::Default;
  }

  SWIFT_TASK_DEBUG_LOG("Task's base priority = %#zx", basePriority);

  size_t headerSize, amountToAllocate;
  std::tie(headerSize, amountToAllocate) = amountToAllocateForHeaderAndTask(
      parent, group, futureResultType, initialContextSize, taskCreateFlags,
      jobFlags);

  unsigned initialSlabSize = 512;

  void *allocation = nullptr;
  if (hasSyncOperation) {
    // A synchronous operation rarely allocates from the task allocator, so the
    // task's first slab is right-sized for what the runtime itself allocates
    // before the task runs (the copied task-local values and the dependency
    // record of enqueueing it), and tail-allocated with the task instead of
    // being allocated separately on the task's first allocation. Anything that
    // does not fit makes the allocator allocate a regular slab; we bet that
    // this is uncommon.
    size_t requiredCapacity = 0;
    if (taskCreateFlags.enqueueJob()) {
      requiredCapacity += TaskAllocator::slabCapacityForAllocation(
          sizeof(TaskDependencyStatusRecord));
    }
    if (taskCreateFlags.copyTaskLocals()) {
      if (auto *locals = TaskLocal::Storage::getCurrent(currentTask))
        requiredCapacity += locals->copyToSlabCapacity();
    }
    if (requiredCapacity > 0) {
      assert(requiredCapacity <=
                 UINT32_MAX - TaskAllocator::slabHeaderSize() &&
             "slab capacity is a 32-bit value");
      initialSlabSize = TaskAllocator::slabHeaderSize() + requiredCapacity;
    } else {
      initialSlabSize = 0;
    }
    allocation = swift_slowAlloc(amountToAllocate + initialSlabSize,
                                 alignof(AsyncTask) - 1);
  } else if (asyncLet) {
    assert(parent);

    // If there isn't enough room in the fixed async let allocation to
    // set up the initial context, then we'll have to allocate more space
    // from the parent.
    if (asyncLet->getSizeOfPreallocatedSpace() < amountToAllocate) {
      hasAsyncLetResultBuffer = false;
    }

    // DEPRECATED. This is separated from the above condition because we
    // also have to handle an older async let ABI that did not provide
    // space for the initial slab in the compiler-generated preallocation.
    if (!hasAsyncLetResultBuffer) {
      allocation = _swift_task_alloc_specific(parent,
                                          amountToAllocate + initialSlabSize);
    } else {
      allocation = asyncLet->getPreallocatedSpace();
      assert(asyncLet->getSizeOfPreallocatedSpace() >= amountToAllocate
             && "async let does not preallocate enough space for child task");
      initialSlabSize = asyncLet->getSizeOfPreallocatedSpace()
                          - amountToAllocate;
    }
  } else if (runInlineOption && runInlineOption->getAllocation()) {
    // NOTE: If the space required for the task and initial context was
    //       greater than SWIFT_TASK_RUN_INLINE_INITIAL_CONTEXT_BYTES,
    //       getAllocation will return nullptr and we'll fall back to malloc to
    //       allocate the buffer.
    //
    // This was already checked in swift_task_run_inline.
    size_t runInlineBufferBytes = runInlineOption->getAllocationBytes();
    assert(amountToAllocate <= runInlineBufferBytes);
    allocation = runInlineOption->getAllocation();
    initialSlabSize = runInlineBufferBytes - amountToAllocate;
  } else {
    allocation = swift_slowAlloc(amountToAllocate, alignof(AsyncTask) - 1);
  }
  SWIFT_TASK_DEBUG_LOG("allocate task %p, parent = %p, slab %u%s", allocation,
                       parent,
                       initialSlabSize,
                       hasSyncOperation ? " [synchronous operation]" : "");

  AsyncContext *initialContext =
    reinterpret_cast<AsyncContext*>(
      reinterpret_cast<char*>(allocation) + headerSize);

  //  We can't just use `function` because it uses the new async function entry
  //  ABI -- passing parameters, closure context, indirect result addresses
  //  directly -- but AsyncTask->ResumeTask expects the signature to be
  //  `void (*, *, swiftasync *)`.
  //  Instead we use an adapter. This adaptor should use the storage prefixed to
  //  the async context to get at the parameters.
  //  See e.g. FutureAsyncContextPrefix.

  if (hasSyncOperation) {
    // 'function' is synchronous
    auto syncPrefix = reinterpret_cast<SynchronousDiscardingContextPrefix *>(
        reinterpret_cast<char *>(allocation) + headerSize -
        sizeof(SynchronousDiscardingContextPrefix));
#pragma clang diagnostic push
#pragma clang diagnostic ignored "-Wcast-function-type-mismatch"
    syncPrefix->function =
        reinterpret_cast<SynchronousDiscardingContextPrefix::FunctionType *>(
            function);
#pragma clang diagnostic pop
    syncPrefix->closureContext = closureContext;
    function = synchronous_operation_adapter;
  } else if (futureResultType.isNull() || taskCreateFlags.isDiscardingTask()) {
    auto asyncContextPrefix = reinterpret_cast<AsyncContextPrefix *>(
        reinterpret_cast<char *>(allocation) + headerSize -
        sizeof(AsyncContextPrefix));
#pragma clang diagnostic push
#pragma clang diagnostic ignored "-Wcast-function-type-mismatch"
    asyncContextPrefix->asyncEntryPoint =
        reinterpret_cast<AsyncVoidClosureEntryPoint *>(function);
#pragma clang diagnostic pop
    asyncContextPrefix->closureContext = closureContext;
    function = non_future_adapter;
    assert(sizeof(AsyncContextPrefix) == 3 * sizeof(void *));
  } else {
    auto asyncContextPrefix = reinterpret_cast<FutureAsyncContextPrefix *>(
        reinterpret_cast<char *>(allocation) + headerSize -
        sizeof(FutureAsyncContextPrefix));
#pragma clang diagnostic push
#pragma clang diagnostic ignored "-Wcast-function-type-mismatch"
    asyncContextPrefix->asyncEntryPoint =
        reinterpret_cast<AsyncGenericClosureEntryPoint *>(function);
#pragma clang diagnostic pop
    function = future_adapter;
    asyncContextPrefix->closureContext = closureContext;
    assert(sizeof(FutureAsyncContextPrefix) == 4 * sizeof(void *));
  }

  // Only attempt to inherit parent's executor preference if we didn't set one
  // explicitly, which we've recorded in the flag by noticing a task create
  // option higher up in this func.
  if (!jobFlags.task_hasInitialTaskExecutorPreference()) {
    // do we have a parent we can inherit the task executor from?
    if (parent) {
      auto parentTaskExecutor = parent->getPreferredTaskExecutor();
      if (parentTaskExecutor.isDefined()) {
        jobFlags.task_setHasInitialTaskExecutorPreference(true);
        taskExecutor = parentTaskExecutor;
      }
    }
  }

  // Initialize the task so that resuming it will run the given
  // function on the initial context.
  AsyncTask *task = nullptr;
  bool captureCurrentVoucher = !taskIsDetached(taskCreateFlags, jobFlags);
  if (asyncLet) {
    // Initialize the refcount bits to "immortal", so that
    // ARC operations don't have any effect on the task.
    task = new (allocation)
        AsyncTask(taskHeapMetadataPtr, InlineRefCounts::Immortal, jobFlags,
                  function, initialContext, captureCurrentVoucher);
  } else {
    task = new (allocation) AsyncTask(taskHeapMetadataPtr, jobFlags, function,
                                      initialContext, captureCurrentVoucher);
  }

  // Initialize the child fragment if applicable.
  if (parent) {
    auto childFragment = task->childFragment();
    ::new (childFragment) AsyncTask::ChildFragment(parent);
  }

  // Initialize the group child fragment if applicable.
  if (group) {
    auto groupChildFragment = task->groupChildFragment();
    ::new (groupChildFragment) AsyncTask::GroupChildFragment(group);
  }

  // Initialize the future fragment if applicable.
  if (!futureResultType.isNull()) {
    assert(task->isFuture());
    auto futureFragment = task->futureFragment();
    ::new (futureFragment) FutureFragment(futureResultType);

    // Set up the context for the future so there is no error, and a successful
    // result will be written into the future fragment's storage.
    auto futureAsyncContextPrefix =
        reinterpret_cast<FutureAsyncContextPrefix *>(
            reinterpret_cast<char *>(allocation) + headerSize -
            sizeof(FutureAsyncContextPrefix));
    futureAsyncContextPrefix->indirectResult = futureFragment->getStoragePtr();
  }

  SWIFT_TASK_DEBUG_LOG("creating task %p ID %" PRIu64
                       " with parent %p at base pri %zu",
                       task, task->getTaskId(), parent, basePriority);

  // Configure the initial context.

  // Initialize the parent context pointer to null.
  initialContext->Parent = nullptr;

#pragma clang diagnostic push
#pragma clang diagnostic ignored "-Wcast-function-type-mismatch"
  // Initialize the resumption funclet pointer (async return address) to
  // the final funclet for completing the task.

  if (hasSyncOperation) {
    // A synchronous operation task completes from
    // 'synchronous_operation_adapter' after calling the operation,
    // which never throws
    if (closureContext && !taskCreateFlags.isTaskFunctionConsumed()) {
      initialContext->ResumeParent =
          &completeSynchronousOperationTaskWithClosure;
    } else {
      initialContext->ResumeParent =
          &completeSynchronousOperationTaskAndRelease;
    }
  } else if (runInlineOption) {
    // Inline tasks are unmanaged, non-throwing, and use a non-escaping
    // task function.  The final funclet doesn't expect to get passed an error,
    // and it doesn't clean up either the function or the task directly.
    initialContext->ResumeParent = &completeInlineTask;

  // `async let` tasks are unmanaged and use a non-escaping task function.
  // The final funclet shouldn't release the task or the task function.
  } else if (asyncLet) {
    initialContext->ResumeParent =
        function_cast<TaskContinuationFunction *>(&completeTask);

  // If we have a non-null closure context and the task function is not
  // consumed by calling it, use a final funclet that releases both the
  // task and the closure context.
  } else if (closureContext && !taskCreateFlags.isTaskFunctionConsumed()) {
    initialContext->ResumeParent =
        function_cast<TaskContinuationFunction *>(&completeTaskWithClosure);

  // Otherwise, just release the task.
  } else {
    initialContext->ResumeParent =
        function_cast<TaskContinuationFunction *>(&completeTaskAndRelease);
  }
#pragma clang diagnostic pop

  // Initialize the task-local allocator and our other private runtime
  // state for the task.
  if ((asyncLet || (runInlineOption && runInlineOption->getAllocation()) ||
       hasSyncOperation) &&
      initialSlabSize > 0) {
    assert(parent || (runInlineOption && runInlineOption->getAllocation()) ||
           hasSyncOperation);
    void *initialSlab = (char*)allocation + amountToAllocate;
    task->Private.initializeWithSlab(basePriority, initialSlab,
                                     initialSlabSize);
  } else {
    task->Private.initialize(basePriority);
  }

  // First, initialize the NameFragment, if any.
  if (jobFlags.task_hasInitialTaskName()) {
    ::new (task->nameFragment()) AsyncTask::NameFragment();
    task->initializeTaskName(taskName);
  }

  // Perform additional linking between parent and child task.
  if (parent) {
    task->inheritDeadlineFrom(parent);

    // Inside a task group, we may have to perform some defensive copying,
    // check if doing so is necessary, and initialize storage using partial
    // defensive copies if necessary.
    if (group) {
      assert(parent && "a task created in a group must be a child task");
    }

    // Initialize task locals with a link to the parent task.
    //
    // Inside a task group, we may have to perform some defensive copying,
    // and initialize storage using partial defensive copies if necessary.
    //
    // If we were going to copy ALL values anyway, we don't need to
    // perform this defensive partial copying. In practice, we currently
    // do not have child tasks which force copying, but we could.
    assert(!taskCreateFlags.copyTaskLocals() &&
           "Currently we don't have child tasks which force copying task "
           "locals; unexpected attempt to combine the two!");
    task->_private().Local.initializeLinkParent(task, parent);
  }

  concurrency::trace::task_create(
      task, parent, group, asyncLet,
      static_cast<uint8_t>(task->Flags.getPriority()),
      task->Flags.task_isChildTask(), task->Flags.task_isFuture(),
      task->Flags.task_isGroupChildTask(), task->Flags.task_isAsyncLetTask(),
      taskCreateFlags.isDiscardingTask(),
      task->Flags.task_hasInitialTaskExecutorPreference(),
      taskName);

#if SWIFT_CONCURRENCY_ENABLE_TASK_REGISTRY
  taskRegistryInsert(task);
#endif

  // Attach to the group, if needed.
  if (group) {
    swift_taskGroup_attachChild(group, task);
#if SWIFT_CONCURRENCY_TASK_TO_THREAD_MODEL
    // We need to take a retain here to keep the child task for the task group
    // alive. In the non-task-to-thread model, we'd always take this retain
    // below since we'd enqueue the child task. But since we're not going to be
    // enqueueing the child task in this model, we need to take this +1 to
    // balance out the release that exists after the task group child task
    // creation
    swift_retain(task);
#endif
  }

  // If we're supposed to copy task locals, do so now.
  if (taskCreateFlags.copyTaskLocals()) {
    swift_task_localsCopyTo(task);
  }

  // Push the async let task status record.
  if (asyncLet) {
    asyncLet_addImpl(task, asyncLet, !hasAsyncLetResultBuffer);
  }

  // Task executor preference
  // If the task does not have a specific executor set already via create
  // options, and there is a task executor preference set in the parent, we
  // inherit it by deep-copying the preference record. if
  // (shouldPushTaskExecutorPreferenceRecord || taskExecutor.isDefined()) {
  if (jobFlags.task_hasInitialTaskExecutorPreference()) {
    // Implementation note: we must do this AFTER `swift_taskGroup_attachChild`
    // because the group takes a fast-path when attaching the child record.
    task->pushInitialTaskExecutorPreference(taskExecutor,
                                            /*owned=*/taskExecutorIsOwned);
  }

  // If we're supposed to enqueue the task, do so now.
  if (taskCreateFlags.enqueueJob()) {
#if SWIFT_CONCURRENCY_TASK_TO_THREAD_MODEL
    assert(false && "Should not be enqueuing tasks in task-to-thread model");
#endif
    swift_retain(task);
    task->flagAsAndEnqueueOnExecutor(
        serialExecutor);
  }

  return {task, initialContext};
}

/// Extract the entry point address and initial context size from an async closure value.
template<typename AsyncSignature, uint16_t AuthDiscriminator>
SWIFT_ALWAYS_INLINE // so this doesn't hang out as a ptrauth gadget
std::pair<typename AsyncSignature::FunctionType *, size_t>
getAsyncClosureEntryPointAndContextSize(void *function) {
  auto fnPtr =
      reinterpret_cast<const AsyncFunctionPointer<AsyncSignature> *>(function);
#if SWIFT_PTRAUTH
  fnPtr = (const AsyncFunctionPointer<AsyncSignature> *)ptrauth_auth_data(
      (void *)fnPtr, ptrauth_key_process_independent_data, AuthDiscriminator);
#endif
  return {reinterpret_cast<typename AsyncSignature::FunctionType *>(
              fnPtr->Function.get()),
          fnPtr->ExpectedContextSize};
}

/// Extract the entry point address and initial context size from a
/// synchronous closure value. There is no async function pointer record: the
/// closure value is the synchronous function itself, signed like any Swift
/// function of its type, and its task only needs a bare initial context.
template<uint16_t AuthDiscriminator>
SWIFT_ALWAYS_INLINE // so this doesn't hang out as a ptrauth gadget
std::pair<SynchronousDiscardingContextPrefix::FunctionType *, size_t>
getSynchronousClosureEntryPointAndContextSize(void *function) {
  auto fnPtr =
      reinterpret_cast<SynchronousDiscardingContextPrefix::FunctionType *>(
          function);
#if SWIFT_PTRAUTH
  fnPtr = ptrauth_auth_function(fnPtr, ptrauth_key_function_pointer,
                                AuthDiscriminator);
#endif
  return {fnPtr, sizeof(AsyncContext)};
}

#if SWIFT_CONCURRENCY_TASK_TO_THREAD_MODEL
SWIFT_CC(swift)
void swift::swift_task_run_inline(OpaqueValue *result, void *closureAFP,
                                  OpaqueValue *closureContext,
                                  const Metadata *futureResultTypeMetadata) {
  // Ensure that we're currently in a synchronous context.
  if (swift_task_getCurrent()) {
    swift_Concurrency_fatalError(0, "called runInline within an async context");
  }

  ResultTypeInfo futureResultType;
#if !SWIFT_CONCURRENCY_EMBEDDED
  futureResultType.metadata = futureResultTypeMetadata;
#endif

  // Unpack the asynchronous function pointer.
  FutureAsyncSignature::FunctionType *closure;
  size_t closureContextSize;
  std::tie(closure, closureContextSize) =
      getAsyncClosureEntryPointAndContextSize<
          FutureAsyncSignature,
          SpecialPointerAuthDiscriminators::AsyncFutureFunction>(closureAFP);

  // If the initial task and initial async frame aren't too big, allocate enough
  // stack space for them and for use as the initial task slab.
  //
  // If they are too big, swift_task_create_common will fall back to malloc.
  size_t candidateAllocationBytes = SWIFT_TASK_RUN_INLINE_INITIAL_CONTEXT_BYTES;
  size_t minimumAllocationSize =
      amountToAllocateForHeaderAndTask(/*parent=*/nullptr, /*group=*/nullptr,
                                       futureResultType, closureContextSize,
                                       TaskCreateFlags(),
                                       JobFlags(JobKind::Task,
                                                JobPriority::Unspecified))
          .second;
  void *allocation = nullptr;
  size_t allocationBytes = 0;
  if (minimumAllocationSize <= candidateAllocationBytes) {
    allocationBytes = candidateAllocationBytes;
    allocation = alloca(allocationBytes);
  }

  // Create a task to run the closure.  Pass a RunInlineTaskOptionRecord
  // containing a pointer to the allocation enabling us to provide our stack
  // allocation rather than swift_task_create_common having to malloc it.
  RunInlineTaskOptionRecord option(allocation, allocationBytes);
  size_t taskCreateFlags = 1 << TaskCreateFlags::Task_IsInlineTask;

  auto taskAndContext = swift_task_create_common(
      taskCreateFlags, &option, futureResultTypeMetadata,
      reinterpret_cast<TaskContinuationFunction *>(closure), closureContext,
      /*initialContextSize=*/closureContextSize);

  // Run the task.
  swift_job_run(taskAndContext.Task, SerialExecutorRef::generic());
  // Under the task-to-thread concurrency model, the task should always have
  // completed by this point.

  // Copy the result out to our caller.
  auto *futureResult = taskAndContext.Task->futureFragment()->getStoragePtr();
  futureResultType.vw_initializeWithCopy(result, futureResult);

  // Destroy the task.
  taskAndContext.Task->~AsyncTask();
}
#endif

SWIFT_CC(swift)
AsyncTaskAndContext swift::swift_task_create(
    size_t rawTaskCreateFlags,
    TaskOptionRecord *options,
    const Metadata *futureResultType,
    void *closureEntry, HeapObject *closureContext) {
  TaskCreateFlags taskCreateFlags(rawTaskCreateFlags);

  if (taskCreateFlags.hasSynchronousOperation()) {
    SynchronousDiscardingContextPrefix::FunctionType *taskEntry;
    size_t initialContextSize;

    std::tie(taskEntry, initialContextSize) =
      getSynchronousClosureEntryPointAndContextSize<
        SpecialPointerAuthDiscriminators::SynchronousTaskOperation>(
          closureEntry);

    // The task has no result, so the result type which the compiler passes
    // for a discarding task is not used
#pragma clang diagnostic push
#pragma clang diagnostic ignored "-Wcast-function-type-mismatch"
    return swift_task_create_common(
        rawTaskCreateFlags, options, /*futureResultType=*/nullptr,
        reinterpret_cast<TaskContinuationFunction *>(taskEntry), closureContext,
        initialContextSize);
#pragma clang diagnostic pop
  }

  if (taskCreateFlags.isDiscardingTask()) {
    ThinNullaryAsyncSignature::FunctionType *taskEntry;
    size_t initialContextSize;

    std::tie(taskEntry, initialContextSize) =
      getAsyncClosureEntryPointAndContextSize<
        ThinNullaryAsyncSignature,
        SpecialPointerAuthDiscriminators::AsyncThinNullaryFunction>(closureEntry);

    return swift_task_create_common(
        rawTaskCreateFlags, options, futureResultType,
        reinterpret_cast<TaskContinuationFunction *>(taskEntry), closureContext,
        initialContextSize);

  } else {
    FutureAsyncSignature::FunctionType *taskEntry;
    size_t initialContextSize;

    std::tie(taskEntry, initialContextSize) =
        getAsyncClosureEntryPointAndContextSize<
            FutureAsyncSignature,
            SpecialPointerAuthDiscriminators::AsyncFutureFunction>(closureEntry);

#pragma clang diagnostic push
#pragma clang diagnostic ignored "-Wcast-function-type-mismatch"
    return swift_task_create_common(
        rawTaskCreateFlags, options, futureResultType,
        reinterpret_cast<TaskContinuationFunction *>(taskEntry), closureContext,
        initialContextSize);
#pragma clang diagnostic pop
  }
}

#ifdef __ARM_ARCH_7K__
__attribute__((noinline))
SWIFT_CC(swiftasync) static void workaround_function_swift_task_future_waitImpl(
    OpaqueValue *result, SWIFT_ASYNC_CONTEXT AsyncContext *callerContext,
    AsyncTask *task, TaskContinuationFunction resumeFunction,
    AsyncContext *callContext) {
  // Make sure we don't eliminate calls to this function.
  asm volatile("" // Do nothing.
               :  // Output list, empty.
               : "r"(result), "r"(callerContext), "r"(task) // Input list.
               : // Clobber list, empty.
  );
  return;
}
#endif

SWIFT_CC(swiftasync)
static void swift_task_future_waitImpl(
  OpaqueValue *result,
  SWIFT_ASYNC_CONTEXT AsyncContext *callerContext,
  AsyncTask *task,
  TaskContinuationFunction *resumeFn,
  AsyncContext *callContext) {
  // Suspend the waiting task.
  auto waitingTask = swift_task_getCurrent();
  waitingTask->ResumeTask = task_future_wait_resume_adapter;
  waitingTask->ResumeContext = callContext;

  // Wait on the future.
  assert(task->isFuture());

  switch (task->waitFuture(waitingTask, callContext, resumeFn, callerContext,
                           result)) {
  case FutureFragment::Status::Executing:
    // The waiting task has been queued on the future.
#ifdef __ARM_ARCH_7K__
    return workaround_function_swift_task_future_waitImpl(
        result, callerContext, task, resumeFn, callContext);
#else
    return;
#endif

  case FutureFragment::Status::Success: {
    // Run the task with a successful result.
    auto future = task->futureFragment();
    future->getResultType().vw_initializeWithCopy(result, future->getStoragePtr());
    return resumeFn(callerContext);
  }

  case FutureFragment::Status::Error:
    swift_Concurrency_fatalError(0, "future reported an error, but wait cannot throw");
  }
}

#ifdef __ARM_ARCH_7K__
__attribute__((noinline))
SWIFT_CC(swiftasync) static void workaround_function_swift_task_future_wait_throwingImpl(
    OpaqueValue *result, SWIFT_ASYNC_CONTEXT AsyncContext *callerContext,
    AsyncTask *task, ThrowingTaskFutureWaitContinuationFunction resumeFunction,
    AsyncContext *callContext) {
  // Make sure we don't eliminate calls to this function.
  asm volatile("" // Do nothing.
               :  // Output list, empty.
               : "r"(result), "r"(callerContext), "r"(task) // Input list.
               : // Clobber list, empty.
  );
  return;
}
#endif

SWIFT_CC(swiftasync)
void swift_task_future_wait_throwingImpl(
    OpaqueValue *result, SWIFT_ASYNC_CONTEXT AsyncContext *callerContext,
    AsyncTask *task,
    ThrowingTaskFutureWaitContinuationFunction *resumeFunction,
    AsyncContext *callContext) {
  auto waitingTask = swift_task_getCurrent();
  // Suspend the waiting task.
  waitingTask->ResumeTask = task_wait_throwing_resume_adapter;
  waitingTask->ResumeContext = callContext;

#pragma clang diagnostic push
#pragma clang diagnostic ignored "-Wcast-function-type-mismatch"
  auto resumeFn = reinterpret_cast<TaskContinuationFunction *>(resumeFunction);
#pragma clang diagnostic pop

  // Wait on the future.
  assert(task->isFuture());

  switch (task->waitFuture(waitingTask, callContext, resumeFn, callerContext,
                           result)) {
  case FutureFragment::Status::Executing:
    // The waiting task has been queued on the future.
#ifdef __ARM_ARCH_7K__
    return workaround_function_swift_task_future_wait_throwingImpl(
        result, callerContext, task, resumeFunction, callContext);
#else
    return;
#endif

  case FutureFragment::Status::Success: {
    auto future = task->futureFragment();
    future->getResultType().vw_initializeWithCopy(result, future->getStoragePtr());
    return resumeFunction(callerContext, nullptr /*error*/);
  }

  case FutureFragment::Status::Error: {
    // Run the task with an error result.
    auto future = task->futureFragment();
    auto error = future->getError();
    swift_errorRetain(error);
    return resumeFunction(callerContext, error);
  }
  }
}

size_t swift::swift_task_getJobFlags(AsyncTask *task) {
  return task->Flags.getOpaqueValue();
}

// This function exists primarily for the purpose of the concurrency runtime
// unit tests and does not serve a functional purpose.
SWIFT_CC(swift)
static AsyncTask *swift_task_suspendImpl() {
  auto task = swift_task_getCurrent();
  task->flagAsSuspendedOnContinuation(nullptr);
  _swift_task_clearCurrent();
  return task;
}

SWIFT_CC(swift)
static void swift_task_enqueueTaskOnExecutorImpl(AsyncTask *task,
                                                 SerialExecutorRef executor) {
  // TODO: is 'swift_task_enqueueTaskOnExecutorImpl' used at all, outside tests?
  task->flagAsAndEnqueueOnExecutor(executor);
}

namespace continuationChecking {

#if !SWIFT_CONCURRENCY_EMBEDDED
enum class State : uint8_t { Uninitialized, On, Off };

static std::atomic<State> CurrentState;

static LazyMutex ActiveContinuationsLock;
static Lazy<std::unordered_set<AsyncTask *>> ActiveContinuations;

static bool isEnabled() {
  auto state = CurrentState.load(std::memory_order_relaxed);
  if (state == State::Uninitialized) {
    bool enabled =
        runtime::environment::concurrencyValidateUncheckedContinuations();
    state = enabled ? State::On : State::Off;
    CurrentState.store(state, std::memory_order_relaxed);
  }
  return state == State::On;
}
#endif

static void init(AsyncTask *task) {
#if !SWIFT_CONCURRENCY_EMBEDDED
  if (!isEnabled())
    return;

  LazyMutex::ScopedLock guard(ActiveContinuationsLock);
  auto result = ActiveContinuations.get().insert(task);
  auto inserted = std::get<1>(result);
  if (!inserted)
    swift_Concurrency_fatalError(
        0,
        "Initializing continuation for task %p that was already initialized.\n",
        task);
#endif
}

static void willResume(AsyncTask *task) {
#if !SWIFT_CONCURRENCY_EMBEDDED
  if (!isEnabled())
    return;

  LazyMutex::ScopedLock guard(ActiveContinuationsLock);
  auto removed = ActiveContinuations.get().erase(task);
  if (!removed)
    swift_Concurrency_fatalError(
        0,
        "Resuming continuation for task %p that is not awaited "
        "(may have already been resumed).\n",
        task);
#endif
}

} // namespace continuationChecking

SerialExecutorRef swift::getCurrentContinuationResumeExecutor() {
  auto *tracking = ExecutorTrackingInfo::current();
  if (!tracking)
    return SerialExecutorRef::generic();

  // Every executor with the generic identity resumes on the plain generic
  // executor. That drops the marker Task.immediate puts on the generic
  // executor during its synchronous start: it only stops the frame that
  // started the task from giving up its thread, and must not carry over to a
  // task resumed later, possibly on another thread.
  auto active = tracking->getActiveExecutor();
  if (active.isGeneric())
    return SerialExecutorRef::generic();
  return active;
}

SWIFT_CC(swift)
static AsyncTask *swift_continuation_initImpl(ContinuationAsyncContext *context,
                                              AsyncContinuationFlags flags) {
  context->ErrorType = 0;
  context->ErrorResult = nullptr;

  // Resume on the executor the task is suspending on, unless there's an
  // executor override. Code after the await hops back to its own isolation
  // anyway, which is then already done; and a resumer offering its thread can
  // only be taken up on it if this is the executor the task really runs on.
  //
  // The executor is recorded here rather than at the await because nothing
  // between the two can change it: they are separated only by the synchronous
  // body that receives the continuation.
  if (!flags.hasExecutorOverride())
    context->ResumeToExecutor = getCurrentContinuationResumeExecutor();

  // Code compiled with SDKs before swift_continuation_await does the await
  // inline, with a compare-exchange of the whole word from Pending. It never
  // forces the executor switch, so clear the word, flags and padding included.
  auto *syncWord = reinterpret_cast<char *>(&context->AwaitSynchronization);
  memset(syncWord, 0,
         reinterpret_cast<char *>(&context->ErrorResult) - syncWord);
  if (flags.isExecutorSwitchForced())
    context->Flags.setIsExecutorSwitchForced(true);

  // We can initialize this with a relaxed store because resumption
  // must happen-after this call.
  context->AwaitSynchronization.store(flags.isPreawaited()
                                        ? AwaitStatus::Awaited
                                        : AwaitStatus::Pending,
                                      std::memory_order_relaxed);
#if SWIFT_CONCURRENCY_TASK_TO_THREAD_MODEL
  context->Cond = nullptr;
#endif
  AsyncTask *task;

  // A preawait immediately suspends the task.
  if (flags.isPreawaited()) {
    task = swift_task_getCurrent();
    assert(task && "initializing a continuation with no current task");
    task->flagAsSuspendedOnContinuation(context);
    _swift_task_clearCurrent();
  } else {
    task = swift_task_getCurrent();
    assert(task && "initializing a continuation with no current task");
  }

  task->ResumeContext = context;
  task->ResumeTask = context->ResumeParent;

  continuationChecking::init(task);
  concurrency::trace::task_continuation_init(task, context);

  return task;
}

SWIFT_CC(swiftasync)
static void swift_continuation_awaitImpl(ContinuationAsyncContext *context) {
#ifndef NDEBUG
  auto task = swift_task_getCurrent();
  assert(task && "awaiting continuation without a task");
  assert(task->ResumeContext == context);
  assert(task->ResumeTask == context->ResumeParent);
#endif

  concurrency::trace::task_continuation_await(context);

  auto &sync = context->AwaitSynchronization;

  auto oldStatus = sync.load(std::memory_order_acquire);
  assert((oldStatus == AwaitStatus::Pending ||
          oldStatus == AwaitStatus::Resumed) &&
         "awaiting a corrupt or already-awaited continuation");

  // If the status is already Resumed, we can resume immediately.
  if (oldStatus == AwaitStatus::Resumed) {
    // Tell TSan about the acquire from the load above. The non-Resumed path
    // does this after the compare_exchange below, where the task is already
    // loaded. Here we'd have to fetch it, so skip that when TSan is off.
    if (swift::tsan::enabled())
      _swift_tsan_acquire(static_cast<Job *>(swift_task_getCurrent()));
    if (context->isExecutorSwitchForced())
      return swift_task_switch(context, context->ResumeParent,
                               context->ResumeToExecutor);
    return context->ResumeParent(context);
  }

  // Load the current task (we already did this in assertions builds).
#ifdef NDEBUG
  auto task = swift_task_getCurrent();
#endif

#if SWIFT_CONCURRENCY_TASK_TO_THREAD_MODEL
  // In the task to thread model, we do not suspend the task that is waiting on
  // the continuation resumption. Instead we simply block the thread on a
  // condition variable keep the task alive on the thread.
  //
  // This condition variable can be allocated on the stack of the blocking
  // thread - with the address of it published to the resuming thread via the
  // context.  We do this in a new scope.
  do {
  ConditionVariable Cond;

  context->Cond = &Cond;
#else /* SWIFT_CONCURRENCY_TASK_TO_THREAD_MODEL */
  // Flag the task as suspended on the continuation.
  task->flagAsSuspendedOnContinuation(context);
#endif /* SWIFT_CONCURRENCY_TASK_TO_THREAD_MODEL */

#if SWIFT_CONCURRENCY_TASK_TO_THREAD_MODEL
  // If the cmpxchg is successful, the store release also publishes the write to
  // the Cond in the ContinuationAsyncContext to any concurrent accessing
  // thread.
  //
  // If it failed, then someone concurrently resumed the continuation in which
  // case, we don't care about publishing the Cond in the
  // ContinuationAsyncContext anyway.
#endif
  // Try to transition to Awaited
  bool success =
    sync.compare_exchange_strong(oldStatus, AwaitStatus::Awaited,
                                 /*success*/ std::memory_order_release,
                                 /*failure*/ std::memory_order_acquire);

  if (success) {
#if SWIFT_CONCURRENCY_TASK_TO_THREAD_MODEL
    // This lock really protects nothing but we need to hold it
    // while calling the condition wait
    Cond.lock();

    // Condition variables can have spurious wakeups so we need to check this in
    // a do-while loop.
    do {
      Cond.wait();
      oldStatus = sync.load(std::memory_order_relaxed);
    } while (oldStatus != AwaitStatus::Resumed);

    Cond.unlock();
#else
    // If that succeeded, we have nothing to do since we've successfully
    // suspended the task
    _swift_task_clearCurrent();
    return;
#endif /* SWIFT_CONCURRENCY_TASK_TO_THREAD_MODEL */
  }

  // If it failed, it should be because someone concurrently resumed
  // (note that the compare-exchange above is strong).
  assert(oldStatus == AwaitStatus::Resumed &&
         "continuation was concurrently corrupted or awaited");

#if SWIFT_CONCURRENCY_TASK_TO_THREAD_MODEL
  // Since the condition variable is stack allocated, we don't need to do
  // anything here to clean up.  But we do have to end the scope that we
  // created the condition variable in so that it'll be destroyed before
  // we try to tail-call.
  } while (false);
#else
  task->resumeRunningAfterFailedSuspend();
#endif /* SWIFT_CONCURRENCY_TASK_TO_THREAD_MODEL */

  // Notify TSan of the acquire barrier from the compare_exchange failure path
  // above, since we'll be reading the relevant data after this.
  _swift_tsan_acquire(static_cast<Job *>(task));

  if (context->isExecutorSwitchForced())
    return swift_task_switch(context, context->ResumeParent,
                             context->ResumeToExecutor);
  return context->ResumeParent(context);
}

static void resumeTaskAfterContinuation(
    AsyncTask *task, ContinuationAsyncContext *context,
    const ContinuationResumingExecutors *resumingExecutors) {
  auto &sync = context->AwaitSynchronization;

  auto status = sync.load(std::memory_order_acquire);
  assert(status != AwaitStatus::Resumed &&
         "continuation was already resumed");

  // Make sure TSan knows that the resume call happens-before the task
  // restarting.
  _swift_tsan_release(static_cast<Job *>(task));

  // The status should be either Pending or Awaited.
  //
  // Case 1: Status is Pending
  // No one has awaited us, we just need to set it to Resumed; if that fails
  // (with a strong cmpxchg), it should be because the original thread
  // concurrently set it to Awaited, in which case, we fall into Case 2.
  //
  // Case 2: Status is Awaited
  // This is probably the more frequently hit case.
  // In task-to-thread model, we update status to be Resumed and signal the
  // waiting thread. In regular model, we immediately enqueue the task and can
  // skip updates to the continuation state since there shouldn't be a racing
  // attempt to resume the continuation.
  if (status == AwaitStatus::Pending &&
      sync.compare_exchange_strong(status, AwaitStatus::Resumed,
                                   /*success*/ std::memory_order_release,
                                   /*failure*/ std::memory_order_acquire)) {
    return;
  }
  assert(status == AwaitStatus::Awaited &&
         "detected concurrent attempt to resume continuation");
#if SWIFT_CONCURRENCY_TASK_TO_THREAD_MODEL
  // If we see status == AwaitStatus::Awaited, then we should also be
  // seeing a pointer to the cond var since we're doing a load acquire on sync
  // which pairs with the store release in swift_continuation_awaitImpl
  assert(context->Cond != nullptr);

  sync.store(AwaitStatus::Resumed, std::memory_order_relaxed);
  context->Cond->signal();
#else
  // TODO: maybe in some mode we should set the status to Resumed here
  // to make a stronger best-effort attempt to catch racing attempts to
  // resume the continuation?
  makeResumedTaskRunnable(task, context->ResumeToExecutor, resumingExecutors);
#endif /* SWIFT_CONCURRENCY_TASK_TO_THREAD_MODEL */
}

void swift::makeResumedTaskRunnable(
    AsyncTask *task, SerialExecutorRef targetExecutor,
    const ContinuationResumingExecutors *resumingExecutors) {
#if SWIFT_CONCURRENCY_TASK_TO_THREAD_MODEL
  assert(false && "Should not enqueue any tasks to execute in task-to-thread model");
#else /* SWIFT_CONCURRENCY_TASK_TO_THREAD_MODEL */
  // A resumer that passed which executors it is running on is offering its
  // thread to run the resumed task. The offer is taken only if that thread
  // belongs to the executors the task resumes on; otherwise, and when no offer
  // was made at all, the task is enqueued as usual.
  //
  // mustSwitchToRun treats an undefined task executor as the default executor
  // on both sides, so a task that resumes with no isolation and no task
  // executor preference only takes an offer of the default executor itself.
  if (resumingExecutors &&
      !mustSwitchToRun(resumingExecutors->SerialExecutor, targetExecutor,
                       resumingExecutors->TaskExecutor,
                       task->getPreferredTaskExecutor())) {
    // Make the task runnable exactly as an enqueue on targetExecutor would, but
    // run the resulting job here, as targetExecutor would after dequeuing it.
    // Going through the enqueue bookkeeping matters: if priority escalation
    // left the task linked into some executor's queue, the job is a stealer
    // rather than the task itself, and whichever of them runs first is the one
    // that starts the task.
    Job *job = task->flagAsEnqueuedOnExecutor(targetExecutor);
    _swift_tsan_acquire(static_cast<Job *>(task));

    // Set the thread up as the resumer said it is running. On an actor's
    // executor, swift_job_run would record no task executor, and the task's
    // next hop onto the actor would then see one other than its preference
    // and enqueue it again. On the generic executor, swift_job_run already
    // takes the task executor from the task's preference, which the offer
    // matched, and unlike the serial-and-task variant leaves a task without a
    // preference able to take over an idle default actor.
    if (!targetExecutor.isGeneric() &&
        resumingExecutors->TaskExecutor.isDefined())
      return swift_job_run_on_serial_and_task_executor(
          job, targetExecutor, resumingExecutors->TaskExecutor);
    return swift_job_run(job, targetExecutor);
  }

  task->flagAsAndEnqueueOnExecutor(targetExecutor);
#endif /* SWIFT_CONCURRENCY_TASK_TO_THREAD_MODEL */
}

/// Move the error in `box` into the buffer of a continuation that expects an
/// unboxed error, and record that it threw. Code compiled before typed errors
/// throws a box, which holds a `Failure`.
static void unboxContinuationError(ContinuationAsyncContext *context,
                                   /* +1 */ SwiftError *box) {
  uintptr_t typeWord = context->ErrorType;
  if (typeWord == ContinuationUnboxedErrorUnknownType)
    swift_Concurrency_fatalError(
        0, "a continuation that expects an unboxed error was resumed with a "
           "box");
  auto *errorType = reinterpret_cast<const Metadata *>(typeWord);
  auto *buffer = reinterpret_cast<OpaqueValue *>(context->ErrorResult);

  // `any Error`, the only existential that can be a `Failure`, is represented
  // by the box itself.
  if (errorType->getKind() == MetadataKind::Existential) {
    *reinterpret_cast<SwiftError **>(buffer) = box;
  } else {
    void *scratch = nullptr;
    ErrorValueResult value;
    swift_getErrorValue(box, &scratch, &value);
    // A class `Failure` can hold an instance of a subclass.
    assert((value.type == errorType || errorType->isAnyClass()) &&
           "a continuation was resumed with an error of the wrong type");
    errorType->vw_initializeWithCopy(buffer,
                                     const_cast<OpaqueValue *>(value.value));
    swift_errorRelease(box);
  }
  context->ErrorType = typeWord | ContinuationUnboxedErrorThrew;
}

namespace {

/// A continuation being resumed: either a task suspended (or about to suspend)
/// on a normal continuation, or a split continuation.
struct ResumingContinuation {
  /// The task of an ordinary continuation, or null for a split continuation.
  AsyncTask *Task;

  /// The context the result is stored into.
  ContinuationAsyncContext *Context;

  explicit ResumingContinuation(void *continuation) {
    if (auto *splitContext = getSplitContinuationContext(continuation)) {
      Task = nullptr;
      Context = splitContext;
      return;
    }

    Task = static_cast<AsyncTask *>(continuation);
    continuationChecking::willResume(Task);
    Context = static_cast<ContinuationAsyncContext *>(Task->ResumeContext);
  }

  /// Store `error` as the result if it is non-null, and resume. A normal result,
  /// or an error the compiler stored inline, must already have been stored.
  void resume(/* +1 */ SwiftError *error,
              const ContinuationResumingExecutors *resumingExecutors) {
    bool threw;
    if (Context->hasUnboxedError()) {
      if (error)
        unboxContinuationError(Context, error);
      threw = Context->ErrorType & ContinuationUnboxedErrorThrew;
    } else {
      if (error)
        Context->ErrorResult = error;
      threw = Context->ErrorResult != nullptr;
    }
    concurrency::trace::task_continuation_resume(Context, threw);
    if (Task)
      resumeTaskAfterContinuation(Task, Context, resumingExecutors);
    else
      resumeSplitContinuation(Context, resumingExecutors);
  }
};

} // end anonymous namespace

SWIFT_CC(swift)
static void swift_continuation_resumeImpl(AsyncTask *task) {
  ResumingContinuation(task).resume(/*error=*/nullptr,
                                    /*resumingExecutors=*/nullptr);
}

SWIFT_CC(swift)
static void swift_continuation_throwingResumeImpl(AsyncTask *task) {
  ResumingContinuation(task).resume(/*error=*/nullptr,
                                    /*resumingExecutors=*/nullptr);
}

SWIFT_CC(swift)
static void swift_continuation_throwingResumeWithErrorImpl(AsyncTask *task,
                                                /* +1 */ SwiftError *error) {
  ResumingContinuation(task).resume(error, /*resumingExecutors=*/nullptr);
}

SWIFT_CC(swift)
void swift::swift_continuation_resumeOnExecutors(
    AsyncTask *continuation, SerialExecutorRef serialExecutor,
    TaskExecutorRef taskExecutor) {
  // The compiler has already stored the result or the error.
  ContinuationResumingExecutors resumingExecutors{serialExecutor, taskExecutor};
  ResumingContinuation(continuation)
      .resume(/*error=*/nullptr, &resumingExecutors);
}

bool swift::swift_task_isCancelled(AsyncTask *task) {
  return task->isCancelledInCurrentContext();
}

bool swift::swift_task_isCancelledWithFlags(AsyncTask *task,
                                            swift_task_is_cancelled_flag flags) {
  if (flags & swift_task_is_cancelled_flag_TaskOnly)
    return task->isTaskCancelled();
  return task->isCancelledInCurrentContext();
}

size_t swift::swift_task_getIsCancelledWithReason(AsyncTask *task) {
  return swift_task_getIsCancelledWithReasonWithFlags(
      task, swift_task_is_cancelled_flag_TaskOnly);
}

size_t swift::swift_task_getIsCancelledWithReasonWithFlags(
    AsyncTask *task, swift_task_is_cancelled_flag flags) {
  std::optional<size_t> reason;
  if (flags & swift_task_is_cancelled_flag_TaskOnly) {
    auto status = task->_private()._status().load(std::memory_order_relaxed);
    if (status.isTaskCancelled())
      reason = status.getCancellationReason();
  } else {
    reason = task->getCancellationReasonInCurrentContext();
  }

  // The return value must encode the isCancelled and reason into one word.
  // See Concurrency.h for more details.
  constexpr size_t isCancelledBit = 1u;
  if (!reason)
    return 0;
  return isCancelledBit | (*reason << 1);
}

template <typename FunctionPtrType>
static CancellationNotificationStatusRecord*
addCancellationHandlerCommon(FunctionPtrType handler, void *context,
                             unsigned discriminator) {
  auto *task = swift_task_getCurrent();
  if (!task) {
    // Synchronous code running on a thread without a task cannot observe *task* cancellation,
    // since there is no task to cancel; so we can entirely avoid any record creation.
    return nullptr; // indicate to the remove... method, that there was no record added
  }

  void *allocation =
      swift_task_alloc(sizeof(CancellationNotificationStatusRecord));
  auto unsigned_handler = swift_auth_code(handler, discriminator);
  auto *record = ::new (allocation)
      CancellationNotificationStatusRecord(unsigned_handler, context);

  std::optional<size_t> immediateReason;
  addStatusRecordObservingCancellation(
      task, record,
      [&](std::optional<size_t> reason, ActiveTaskStatus &newStatus) {
        // We don't fire the cancellation handler here since this function
        // needs to be idempotent
        immediateReason = reason;

        // don't add the record, because that would risk triggering it from
        // task_cancel, concurrently with the record->run() we're about to do
        // below.
        return !reason;
      });

  if (immediateReason) {
    record->run(*immediateReason);

    // we have not added the record to the task because it has fired immediately,
    // and therefore we can clean it up immediately rather than wait until removeCancellationHandler
    // which would be triggered at the end of the withTaskCancellationHandler block.
    swift_task_dealloc(record);
    return nullptr; // indicate to the remove... method, that there was no task added
  }
  return record;
}

SWIFT_CC(swift)
static CancellationNotificationStatusRecord*
swift_task_addCancellationHandlerImpl(
    CancellationNotificationStatusRecord::FunctionType handler,
    void *context) {
  return addCancellationHandlerCommon(handler, context,
      SpecialPointerAuthDiscriminators::CancellationNotificationFunction);
}

SWIFT_CC(swift)
static CancellationNotificationStatusRecord*
swift_task_addCancellationHandlerWithReasonImpl(
    CancellationNotificationStatusRecord::FunctionTypeWithReason handler,
    void *context) {
  return addCancellationHandlerCommon(handler, context,
      SpecialPointerAuthDiscriminators::CancellationNotificationWithReasonFunction);
}

SWIFT_CC(swift)
static void swift_task_removeCancellationHandlerImpl(
    CancellationNotificationStatusRecord *record) {
  if (!record) {
    // seems we never added the record but have run it immediately, or there
    // was no task to add it to, so we make no attempts to remove it.
    return;
  }

  auto task = swift_task_getCurrent();
  assert(task->_private()._status().load(std::memory_order_relaxed).getInnermostRecord() == record &&
    "We expect that the popped record will be exactly first as well as that it is of the expected type");
  if (popStatusRecordOfType<CancellationNotificationStatusRecord>(task)) {
    swift_task_dealloc(record);
  }
}

SWIFT_CC(swift)
static EscalationNotificationStatusRecord*
swift_task_addPriorityEscalationHandlerImpl(
    EscalationNotificationStatusRecord::FunctionType handler,
    void *context) {
  auto *task = swift_task_getCurrent();
  if (!task) {
    // Synchronous code running on a thread without a task.
    // Without a task, there cannot be task priority escalation to react to,
    // so we don't create the handler record at all.
    return nullptr; // indicate to the remove... method, that there was no record added
  }

  void *allocation =
      swift_task_alloc(sizeof(EscalationNotificationStatusRecord));
  auto unsigned_handler = swift_auth_code(handler,
      SpecialPointerAuthDiscriminators::EscalationNotificationFunction);
  auto *record = ::new (allocation)
      EscalationNotificationStatusRecord(unsigned_handler, context);

  addStatusRecordToSelf(record, [&](ActiveTaskStatus oldStatus, ActiveTaskStatus& newStatus) {
    return true;
  });

  // Call the handler once with the task's current priority, so that an
  // escalation that happened before it was installed is not missed.
  auto status = task->_private()._status().load(std::memory_order_relaxed);
  withStatusRecordLock(task, status, [&](ActiveTaskStatus lockedStatus) {
    auto priority = lockedStatus.getStoredPriority();
    record->run(priority, priority);
  });

  return record;
}

SWIFT_CC(swift)
static void swift_task_removePriorityEscalationHandlerImpl(
    EscalationNotificationStatusRecord *record) {
  if (!record) {
    // There was no task to add the record to, so there is nothing to remove.
    return;
  }

  removeStatusRecordFromSelf(record);
  swift_task_dealloc(record);
}

SWIFT_CC(swift)
static bool swift_task_cancellationShieldPushImpl() {
  if (AsyncTask *task = swift_task_getCurrent()) {
    auto installed = task->cancellationShieldPush();
    return installed;
  }

  return false; // did not install shield
}

SWIFT_CC(swift)
static void swift_task_cancellationShieldPopImpl() {
  if (AsyncTask *task = swift_task_getCurrent()) {
    task->cancellationShieldPop();
  }
}

SWIFT_CC(swift)
static bool swift_task_hasActiveCancellationShieldImpl(AsyncTask *task) {
  return task->_private()._status().load(std::memory_order_relaxed)
      .hasCancellationShield();
}

SWIFT_CC(swift)
static NullaryContinuationJob*
swift_task_createNullaryContinuationJobImpl(
    size_t priority,
    AsyncTask *continuation) {
  auto *job = swift_cxx_newObject<NullaryContinuationJob>(swift_task_getCurrent(),
        static_cast<JobPriority>(priority), continuation);

  return job;
}

#if !SWIFT_CONCURRENCY_EMBEDDED
SWIFT_CC(swift)
void swift::swift_continuation_logFailedCheck(const char *message) {
  swift_reportError(0, message);
}
#endif

// This has moved; the implementation is now in the executor; the declaration
// needs to be here because unlike other things implemented by the executor,
// this function is a compatibility override hook.
#if SWIFT_CONCURRENCY_EMBEDDED
SWIFT_RUNTIME_ATTRIBUTE_NORETURN SWIFT_CC(swift)
static void swift_task_asyncMainDrainQueueImpl() {
  _swift_concurrency_asyncMain();
}
#else
extern "C" SWIFT_RUNTIME_ATTRIBUTE_NORETURN SWIFT_CC(swift)
void swift_task_asyncMainDrainQueueImpl();
#endif

SWIFT_CC(swift)
void (*__ptrauth_swift_concurrency_hook
          swift::swift_task_asyncMainDrainQueue_hook)(
    swift_task_asyncMainDrainQueue_original original,
    swift_task_asyncMainDrainQueue_override compatOverride) = nullptr;

SWIFT_CC(swift)
static void swift_task_startOnMainActorImpl(AsyncTask* task) {
  AsyncTask * originalTask = _swift_task_clearCurrent();
  SerialExecutorRef mainExecutor = swift_task_getMainExecutor();
  if (!swift_task_isCurrentExecutor(mainExecutor))
    swift_Concurrency_fatalError(0, "Not on the main executor");
  swift_retain(task);
  swift_job_run(task, mainExecutor);
  _swift_task_setCurrent(originalTask);
}

// ==== Load-time setup code ----------------------------------------------------
//
// The ctor below is placed here so that it must always be linked into the final
// image even if the libswift_Concurrency is linked in as a static library.

#if !SWIFT_CONCURRENCY_EMBEDDED

// Helper macros for figuring out the mangled name of a context descriptor.
#define DESCRIPTOR_MANGLING_SUFFIX_Structure Mn
#define DESCRIPTOR_MANGLING_SUFFIX_Class Mn
#define DESCRIPTOR_MANGLING_SUFFIX_Enum Mn
#define DESCRIPTOR_MANGLING_SUFFIX_Protocol Mp

#define DESCRIPTOR_MANGLING_SUFFIX_(X) X
#define DESCRIPTOR_MANGLING_SUFFIX(KIND)                                       \
  DESCRIPTOR_MANGLING_SUFFIX_(DESCRIPTOR_MANGLING_SUFFIX_##KIND)

#define DESCRIPTOR_MANGLING_(CHAR, SUFFIX) $sSc##CHAR##SUFFIX
#define DESCRIPTOR_MANGLING(CHAR, SUFFIX) DESCRIPTOR_MANGLING_(CHAR, SUFFIX)

// Declare context descriptors for all of the concurrency descriptors with
// standard manglings.
#define STANDARD_TYPE(KIND, MANGLING, TYPENAME)
#define STANDARD_TYPE_CONCURRENCY(KIND, MANGLING, TYPENAME)                    \
  extern "C" const swift::ContextDescriptor DESCRIPTOR_MANGLING(               \
      MANGLING, DESCRIPTOR_MANGLING_SUFFIX(KIND));
#include "swift/Demangling/StandardTypesMangling.def"

// Defined in Swift, redeclared here so we can register it with the runtime.
extern "C" SWIFT_CC(swift)
bool _swift_task_isCurrentGlobalActor(
  const swift::Metadata *,
  const swift::WitnessTable *,
  SWIFT_CONTEXT const swift::Metadata *
);

// Register our type descriptors with standard manglings when the concurrency
// runtime is loaded. This allows the runtime to quickly resolve those standard
// manglings.
SWIFT_ALLOWED_RUNTIME_GLOBAL_CTOR_BEGIN
__attribute__((constructor)) static void setupStandardConcurrencyDescriptors() {
  static const swift::ConcurrencyStandardTypeDescriptors descriptors = {
#define STANDARD_TYPE(KIND, MANGLING, TYPENAME)
#define STANDARD_TYPE_CONCURRENCY(KIND, MANGLING, TYPENAME)                    \
  &DESCRIPTOR_MANGLING(MANGLING, DESCRIPTOR_MANGLING_SUFFIX(KIND)),
#include "swift/Demangling/StandardTypesMangling.def"
  };
  _swift_registerConcurrencyRuntime(
      &descriptors,
      &_swift_task_isCurrentGlobalActor,
      &swift_distributed_actor_is_remote);
}
SWIFT_ALLOWED_RUNTIME_GLOBAL_CTOR_END

#endif

// ==== Back-deploy hooks -------------------------------------------------------

#define OVERRIDE_TASK COMPATIBILITY_OVERRIDE

#ifdef SWIFT_STDLIB_SUPPORT_BACK_DEPLOYMENT
/// The original COMPATIBILITY_OVERRIDE defined in CompatibilityOverride.h
/// returns the result of the impl function and override function. This results
/// in a warning emitted for noreturn functions. Overriding the override macro
/// to not return.
#define HOOKED_OVERRIDE_TASK_NORETURN(name, attrs, ccAttrs, namespace,         \
                                      typedArgs, namedArgs)                    \
  attrs ccAttrs void namespace swift_##name COMPATIBILITY_PAREN(typedArgs) {   \
    static Override_##name __ptrauth_swift_concurrency_hook Override;          \
    static swift_once_t Predicate;                                             \
    swift_once(                                                                \
        &Predicate, [](void *) { Override = getOverride_##name(); }, nullptr); \
    if (swift_##name##_hook) {                                                 \
      swift_##name##_hook(COMPATIBILITY_UNPAREN_WITH_COMMA(namedArgs)          \
                              swift_##name##Impl,                              \
                          Override);                                           \
      swift_unreachable("returned from noreturn hook");                        \
    }                                                                          \
    if (Override != nullptr)                                                   \
      Override(COMPATIBILITY_UNPAREN_WITH_COMMA(namedArgs)                     \
                   swift_##name##Impl);                                        \
    swift_##name##Impl COMPATIBILITY_PAREN(namedArgs);                         \
  }

#else // ifndef SWIFT_STDLIB_SUPPORT_BACK_DEPLOYMENT
// Call directly through to the original implementation when we don't support
// overrides.
#define HOOKED_OVERRIDE_TASK_NORETURN(name, attrs, ccAttrs, namespace,         \
                                      typedArgs, namedArgs)                    \
  attrs ccAttrs void namespace swift_##name COMPATIBILITY_PAREN(typedArgs) {   \
    if (swift_##name##_hook) {                                                 \
      swift_##name##_hook(swift_##name##Impl, nullptr);                        \
      swift_unreachable("returned from noreturn hook");                        \
    }                                                                          \
    swift_##name##Impl COMPATIBILITY_PAREN(namedArgs);                         \
  }
#endif // #else SWIFT_STDLIB_SUPPORT_BACK_DEPLOYMENT

#include "../CompatibilityOverride/CompatibilityOverrideIncludePath.h"
