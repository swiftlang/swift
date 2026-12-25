//===--- TaskStatus.cpp - Asynchronous task status tracking ---------------===//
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
// Routines for maintaining and interacting with the current state of a
// task, including tracking child tasks, deadlines, and cancellation.
//
//===----------------------------------------------------------------------===//

#include "swift/ABI/TaskStatus.h"
#include "../CompatibilityOverride/CompatibilityOverride.h"
#include "TaskPrivate.h"
#include "swift/Runtime/AtomicWaitQueue.h"
#include "swift/Runtime/Concurrency.h"
#include "swift/Runtime/ExistentialContainer.h"
#include "swift/Threading/Mutex.h"
#include "swift/Threading/Thread.h"
#include <algorithm>
#include <atomic>

using namespace swift;

inline TaskStatusRecord *
ActiveTaskStatus::getStatusRecordParent(TaskStatusRecord *ptr) {
  return ptr->getParent();
}

/**************************************************************************/
/************************* RECORD LOCK MANAGEMENT *************************/
/**************************************************************************/

/// This function grabs the status record lock of the input task and invokes
/// `fn` while holding the StatusRecordLock of the input task.
///
/// If the client of withStatusRecordLock has already loaded the status of the
/// task, they may pass it into this function to avoid a double-load.
///
/// The input `fn` is invoked once while holding the status record lock. It may
/// change the status with its own compare and swap, and releasing the lock
/// preserves that change.
///
/// The optional `statusUpdate` is invoked while releasing the StatusRecordLock
/// from the ActiveTaskStatus so that callers may make additional modifications
/// to ActiveTaskStatus flags. `statusUpdate` can be called multiple times in a
/// RMW loop and so much be idempotent.
void swift::withStatusRecordLock(
    AsyncTask *task, ActiveTaskStatus status,
    llvm::function_ref<void(ActiveTaskStatus)> fn,
    llvm::function_ref<void(ActiveTaskStatus, ActiveTaskStatus &)>
        statusUpdate) {
  // We need to acquire the lock AND set the is-locked bit in the status so that
  // other threads attempting lockless operations can atomically check whether
  // another thread holds the lock. Various operations can be done with a
  // compare and swap if nothing holds the lock, but need to wait for the lock
  // to be released if something does hold it.
  //
  // Setting the bit can't be done atomically with acquiring the lock, but
  // that's OK. If we hold the lock but haven't yet set the bit, then we haven't
  // actually done any work and other threads can operate without violating our
  // assumptions. Once we swap in the is-locked bit and begin work, any
  // in-progress lockless work will fail its compare and swap operation, retry,
  // see that the is-locked bit is now set, and then wait for the lock.
  task->_private().statusLock.lock();

  bool alreadyLocked = false;

  // `status` was loaded before we acquired the lock. If its is-locked bit is
  // not set, then we know that this thread doesn't already hold the lock.
  // However, if the is-locked bit is set, then we don't know if this thread
  // held the lock or another thread did. In that case, we reload the status
  // after acquiring the lock. If the reloaded status still has the is-locked
  // bit set, then we know it's this thread. If it doesn't, then we know it was
  // a different thread.
  if (status.isStatusRecordLocked()) {
    status = task->_private()._status().load(std::memory_order_relaxed);
    alreadyLocked = status.isStatusRecordLocked();
  }

  // If it's already locked then this thread is the thread that locked it, and
  // we can leave that bit alone here.
  if (!alreadyLocked) {
    while (true) {
      ActiveTaskStatus newStatus = status.withStatusRecordLocked();

      // The caller may be reading a record that was locklessly emplaced. The
      // CONSUME here pairs with the release in addStatusRecord to ensure the
      // record's memory is visible to this thread.
      if (task->_private()._status().compare_exchange_weak(
              status, newStatus,
              /*success*/ SWIFT_MEMORY_ORDER_CONSUME,
              /*failure*/ std::memory_order_relaxed)) {
        newStatus.traceStatusChanged(task, status, false);
        status = newStatus;
        break;
      }
    }
  }

  // We now hold the lock and we've set the bit (or the bit was already set).
  // Call the function to do the work.
  fn(status);

  while (true) {
    // If we were already locked and there's no status update, then we can skip
    // updating the status field.
    if (alreadyLocked && !statusUpdate)
      break;

    ActiveTaskStatus newStatus = status;

    // If we set the is-locked bit, clear it.
    if (!alreadyLocked) {
      newStatus = newStatus.withoutStatusRecordLocked();
    }

    // If the caller of the function wanted to modify something, let them.
    if (statusUpdate) {
      statusUpdate(status, newStatus);
    }

    // Records can only be read with the status lock held, so the lock's
    // memory barriers will ensure that a newly emplaced record will
    // be visible to any reader, and we can use relaxed ordering here.
    //
    // NOTE: this clears the is-locked bit *before* the mutex below is
    // released, and we still touch `task` afterwards (traceStatusChanged
    // and unlock). Once the bit is clear, other threads may make lock-free
    // progress on the task. Callers must therefore not have published the
    // task anywhere it could be run and destroyed (e.g. swift_task_enqueue)
    // before this point unless they hold their own refcount on it; see
    // flagAsAndEnqueueOnExecutor and swift_task_getSelfOrStealerForEnqueue.
    if (task->_private()._status().compare_exchange_weak(
            status, newStatus,
            /*success*/ std::memory_order_relaxed,
            /*failure*/ std::memory_order_relaxed)) {
      newStatus.traceStatusChanged(task, status, false);
      break;
    }
  }

  task->_private().statusLock.unlock();
}

/// A convenience version of the above for contexts that haven't already
/// done the load.
template <class Fn>
static void withStatusRecordLock(
    AsyncTask *task, Fn &&fn,
    llvm::function_ref<void(ActiveTaskStatus, ActiveTaskStatus &)>
        statusUpdate = nullptr) {
  ActiveTaskStatus status = task->_private()._status().load(std::memory_order_relaxed);
  withStatusRecordLock(
      task, status, [&](ActiveTaskStatus taskStatus) { fn(taskStatus); },
      /*statusUpdate=*/statusUpdate);
}

/**************************************************************************/
/*************************** RECORD MANAGEMENT ****************************/
/**************************************************************************/

SWIFT_CC(swift)
bool swift::addStatusRecord(AsyncTask *task, TaskStatusRecord *newRecord,
    ActiveTaskStatus& oldStatus,
    llvm::function_ref<bool(ActiveTaskStatus, ActiveTaskStatus&)> shouldAddRecord) {

  SWIFT_TASK_DEBUG_LOG("Adding %p record to task %p", newRecord, task);
  while (true) {
    if (oldStatus.isStatusRecordLocked()) {
      // If the record is locked, then acquire the lock and emplace the new
      // record with the lock held.
      return addStatusRecordWithLock(task, newRecord, oldStatus,
                                     shouldAddRecord);
    }

    // If the status record is not locked, try emplacing the new record without
    // locking.

    // Reset the parent of the new record.
    newRecord->resetParent(oldStatus.getInnermostRecord());

    ActiveTaskStatus newStatus = oldStatus.withInnermostRecord(newRecord);
    if (shouldAddRecord(oldStatus, newStatus)) {
      // We have to use a release on success to make the initialization of
      // the new record visible to another thread reading the new record.
      _swift_tsan_release(task);
      if (task->_private()._status().compare_exchange_weak(oldStatus, newStatus,
              /*success*/ std::memory_order_release,
              /*failure*/ std::memory_order_relaxed)) {
        newStatus.traceStatusChanged(task, oldStatus, false);
        return true;
      } else {
        // Retry
      }
    } else {
      return false;
    }
  }
}

SWIFT_CC(swift)
bool swift::addStatusRecord(AsyncTask *task, TaskStatusRecord *newRecord,
    llvm::function_ref<bool(ActiveTaskStatus, ActiveTaskStatus&)> shouldAddRecord) {
  auto oldStatus = task->_private()._status().load(std::memory_order_relaxed);

  return addStatusRecord(task, newRecord, oldStatus, shouldAddRecord);
}

SWIFT_CC(swift)
bool swift::addStatusRecordToSelf(TaskStatusRecord *record,
     llvm::function_ref<bool(ActiveTaskStatus, ActiveTaskStatus&)> testAddRecord) {
  return addStatusRecord(swift_task_getCurrent(), record, testAddRecord);
}

SWIFT_CC(swift)
bool swift::addStatusRecordToSelf(TaskStatusRecord *record, ActiveTaskStatus &status,
     llvm::function_ref<bool(ActiveTaskStatus, ActiveTaskStatus&)> testAddRecord) {
  return addStatusRecord(swift_task_getCurrent(), record, status, testAddRecord);
}

SWIFT_CC(swift)
bool swift::addStatusRecordWithLock(AsyncTask *task, TaskStatusRecord *newRecord,
    ActiveTaskStatus& oldStatus,
    llvm::function_ref<bool(ActiveTaskStatus, ActiveTaskStatus&)> shouldAddRecord) {
  SWIFT_TASK_DEBUG_LOG("Adding %p record to task %p with lock", newRecord, task);
  // We don't have any other work to do while holding the lock, so we pass an
  // empty function for `fn`, and give a `statusUpdate` that puts the new record
  // in place.
  bool addRecord = false;
  withStatusRecordLock(
      task, oldStatus, [](ActiveTaskStatus) {},
      [&](ActiveTaskStatus lockedStatus, ActiveTaskStatus &newStatus) {
        // Reset the parent of the new record.
        newRecord->resetParent(newStatus.getInnermostRecord());
        ActiveTaskStatus modifiedStatus =
            newStatus.withInnermostRecord(newRecord);
        addRecord = shouldAddRecord(lockedStatus, modifiedStatus);
        if (addRecord)
          newStatus = modifiedStatus;
      });
  return addRecord;
}

// Remove a status record that is not the innermost record. The status record
// lock must be held.
static void removeNonInnermostStatusRecordLocked(ActiveTaskStatus status,
                                                 TaskStatusRecord *record) {
  bool removedRecord = false;
  auto cur = status.getInnermostRecord();
  assert(status.isStatusRecordLocked());
  assert(cur != record);

  // Cut the record out.
  while (cur != nullptr) {
    auto next = cur->getParent();
    if (next == record) {
      cur->resetParent(record->getParent());
      removedRecord = true;
      break;
    }
    cur = next;
  }
  static_cast<void>(removedRecord);
  assert(removedRecord);
}

// For when we are trying to remove a record and also optionally trying to
// modify some flags in the ActiveTaskStatus at the same time.
SWIFT_CC(swift)
void swift::removeStatusRecord(AsyncTask *task, TaskStatusRecord *record,
     ActiveTaskStatus& oldStatus,
     llvm::function_ref<void(ActiveTaskStatus, ActiveTaskStatus&)>fn) {

  SWIFT_TASK_DEBUG_LOG("remove status record = %p, from task = %p",
                       record, task);

  while (true) {
    // If the record is locked, then either we wait for the lock or we own the
    // lock. Either way, acquire the status record lock and perform the removal.
    // If the record to be removed is not the innermost record, then we need to
    // acquire the lock to safely remove it.
    if (oldStatus.isStatusRecordLocked() ||
        oldStatus.getInnermostRecord() != record) {
      withStatusRecordLock(
          task, oldStatus,
          [&](ActiveTaskStatus lockedStatus) {
            // If the record is the innermost (always was, or became that way
            // while we waited) then we have to remove it in the status change
            // function, since changing the head of the list requires changing
            // the status. If it's not the innermost then we can remove it here.
            if (lockedStatus.getInnermostRecord() != record)
              removeNonInnermostStatusRecordLocked(lockedStatus, record);
          },
          [&](ActiveTaskStatus oldStatus, ActiveTaskStatus &newStatus) {
            // We're removing the innermost record, set a new status with the
            // record removed.
            if (newStatus.getInnermostRecord() == record)
              newStatus = newStatus.withInnermostRecord(record->getParent());

            if (fn) {
              fn(oldStatus, newStatus);
            }
          });
      return;
    }

    // Nobody holds the lock, and the record is the innermost record. Attempt to
    // remove it locklessly.
    auto newStatus = oldStatus.withInnermostRecord(record->getParent());

    if (fn) {
      fn(oldStatus, newStatus);
    }

    if (task->_private()._status().compare_exchange_weak(
            oldStatus, newStatus,
            /*success*/ std::memory_order_relaxed,
            /*failure*/ std::memory_order_relaxed)) {
      newStatus.traceStatusChanged(task, oldStatus, false);
      return;
    }

    // We failed to remove the record locklessly. Go back to the top and retry
    // removing it.
  }
}

// For when we are trying to remove a record but can only do
// so if a certain condition of the active task status is true
SWIFT_CC(swift)
bool swift::removeStatusRecordIf(
    AsyncTask *task, TaskStatusRecord *record, ActiveTaskStatus &oldStatus,
    llvm::function_ref<void(ActiveTaskStatus, ActiveTaskStatus &)> fn,
    llvm::function_ref<bool(ActiveTaskStatus)> condition) {

  SWIFT_TASK_DEBUG_LOG("remove status record = %p, from task = %p", record,
                       task);

  bool didRemove = false;
  while (true) {
    // If the record is locked, then either we wait for the lock or we own the
    // lock. Either way, acquire the status record lock and perform the removal.
    // If the record to be removed is not the innermost record, then we need to
    // acquire the lock to safely remove it.
    if (oldStatus.isStatusRecordLocked() ||
        oldStatus.getInnermostRecord() != record) {
      withStatusRecordLock(
          task, oldStatus,
          [&](ActiveTaskStatus lockedStatus) {
            // Now that we have locked the status, evaluate the condition
            if (!condition(lockedStatus)) {
              return;
            }
            didRemove = true;
            // If the record is the innermost (always was, or became that way
            // while we waited) then we have to remove it in the status change
            // function, since changing the head of the list requires changing
            // the status. If it's not the innermost then we can remove it here.
            if (lockedStatus.getInnermostRecord() != record) {
              removeNonInnermostStatusRecordLocked(lockedStatus, record);
            }
          },
          [&](ActiveTaskStatus oldStatus, ActiveTaskStatus &newStatus) {
            // If the condition allows us to remove
            // the record, update the ActiveTaskStatus
            if (didRemove) {
              // If this record is the innermost record,
              // set a new status with the record removed.
              if (newStatus.getInnermostRecord() == record)
                newStatus = newStatus.withInnermostRecord(record->getParent());

              // Requested status updates
              if (fn) {
                fn(oldStatus, newStatus);
              }
            }
          });
      // Taking the lock never requires a retry
      break;
    }

    // Nobody holds the lock, and the record is the
    // innermost record. Attempt to remove it locklessly.
    if (!condition(oldStatus)) {
      // Condition has decided we no longer want to attempt removal
      break;
    }

    // Remove the record
    auto newStatus = oldStatus.withInnermostRecord(record->getParent());

    // Requested status updates
    if (fn) {
      fn(oldStatus, newStatus);
    }

    if (task->_private()._status().compare_exchange_weak(
            oldStatus, newStatus,
            /*success*/ std::memory_order_relaxed,
            /*failure*/ std::memory_order_relaxed)) {
      newStatus.traceStatusChanged(task, oldStatus, false);
      didRemove = true;
      break;
    }

    // We failed to remove the record locklessly. Go back to the top and retry
    // removing it.
  }
  return didRemove;
}

// For when we are trying to remove a record and also optionally trying to
// modify some flags in the ActiveTaskStatus at the same time.
SWIFT_CC(swift)
void swift::removeStatusRecordWhere(
     AsyncTask *task,
     ActiveTaskStatus& oldStatus,
     llvm::function_ref<bool(ActiveTaskStatus, TaskStatusRecord*)> condition,
     llvm::function_ref<void(ActiveTaskStatus, ActiveTaskStatus&)> updateStatus) {
  assert(condition && "condition is required");
  SWIFT_TASK_DEBUG_LOG("remove status record where(), from task = %p",
                       task);

  // We're expected to look at the contents of the records, so we must hold the
  // status record lock to do this safely.
  bool removeInnermost = false;
  withStatusRecordLock(
      task, oldStatus,
      [&](ActiveTaskStatus status) {
        for (auto curr : status.records()) {
          // If the record is the innermost then we have to remove it in the
          // status change function, since changing the head of the list
          // requires changing the status. If it's not the innermost then we can
          // remove it here.
          //
          // We'll check the condition on the innermost record here so that we
          // only call it once on the innermost record, as callers expect it to
          // be called once per record, and the status update callback can be
          // called more than once. We hold the record lock throughout so we
          // know that the innermost record will be the same in the status
          // update callback as it was here.
          if (condition(status, curr)) {
            if (curr == status.getInnermostRecord())
              removeInnermost = true;
            else
              removeNonInnermostStatusRecordLocked(status, curr);
          }
        }
      },
      [&](ActiveTaskStatus oldStatus, ActiveTaskStatus &newStatus) {
        // Remove the innermost record here, if it's a match.
        if (removeInnermost) {
          auto *innermost = newStatus.getInnermostRecord();
          newStatus = newStatus.withInnermostRecord(innermost->getParent());
        }

        if (updateStatus) {
          updateStatus(oldStatus, newStatus);
        }
      });
}

template <typename TaskStatusRecordT>
SWIFT_CC(swift)
TaskStatusRecordT* swift::popStatusRecordOfType(AsyncTask *task) {
  TaskStatusRecordT *record = nullptr;
  bool alreadyRemovedRecord = false;
  removeStatusRecordWhere(task, [&](ActiveTaskStatus s, TaskStatusRecord *r) {
    if (alreadyRemovedRecord)
      return false;

    if (auto *match = dyn_cast<TaskStatusRecordT>(r)) {
      record = match;
      alreadyRemovedRecord = true;
      return true; // Remove this record.
    }

    return false;
  });
  return record;
}

// Convenience wrapper for when client hasn't already done the load of the
// status
SWIFT_CC(swift)
void swift::removeStatusRecord(AsyncTask *task, TaskStatusRecord *record,
     llvm::function_ref<void(ActiveTaskStatus, ActiveTaskStatus&)>fn) {
  auto oldStatus = task->_private()._status().load(std::memory_order_relaxed);
  return removeStatusRecord(task, record, oldStatus, fn);
}


SWIFT_CC(swift)
void swift::removeStatusRecordWhere(
    AsyncTask *task,
    llvm::function_ref<bool(ActiveTaskStatus, TaskStatusRecord*)> condition,
    llvm::function_ref<void(ActiveTaskStatus, ActiveTaskStatus&)>updateStatus) {
  auto status = task->_private()._status().load(std::memory_order_relaxed);
  return removeStatusRecordWhere(task, status, condition, updateStatus);
}

// Convenience wrapper for modifications on current task
SWIFT_CC(swift)
void swift::removeStatusRecordFromSelf(TaskStatusRecord *record, ActiveTaskStatus &status,
     llvm::function_ref<void(ActiveTaskStatus, ActiveTaskStatus&)>fn) {
  return removeStatusRecord(swift_task_getCurrent(), record, status, fn);
}

SWIFT_CC(swift)
void swift::removeStatusRecordFromSelf(TaskStatusRecord *record,
     llvm::function_ref<void(ActiveTaskStatus, ActiveTaskStatus&)>fn) {
  return removeStatusRecord(swift_task_getCurrent(), record, fn);
}

SWIFT_CC(swift)
void swift::updateStatusRecord(
    AsyncTask *task, TaskStatusRecord *record,
    llvm::function_ref<void(ActiveTaskStatus)> updateRecord,
    ActiveTaskStatus &status,
    llvm::function_ref<void(ActiveTaskStatus, ActiveTaskStatus &)> fn) {

  SWIFT_TASK_DEBUG_LOG("Updating status record %p of task %p", record, task);
  withStatusRecordLock(task, status, [&](ActiveTaskStatus lockedStatus) {
#ifndef NDEBUG
    bool foundRecord = false;
    for (auto cur: lockedStatus.records()) {
      if (cur == record) {
        foundRecord = true;
        break;
      }
    }
    assert(foundRecord);
#endif
    updateRecord(lockedStatus);
  }, fn);
}

SWIFT_CC(swift)
static bool swift_task_hasTaskGroupStatusRecordImpl() {
  auto task = swift_task_getCurrent();

  // a group must be in a task, so if we're not in a task...
  // then, we certainly are not in a group either!
  if (!task)
    return false;

  bool foundTaskGroupRecord = false;
  withStatusRecordLock(task, [&](ActiveTaskStatus status) {
    // Scan for the task group record within all the active records.
    for (auto record: status.records()) {
      if (record->getKind() == TaskStatusRecordKind::TaskGroup) {
        foundTaskGroupRecord = true;
        return;
      }
    }
  });

  return foundTaskGroupRecord;
}

///**************************************************************************/
///************************** TASK EXECUTORS ********************************/
///**************************************************************************/

TaskExecutorRef AsyncTask::getPreferredTaskExecutor(bool assumeHasRecord) {
  // We first check the executor preference status flag, in order to avoid
  // having to scan through the records of the task checking if there was
  // such record.
  //
  // This is an optimization in order to make the enqueue/run
  // path of a task avoid excessive work if a task had many records.
  if (!hasTaskExecutorPreferenceRecord()) {
    return TaskExecutorRef::undefined(); // "no executor preference"
  }

  TaskExecutorRef preference = TaskExecutorRef::undefined();
  ::withStatusRecordLock(this, [&](ActiveTaskStatus status) {
    for (auto record : status.records()) {
      if (record->getKind() == TaskStatusRecordKind::TaskExecutorPreference) {
        auto executorPreferenceRecord =
            cast<TaskExecutorPreferenceStatusRecord>(record);
        preference = executorPreferenceRecord->getPreferredExecutor();
        return;
      }
    }
  });

  return preference;
}

SWIFT_CC(swift)
static TaskExecutorRef
swift_task_getPreferredTaskExecutorImpl() {
  if (auto task = swift_task_getCurrent()) {
    return task->getPreferredTaskExecutor();
  }

  return TaskExecutorRef::undefined(); // "no executor preference"
}

SWIFT_CC(swift)
static TaskExecutorPreferenceStatusRecord *
swift_task_pushTaskExecutorPreferenceImpl(TaskExecutorRef taskExecutor) {
  auto task = swift_task_getCurrent();
  if (!task) {
    // we cannot push a preference if we're not in a task (including in
    // compatibility tests), so we return eagerly.
    return nullptr;
  }

  void *allocation = _swift_task_alloc_specific(
      task, sizeof(class TaskExecutorPreferenceStatusRecord));
  auto record =
      ::new (allocation) TaskExecutorPreferenceStatusRecord(
          taskExecutor,
          // we don't retain the executor by the task/record, because the "push"
          // is implemented as a scope which keeps the executor alive by itself
          // already, so we save the retain/release pair by the task doing it
          // as well. In contrast, unstructured task creation always retains
          // the executor.
          /*retainedExecutor=*/false);
  SWIFT_TASK_DEBUG_LOG("[TaskExecutorPreference] Create task executor "
                       "preference record:%p taskExecutor:%p for task:%p",
                       allocation, taskExecutor.getIdentity(), task);


  addStatusRecord(task, record,
                  [&](ActiveTaskStatus oldStatus, ActiveTaskStatus &newStatus) {
                    // We use a flag to mark a task executor preference is
                    // present in order to avoid looking for task executor
                    // records when running the task, and we know there is no
                    // task executor preference present.
                    newStatus = newStatus.withTaskExecutorPreference();

                    return true; // always add the record
                  });

  return record;
}

SWIFT_CC(swift)
static void swift_task_popTaskExecutorPreferenceImpl(
    TaskExecutorPreferenceStatusRecord *record) {
  SWIFT_TASK_DEBUG_LOG("[TaskExecutorPreference] Remove task executor "
                       "preference record %p from task:%p",
                       record, swift_task_getCurrent());
  // We keep count of how many records there are because if there is more than
  // one, it means the task status flag should still be "has task preference".
  int preferenceRecordsCount = 0;

  auto task = swift_task_getCurrent();
  if (!task)
    return;

  removeStatusRecordWhere(
      task,
      /*condition=*/[&](ActiveTaskStatus status, TaskStatusRecord *cur) {
        assert(status.hasTaskExecutorPreference() && "does not have record!");

          if (cur->getKind() == TaskStatusRecordKind::TaskExecutorPreference) {
            preferenceRecordsCount += 1;

            return preferenceRecordsCount == 1 &&
                   record == cast<TaskExecutorPreferenceStatusRecord>(cur);
          }
          return false;
      },
      /*updateStatus==*/[&](ActiveTaskStatus oldStatus, ActiveTaskStatus &newStatus) {
        if (preferenceRecordsCount == 1) {
          // if this was the last record removed, we flip the flag to off.
          assert(oldStatus.hasTaskExecutorPreference());
          newStatus = newStatus.withoutTaskExecutorPreference();
        }
      });

  swift_task_dealloc(record);
}

/**************************************************************************/
/******************************** DEADLINES *******************************/
/**************************************************************************/

#if !SWIFT_CONCURRENCY_EMBEDDED

/// Bridged Swift-side helper. Called by the runtime for each candidate
/// record whose `ClockType` metadata already pointer-equals the query
/// clock's type. Reads the record's inline-stored clock through the
/// runtime-supplied `I` (matched via metadata identity) and compares
/// identities.
///
/// Swift-side definition (in `Task+Deadline.swift`):
///
///     internal func _task_isEqualIdentifiableID<I: Identifiable>(
///       recordClockStorage: UnsafeMutableRawPointer, queryClock: I) -> Bool
///
/// The runtime passes `(recordClockStorage, queryClock, I metadata,
/// Identifiable witness)` following Swift's generic calling convention.
/// `recordClockStorage` is a pointer into the record's task-allocated
/// tail; it holds a valid `I` because push installed it via
/// `clockType->vw_initializeWithCopy`.
extern "C" SWIFT_CC(swift)
bool _task_isEqualIdentifiableID(
    OpaqueValue *recordClockStorage,
    OpaqueValue *queryClock,
    const Metadata *clockType,
    const WitnessTable *identifiableWT);
#endif // !SWIFT_CONCURRENCY_EMBEDDED

SWIFT_CC(swift)
static void
swift_task_pushDeadlineImpl(TaskDeadlineStatusRecord *record,
                            OpaqueValue *clock,
                            OpaqueValue *instant,
                            const Metadata *clockType,
                            const Metadata *instantType) {
  auto task = swift_task_getCurrent();
  assert(task && "Currently, withDeadline must be used from an async context; We may relax this in the future");

  // The record's storage lives in the caller's async frame (allocated by
  // IRGen via `emitBuiltinTaskPushDeadline`, sized for
  // `NumWords_TaskDeadline`). Placement-new the record into it and
  // store *borrowed* pointers to the caller's clock and instant values
  // - no copies. Their lifetimes are guaranteed to outlive the record
  // because the paired `swift_task_popDeadline` runs before the
  // caller's frame goes away.
  //
  // `IsOutermostDeadline` is decided under the status-record lock
  // inside `addStatusRecord`'s update closure below.
  ::new (record) TaskDeadlineStatusRecord(
      clockType, instantType,
      /*clockPtr=*/clock, /*instantPtr=*/instant,
      /*isOutermostDeadline=*/false);

  SWIFT_TASK_DEBUG_LOG("[Deadline] Create deadline record:%p for task:%p "
                       "(clockType:%p, instantType:%p)",
                       record, task, clockType, instantType);

  addStatusRecord(task, record,
                  [&](ActiveTaskStatus oldStatus, ActiveTaskStatus &newStatus) {
                    if (!oldStatus.hasDeadline()) {
                      // We are the outermost deadline on this task;
                      // remember it so the matching pop can flip the
                      // flag back off in O(1) without walking the chain.
                      record->setIsOutermostDeadline(true);
                      newStatus = newStatus.withDeadline();
                    }
                    return true; // always add the record
                  });
}

SWIFT_CC(swift)
static void swift_task_popDeadlineImpl(TaskDeadlineStatusRecord *record) {
  if (!record)
    return;

  auto task = swift_task_getCurrent();
  SWIFT_TASK_DEBUG_LOG("[Deadline] Remove deadline record:%p from task:%p",
                       record, task);
  if (!task)
    return;

  // If we're removing the "outermost" deadline, clear `HasDeadline` -
  // we know for sure there's no more deadline records left.
  bool clearHasDeadlineFlag = record->isOutermostDeadline();
  removeStatusRecordWhere(
      task,
      /*condition=*/[&](ActiveTaskStatus status, TaskStatusRecord *cur) {
        assert(status.hasDeadline() && "does not have deadline record!");
        return cur == record;
      },
      /*updateStatus=*/[&](ActiveTaskStatus oldStatus,
                            ActiveTaskStatus &newStatus) {
        if (clearHasDeadlineFlag) {
          assert(oldStatus.hasDeadline() && "Can't clear HasDeadline flag from task without deadline.");
          newStatus = newStatus.withoutDeadline();
        }
      });

  // The record's storage belongs to the caller's async frame - no
  // deallocation. The record holds only borrowed pointers, so there is
  // nothing to destroy either.
}

/// Whether `record` is the record of `parent` that the child task `child`
/// belongs to: the record of its task group, or its `async let` record.
static bool isRecordOfChildTask(TaskStatusRecord *record, AsyncTask *child) {
  switch (record->getKind()) {
  case TaskStatusRecordKind::TaskGroup:
    return child->hasGroupChildFragment() &&
           cast<TaskGroupTaskStatusRecord>(record)->getGroup() ==
               child->groupChildFragment()->getGroup();
  case TaskStatusRecordKind::ChildTask:
    for (auto cur : cast<ChildTaskStatusRecord>(record)->children())
      if (cur == child)
        return true;
    return false;
  default:
    return false;
  }
}

/// Finds the nearest deadline record of `task` or of its parent tasks for
/// which `matches` returns true. Returns a borrowed pointer to the matching
/// record's instant (which itself points into the async frame of whichever
/// ancestor task installed the deadline), or nullptr if none.
///
/// `withDeadline` runs its operation inside a cancellation scope. A
/// cancellation shield prevents the scopes outside of it from cancelling the
/// code inside of it, so that code doesn't find the deadlines outside of the
/// shield either. For a parent
/// task, only the records outside of the record that the child task belongs to
/// apply to the child.
///
/// Takes the status-record lock of each task.
static OpaqueValue *findNearestDeadline(
    AsyncTask *task,
    llvm::function_ref<bool(TaskDeadlineStatusRecord *)> matches) {
  AsyncTask *child = nullptr;
  for (auto cur = task; cur;) {
    auto status = cur->_private()._status().load(std::memory_order_relaxed);
    // We can stop our search early if the cur task definitely has no deadline,
    // since this means its parent tasks also don't have any deadline set.
    // See: AsyncTask::inheritDeadlineFrom.
    if (!status.hasDeadline())
      return nullptr;

    OpaqueValue *foundInstant = nullptr;
    bool stop = false;
    withStatusRecordLock(cur, [&](ActiveTaskStatus status) {
      bool reachedChild = child == nullptr;
      for (auto record : status.records()) {
        if (!reachedChild) {
          reachedChild = isRecordOfChildTask(record, child);
          continue;
        }
        switch (record->getKind()) {
        case TaskStatusRecordKind::CancellationShield:
          stop = true;
          return;
        case TaskStatusRecordKind::Deadline: {
          auto deadline = cast<TaskDeadlineStatusRecord>(record);
          if (matches(deadline)) {
            foundInstant = deadline->getInstantPtr();
            return;
          }
          break;
        }
        default:
          break;
        }
      }
      // The child isn't linked to the parent anymore, so none of the deadlines
      // of the parent apply to it.
      if (!reachedChild)
        stop = true;
    });
    if (foundInstant || stop)
      return foundInstant;

    // Check the parent task next
    if (!cur->hasChildFragment())
      return nullptr;
    child = cur;
    cur = cur->childFragment()->getParent();
  }
  return nullptr;
}

#if !SWIFT_CONCURRENCY_EMBEDDED
SWIFT_CC(swift)
static OpaqueValue *
swift_task_findNearestDeadlineForClockImpl(
    OpaqueValue *queryClock,
    const Metadata *clockType,
    const WitnessTable *identifiableWT,
    const WitnessTable *clockWT) {
  // `clockWT` is unused - the bridge only needs `Identifiable` - but the
  // Swift-side generic signature <C: Clock & Identifiable> forces us into
  // accepting both WT. Slot ordering follows Swift's canonical generic-sig
  // order: `Identifiable` comes before `Clock`.
  (void)clockWT;
  auto task = swift_task_getCurrent();
  if (!task)
    return nullptr;

  // Return borrowed (+0). The Swift caller in `_findNearestDeadline` copies the
  // instant out immediately; the record continues to own the storage until
  // pop.
  return findNearestDeadline(task, [&](TaskDeadlineStatusRecord *record) {
    // Fast-check: clock types must be pointer-equal.
    if (record->getClockType() != clockType)
      return false;

    // Same-clock identity check via Swift callout.
    return _task_isEqualIdentifiableID(
        /*recordClockStorage=*/record->getClockPtr(),
        /*queryClock=*/queryClock,
        /*clockType=*/clockType,
        /*identifiableWT=*/identifiableWT);
  });
}
#else
SWIFT_CC(swift)
static OpaqueValue *
swift_task_findNearestDeadlineForClockImpl(
    const Metadata *clockType,
    bool (*matches)(OpaqueValue *recordClock, void *context),
    void *context) {
  auto task = swift_task_getCurrent();
  if (!task)
    return nullptr;

  // Embedded Swift has no metadata to call `Identifiable.id` through, so the
  // caller supplies the identity comparison for its clock type. Return borrowed
  // (+0) like the non-Embedded version.
  return findNearestDeadline(task, [&](TaskDeadlineStatusRecord *record) {
    // Clock types must be pointer-equal before `matches` may read the clock.
    if (record->getClockType() != clockType)
      return false;

    return matches(record->getClockPtr(), context);
  });
}
#endif

/// Check for `Task.hasActiveDeadline`. The task status flags tell us if the
/// task definitely has no deadline installed.
SWIFT_CC(swift)
SWIFT_EXPORT_FROM(swift_Concurrency)
bool _swift_task_hasActiveDeadline() {
  auto task = swift_task_getCurrent();
  if (!task)
    return false;
  auto status = task->_private()._status().load(std::memory_order_relaxed);
  if (!status.hasDeadline())
    return false;
  // A cancellation shield prevents finding the deadlines outside of it. A
  // child task might have inherited the flag from a deadline of its parent that
  // doesn't apply to it. Otherwise the flag is enough.
  if (!status.hasCancellationShield() && !task->hasChildFragment())
    return true;
  return findNearestDeadline(
             task, [](TaskDeadlineStatusRecord *) { return true; }) != nullptr;
}

void AsyncTask::inheritDeadlineFrom(AsyncTask *parent) {
  assert(parent && "must have a parent to inherit deadline flag from");

  auto parentStatus =
      parent->_private()._status().load(std::memory_order_relaxed);
  if (!parentStatus.hasDeadline())
    return;

  auto &status = _private()._status();
  auto old = status.load(std::memory_order_relaxed);
  status.store(old.withDeadline(), std::memory_order_relaxed);
  SWIFT_TASK_DEBUG_LOG(
      "[Deadline] Inherited HasDeadline flag from parent:%p onto child:%p",
      parent, this);
}

/**************************************************************************/
/************************** CANCELLATION SCOPES **************************/
/**************************************************************************/

SWIFT_CC(swift)
static TaskCancellationScopeRecord *
swift_task_pushCancellationScopeImpl() {
  auto task = swift_task_getCurrent();
  if (!task) {
    // No current task means no scope for the record to be attached to.
    return nullptr;
  }

  void *allocation =
      _swift_task_alloc_specific(task, sizeof(class TaskCancellationScopeRecord));
  auto record = ::new (allocation) TaskCancellationScopeRecord(task);
  SWIFT_TASK_DEBUG_LOG("[TaskCancellationScope] Create scope record:%p for task:%p",
                       record, task);

  // The scope inherits the cancellation that the code creating it observes,
  // i.e. the cancellation of the enclosing scope or of the task. Checking this
  // when adding the record makes sure that a concurrent cancellation either
  // reaches the new record or is observed here.
  addStatusRecordObservingCancellation(
      task, record,
      [&](std::optional<size_t> reason, ActiveTaskStatus &newStatus) {
        if (reason)
          record->cancel(*reason);
        // Set the "has cancellation scope" flag so
        // `getObservedCancellationReason` can bail out without walking the
        // record chain when there are no scopes installed.
        // Remember if this is the outermost scope, so that the matching pop can
        // clear the flag again without walking the chain.
        record->setIsOutermostScope(!newStatus.hasTaskCancellationScope());
        newStatus = newStatus.withTaskCancellationScope();
        return true; // always add the record
      });

  return record;
}

SWIFT_CC(swift)
static void
swift_task_popCancellationScopeImpl(TaskCancellationScopeRecord *record) {
  auto task = swift_task_getCurrent();
  if (!task || !record)
    return;

  SWIFT_TASK_DEBUG_LOG("[TaskCancellationScope] Remove scope record:%p from task:%p",
                       record, task);

  // If we're removing the outermost scope, clear the "has cancellation scope"
  // flag, since no other scope remains.
  bool clearHasScopeFlag = record->isOutermostScope();
  removeStatusRecord(
      task, record,
      [&](ActiveTaskStatus oldStatus, ActiveTaskStatus &newStatus) {
        if (clearHasScopeFlag) {
          assert(oldStatus.hasTaskCancellationScope());
          newStatus = newStatus.withoutTaskCancellationScope();
        }
      });

  swift_task_dealloc(record);
}

// ==== Cancellation Shields --------------------------------------------------

bool AsyncTask::cancellationShieldPush() {
  // Always install a fresh shield record. The record's position in the
  // LIFO records order is what the cancellation of the task and of its scopes
  // consults, so nested and interleaved shields (e.g.
  // `scope { shield { scope { shield { ... } } } }`) must each get their own
  // record even when an outer shield's bit is already set. The
  // `HasActiveTaskCancellationShield` bit remains a fast-path signal for "any
  // shield present" and is only cleared once the outermost shield record has
  // popped (see `cancellationShieldPop`).
  void *allocation =
      _swift_task_alloc_specific(this, sizeof(class TaskCancellationShieldRecord));
  auto record = ::new (allocation) TaskCancellationShieldRecord();
  SWIFT_TASK_DEBUG_LOG("[TaskCancellationShield] Create shield record:%p for task:%p",
                       record, this);

  addStatusRecord(
      this, record,
      [&](ActiveTaskStatus oldStatus, ActiveTaskStatus &newStatus) {
        record->setIsOutermostShield(!oldStatus.hasCancellationShield());
        newStatus = newStatus.withCancellationShield();
        return true; // always add the record
      });

  return true;
}

void AsyncTask::cancellationShieldPop() {
  // Everything inside of the shield ended before the shield, so the shield is
  // the innermost record. Only the task itself adds records while it runs, so
  // we can read it without the lock.
  auto status = _private()._status().load(std::memory_order_relaxed);
  auto record =
      cast<TaskCancellationShieldRecord>(status.getInnermostRecord());

  // If we're removing the outermost shield, clear the
  // `HasActiveTaskCancellationShield` bit, since no other shield remains.
  bool clearShieldFlag = record->isOutermostShield();
  removeStatusRecord(
      this, record, status,
      [&](ActiveTaskStatus oldStatus, ActiveTaskStatus &newStatus) {
        if (clearShieldFlag) {
          assert(oldStatus.hasCancellationShield());
          newStatus = newStatus.withoutCancellationShield();
        }
      });

  swift_task_dealloc(record);
}


static void cancelRecordsLocked(ActiveTaskStatus status,
                                TaskStatusRecord *end, size_t reason);

SWIFT_CC(swift)
static void
swift_task_cancelCancellationScopeImpl(
    TaskCancellationScopeRecord *record, size_t flags) {
  // Cancelling a scope doesn't cancel the task itself. It cancels everything
  // inside of the scope, the same as cancelling a task cancels everything
  // inside of the task.
  //
  // Callable from any thread/task context, so we use the record's stored
  // `OwningTask` pointer rather than `swift_task_getCurrent()`.
  if (!record)
    return;

  // The low 3 bits of `flags` carry `CancellationError.Reason`'s raw value;
  // the remaining bits are reserved for future evolution and ignored here.
  size_t reason = flags & 0b111;

  auto task = record->getOwningTask();
  if (!task)
    return;

  // A scope is only cancelled once. We cancel it and everything inside of it
  // while holding the lock, so that a concurrent cancellation of the same
  // scope can't cancel the things inside of it with a different reason.
  //
  // The chain is push-ordered (innermost first); stop when we hit the scope
  // itself.
  withStatusRecordLock(task, [&](ActiveTaskStatus status) {
    if (!record->cancel(reason))
      return;
    cancelRecordsLocked(status, /*end=*/record, reason);
  });
}

SWIFT_CC(swift)
static size_t
swift_task_cancellationScopeGetIsCancelledWithReasonImpl(
    TaskCancellationScopeRecord *record) {
  // Read the record's own atomic state directly. Safe from any thread.
  if (!record)
    return 0;
  return record->getIsCancelledWithReason();
}

std::optional<size_t>
swift::getObservedCancellationReason(ActiveTaskStatus status) {
  if (status.hasTaskCancellationScope()) {
    assert(status.isStatusRecordLocked());
    for (auto record : status.records()) {
      switch (record->getKind()) {
      case TaskStatusRecordKind::CancellationShield:
        return std::nullopt;
      case TaskStatusRecordKind::TaskCancellationScope: {
        // The nearest scope decides, even if it isn't cancelled yet. A
        // cancellation of the task reaches the code inside the scope only once
        // it reached the scope.
        auto scope = cast<TaskCancellationScopeRecord>(record);
        if (scope->isCancelled())
          return scope->getReason();
        return std::nullopt;
      }
      default:
        break;
      }
    }
  }
  if (status.isTaskCancelled() && !status.hasCancellationShield())
    return status.getCancellationReason();
  return std::nullopt;
}

std::optional<size_t> swift::getObservedCancellationReason(AsyncTask *task) {
  assert(task == swift_task_getCurrent());
  auto status = task->_private()._status().load(std::memory_order_relaxed);
  if (!status.hasTaskCancellationScope())
    return getObservedCancellationReason(status);

  std::optional<size_t> reason;
  ::withStatusRecordLock(task, [&](ActiveTaskStatus lockedStatus) {
    reason = getObservedCancellationReason(lockedStatus);
  });
  return reason;
}

bool swift::addStatusRecordObservingCancellation(
    AsyncTask *task, TaskStatusRecord *record,
    llvm::function_ref<bool(std::optional<size_t>, ActiveTaskStatus &)>
        testAddRecord) {
  auto shouldAddRecord = [&](ActiveTaskStatus oldStatus,
                             ActiveTaskStatus &newStatus) {
    return testAddRecord(getObservedCancellationReason(oldStatus), newStatus);
  };

  // The cancellation of a scope doesn't change the status of the task. So if
  // the task has a scope, we have to take the lock to avoid a concurrent
  // cancellation of the scope racing with adding the record. Only the task
  // itself pushes scopes, so the "has cancellation scope" flag can't change
  // concurrently.
  auto status = task->_private()._status().load(std::memory_order_relaxed);
  if (status.hasTaskCancellationScope())
    return addStatusRecordWithLock(task, record, status, shouldAddRecord);
  return addStatusRecord(task, record, status, shouldAddRecord);
}

// Since the header would have incomplete declarations, we instead instantiate a concrete version of the function here
template SWIFT_CC(swift)
CancellationNotificationStatusRecord* swift::popStatusRecordOfType<CancellationNotificationStatusRecord>(AsyncTask *);

void AsyncTask::pushInitialTaskExecutorPreference(
    TaskExecutorRef preferredExecutor, bool owned) {
  void *allocation = _swift_task_alloc_specific(
      this, sizeof(class TaskExecutorPreferenceStatusRecord));
  auto record =
      ::new (allocation) TaskExecutorPreferenceStatusRecord(
          preferredExecutor, /*ownsExecutor=*/owned);
  SWIFT_TASK_DEBUG_LOG("[InitialTaskExecutorPreference] Create a task "
                       "preference record:%p taskExecutor:%p for task:%p",
                       record, preferredExecutor.getIdentity(), this);

  addStatusRecord(this, record,
                  [&](ActiveTaskStatus oldStatus, ActiveTaskStatus &newStatus) {
                    // We use a flag to mark a task executor preference is
                    // present in order to avoid looking for task executor
                    // records when running the task, and we know there is no
                    // task executor preference present.
                    newStatus = newStatus.withTaskExecutorPreference();

                    return true;
                  });
}

// ONLY use this method while destroying task and removing the "initial"
// preference. In all other situations prefer a balanced "push / pop" pair of
// calls.
void AsyncTask::dropInitialTaskExecutorPreferenceRecord() {
  SWIFT_TASK_DEBUG_LOG("[InitialTaskExecutorPreference] Drop initial task "
                       "preference record from task:%p",
                       this);
  assert(hasInitialTaskExecutorPreferenceRecord());

  TaskExecutorPreferenceStatusRecord *record =
      popStatusRecordOfType<TaskExecutorPreferenceStatusRecord>(this);

  assert(record && "dropInitialTaskExecutorPreferenceRecord must only be "
                   "called when there is an executor preference record");

  if (record->hasRetainedExecutor()) {
    // Release the "initial" preferred task executor, because it was
    // specifically set in a Task initializer, which retained it.
    //
    // This should not be done for withTaskExecutorPreference executors,
    // however in that case, we would not enter this function here to clean up.
    //
    // NOTE: This MUST NOT assume that the object is a swift object (and use
    // swift_release), because a dispatch_queue_t conforms to TaskExecutor,
    // and may be passed in here; in which case swift_releasing it would be
    // incorrect.
    HeapObject *executorIdentityToRelease =
        record->getPreferredExecutor().getIdentity();
    SWIFT_TASK_DEBUG_LOG("Destroying executor %p", executorIdentityToRelease);
    swift_unknownObjectRelease(executorIdentityToRelease);
  }

  _swift_task_dealloc_specific(this, record);
}

/******************************************************************************/
/************************** TASK NAMING ***************************************/
/******************************************************************************/

#if SWIFT_CONCURRENCY_EMBEDDED
// Disabling optimizations on this function prevents LLVM from translating it
// into a strlen() call.
__attribute__((noinline, optnone))
static size_t swift_strlen(const char *text) {
  size_t count = 0;
  for (auto p = text; *p != 0; ++p) {
    ++count;
  }
  return count;
}

static void swift_strcpy(char *dst, const char *src) {
  while (*src != 0) {
    *dst++ = *src++;
  }
  *dst = 0;
}

#else
static size_t swift_strlen(const char *text) {
  return strlen(text);
}
#endif

void AsyncTask::initializeTaskName(const char *_taskName) {
  assert(_taskName && "Task name must not be null!");
  assert(hasTaskName() &&
         "Attempted to initialize the task name fragment but the task has no "
         "initial task name flag!");

  // The name fragment is tail-allocated on the task, but the actual name string
  // we allocate on the task local allocator;
  //
  // The task name string therefore must respect stack discipline and must be
  // the first allocation made on the task-local allocator, as it will be the
  // last thing we destroy.
  auto taskNameLen = swift_strlen(_taskName);
  char *taskNameCopy = reinterpret_cast<char *>(
      _swift_task_alloc_specific(this, taskNameLen + 1 /*null terminator*/));
#if SWIFT_CONCURRENCY_EMBEDDED
  swift_strcpy(taskNameCopy, _taskName);
#elif defined(_WIN32)
  static_cast<void>(strncpy_s(taskNameCopy, taskNameLen + 1,
                              _taskName, _TRUNCATE));
#else
  (void) strncpy(/*dst=*/taskNameCopy, /*src=*/_taskName, taskNameLen);
  taskNameCopy[taskNameLen] = '\0'; // make sure we null-terminate
#endif

  nameFragment()->setName(taskNameCopy, taskNameLen);
  SWIFT_TASK_DEBUG_LOG("[TaskName] Initialize name slot for task:%p, name:%s",
                       this, taskNameCopy);
}

const char*
AsyncTask::getTaskName() {
  if (!hasTaskName())
    return nullptr;

  // Reads are trivial, no locking or record walks are involved;
  // Just get the name fragment and pointed at name string.
  return nameFragment()->getName();
}

/**************************************************************************/
/************************** CHILD TASK MANAGEMENT *************************/
/**************************************************************************/

// ==== Child tasks ------------------------------------------------------------

/// Called in the path of linking a child into a parent/group synchronously with
/// the parent task. The caller makes sure that computing `cancellationReason`
/// and linking the child is atomic with the cancellation of the parent.
SWIFT_CC(swift)
void swift::updateNewChildWithParentState(
    AsyncTask *child, ActiveTaskStatus parentStatus,
    std::optional<size_t> cancellationReason) {
  // We can take the fast path of just modifying the ActiveTaskStatus in the
  // child task since we know it cannot be accessed by anyone else yet -- it
  // hasn't been linked in. There should be no status records yet: the task
  // name now lives in a tail-allocated `NameFragment`, not on the chain.
  // Avoids the extra logic in `swift_task_cancel` and `swift_task_escalate`
  auto oldChildTaskStatus =
      child->_private()._status().load(std::memory_order_relaxed);
  assert(oldChildTaskStatus.getInnermostRecord() == NULL &&
         "child task should have no records yet");

  auto newChildTaskStatus = oldChildTaskStatus;

  if (cancellationReason)
    newChildTaskStatus = newChildTaskStatus.withCancelled(*cancellationReason);

  // Propagate max priority of parent to child task's active status
  JobPriority pri = parentStatus.getStoredPriority();
  newChildTaskStatus =
      newChildTaskStatus.withNewPriority(withUserInteractivePriorityDowngrade(pri));

  child->_private()._status().store(newChildTaskStatus, std::memory_order_relaxed);
}

SWIFT_CC(swift)
static void swift_taskGroup_attachChildImpl(TaskGroup *group,
                                            AsyncTask *child) {

  // We are always called from the context of the parent
  //
  // Acquire the status record lock of parent - we want to synchronize with
  // concurrent cancellation or escalation as we're adding new tasks to the
  // group.
  auto parent = child->childFragment()->getParent();
  assert(parent == swift_task_getCurrent());

  withStatusRecordLock(parent, [&](ActiveTaskStatus parentStatus) {
    group->addChildTask(child);

    // A child task belongs to its task group, no matter where it is added to
    // the group. So it starts out cancelled if the group is cancelled. The
    // cancellation of the task or of a scope reaches the child through the
    // group. We hold the lock of the parent, so a concurrent cancellation
    // either already cancelled the group or reaches the new child.
    std::optional<size_t> cancellationReason;
    if (group->isCancelled())
      cancellationReason = group->getCancellationReason();
    updateNewChildWithParentState(child, parentStatus, cancellationReason);
  });
}

void swift::_swift_taskGroup_detachChild(TaskGroup *group,
                                         AsyncTask *child) {
  // We are called synchronously from the perspective of the owning task.
  // That doesn't necessarily mean the owning task *is* the current task,
  // though, just that it's not concurrently running.
  auto parent = child->childFragment()->getParent();

  ::withStatusRecordLock(
      parent, [&](ActiveTaskStatus unused) { group->removeChildTask(child); });
}

/// Cancel the task group and all the child tasks that belong to `group`.
///
/// The caller must guarantee that this is called while holding the owning
/// task's status record lock.
void swift::_swift_taskGroup_cancel(TaskGroup *group, size_t reason) {
  (void) group->statusCancel(reason);

  // Because only the owning task of the task group can modify the
  // child list of a task group status record, and it can only do so
  // while holding the owning task's status record lock, we do not need
  // any additional synchronization within this function.
  for (auto childTask : group->getTaskRecord()->children())
    swift_task_cancelWithFlags(childTask, reason);
}

/// Cancel the task group and all the child tasks that belong to `group`.
///
/// The caller must guarantee that this is called from the owning task.
void swift::_swift_taskGroup_cancel_unlocked(TaskGroup *group,
                                             AsyncTask *owningTask,
                                             size_t reason) {
  // Early out. If there are no children, there's nothing to do. We can safely
  // check this without locking, since this can only be concurrently mutated
  // from a child task. If there are no children then no more can be added.
  if (!group->getTaskRecord()->getFirstChild())
    return;

  ::withStatusRecordLock(owningTask, [&group, reason](ActiveTaskStatus status) {
    _swift_taskGroup_cancel(group, reason);
  });
}

/**************************************************************************/
/****************************** CANCELLATION ******************************/
/**************************************************************************/

/// Calls `fn` for every record in `status` that comes before `end` and that is
/// not inside a cancellation shield. Pass `nullptr` for `end` to visit the
/// whole chain.
///
/// A cancellation shield prevents the cancellation of everything outside of it
/// from reaching everything inside of it. Since the chain is innermost first,
/// the records inside a shield are the records before the outermost shield.
/// The caller must hold the status record lock.
template <typename Fn>
static void forEachRecordOutsideShieldsLocked(ActiveTaskStatus status,
                                              TaskStatusRecord *end, Fn &&fn) {
  assert(status.isStatusRecordLocked());
  TaskStatusRecord *outermostShield = nullptr;
  for (auto cur : status.records()) {
    if (cur == end)
      break;
    if (cur->getKind() == TaskStatusRecordKind::CancellationShield)
      outermostShield = cur;
  }

  bool shielded = outermostShield != nullptr;
  for (auto cur : status.records()) {
    if (cur == end)
      break;
    if (cur == outermostShield) {
      shielded = false;
      continue;
    }
    if (!shielded)
      fn(cur);
  }
}

/// Perform any cancellation actions required by the given record. The
/// `reason` is threaded through so child tasks inherit the parent's
/// cancellation reason.
static void performCancellationAction(TaskStatusRecord *record, size_t reason) {
  switch (record->getKind()) {
  // Child tasks need to be recursively cancelled.
  case TaskStatusRecordKind::ChildTask: {
    auto childRecord = cast<ChildTaskStatusRecord>(record);
    for (AsyncTask *child: childRecord->children())
      swift_task_cancelWithFlags(child, reason);
    return;
  }

  // Task groups need their children to be cancelled. This also cancels the
  // group itself, so that child tasks added later start out cancelled.
  case TaskStatusRecordKind::TaskGroup: {
    auto groupRecord = cast<TaskGroupTaskStatusRecord>(record);
    _swift_taskGroup_cancel(groupRecord->getGroup(), reason);
    return;
  }

  // Cancellation notifications need to be called.
  case TaskStatusRecordKind::CancellationNotification: {
    auto notification = cast<CancellationNotificationStatusRecord>(record);
    notification->run(reason);
    return;
  }

  // Escalation notifications can be ignored.
  case TaskStatusRecordKind::EscalationNotification:
    return;

  // No cancellation action needs to be taken for dependency status records
  case TaskStatusRecordKind::TaskDependency:
    break;

  // Cancellation has no impact on executor preference.
  case TaskStatusRecordKind::TaskExecutorPreference:
    break;

  // Deadline records themselves take no cancellation action.
  case TaskStatusRecordKind::Deadline:
    break;

  // Scopes are cancelled before all other records, see `cancelRecordsLocked`.
  case TaskStatusRecordKind::TaskCancellationScope:
    break;

  // Shield records take no cancellation action. The walk skips the records
  // inside of a shield.
  case TaskStatusRecordKind::CancellationShield:
    break;

  // This should never be found, but the compiler complains if we don't check.
  case TaskStatusRecordKind::First_Reserved:
    break;
  }

  // Other cases can fall through here and be ignored.
  // FIXME: allow dynamic extension/correction?
}

/// Returns the reason of the nearest scope around `record` that comes before
/// `end`, or `reason` if there is none. The scopes must already be cancelled.
static size_t getReasonOfNearestScope(TaskStatusRecord *record,
                                      TaskStatusRecord *end, size_t reason) {
  for (auto cur = record->getParent(); cur && cur != end;
       cur = cur->getParent()) {
    if (auto scope = dyn_cast<TaskCancellationScopeRecord>(cur))
      return scope->getReason();
  }
  return reason;
}

/// Cancels everything in `status` that comes before `end`, except for the
/// records inside a cancellation shield. Pass `nullptr` for `end` to cancel
/// all records. The caller must hold the status record lock.
///
/// This is the same for cancelling a task and cancelling a scope, since a
/// scope behaves like an inline child task.
static void cancelRecordsLocked(ActiveTaskStatus status,
                                TaskStatusRecord *end, size_t reason) {
  // The cancellation must reach a scope before the things inside of it.
  // Otherwise a cancellation handler inside of the scope could cancel the scope
  // with a different reason before we reach it. So we cancel the scopes first,
  // before we run any cancellation handler.
  forEachRecordOutsideShieldsLocked(status, end, [&](TaskStatusRecord *cur) {
    if (auto scope = dyn_cast<TaskCancellationScopeRecord>(cur))
      scope->cancel(reason);
  });

  // The first cancellation that reached a scope decides the reason of
  // everything inside of it. A cancellation handler might cancel an outer scope
  // while we walk, which then reaches the things inside of the scopes that we
  // cancelled above.
  forEachRecordOutsideShieldsLocked(status, end, [&](TaskStatusRecord *cur) {
    if (isa<TaskCancellationScopeRecord>(cur))
      return;
    performCancellationAction(cur,
                              getReasonOfNearestScope(cur, end, reason));
  });
}

SWIFT_CC(swift)
static void swift_task_cancelImpl(AsyncTask *task) {
  swift_task_cancelWithFlags(task, /*unspecified=*/0);
}

SWIFT_CC(swift)
static void swift_task_cancelWithFlagsImpl(AsyncTask *task, size_t flags) {
  // The low 3 bits of `flags` carry `CancellationError.Reason`'s raw value;
  // the remaining bits are reserved for future evolution and ignored here.
  size_t reason = flags & 0b111;
  SWIFT_TASK_DEBUG_LOG("cancel task = %p (flags=%zu, reason=%zu)", task, flags,
                       reason);

  auto oldStatus = task->_private()._status().load(std::memory_order_relaxed);
  auto newStatus = oldStatus;
  while (true) {
    // Are we already cancelled? A task is only cancelled once, even if a
    // cancellation shield is active. Otherwise a second cancellation would
    // change the reason of the first one.
    if (oldStatus.isTaskCancelled()) {
      return;
    }

    // Set cancelled bit and reason bit atomically (first cancel wins on
    // reason). Also handle the case where the status record lock is held -
    // the flag is set regardless.
    newStatus = oldStatus.withCancelled(reason);

    // consume here pairs with the release in addStatusRecord.
    if (task->_private()._status().compare_exchange_weak(oldStatus, newStatus,
            /*success*/ SWIFT_MEMORY_ORDER_CONSUME,
            /*failure*/ std::memory_order_relaxed)) {
      _swift_tsan_consume(task);
      break;
    }
  }

  newStatus.traceStatusChanged(task, oldStatus, false);
  if (newStatus.getInnermostRecord() == nullptr) {
    // No records, nothing to propagate
    return;
  }

  withStatusRecordLock(task, newStatus, [&](ActiveTaskStatus status) {
    cancelRecordsLocked(status, /*end=*/nullptr, reason);
  });
}

/**************************************************************************/
/******************************* ESCALATION *******************************/
/**************************************************************************/

/// Perform any escalation actions required by the given record.
static void performEscalationAction(AsyncTask *task, TaskStatusRecord *record,
                                    JobPriority oldPriority,
                                    JobPriority newPriority) {
  switch (record->getKind()) {
  // Child tasks need to be recursively escalated.
  case TaskStatusRecordKind::ChildTask: {
    auto childRecord = cast<ChildTaskStatusRecord>(record);
    for (AsyncTask *child: childRecord->children())
      swift_task_escalate(child, newPriority);
    return;
  }
  case TaskStatusRecordKind::TaskGroup: {
    auto childRecord = cast<TaskGroupTaskStatusRecord>(record);
    for (AsyncTask *child: childRecord->children())
      swift_task_escalate(child, newPriority);
    return;
  }

  // Escalation notifications need to be called.
  case TaskStatusRecordKind::EscalationNotification:  {
    auto notification =
      cast<EscalationNotificationStatusRecord>(record);
    SWIFT_TASK_DEBUG_LOG("[Dependency] Trigger task escalation handler record %p, escalate from %#x to %#x",
                         record, oldPriority, newPriority);
    notification->run(oldPriority, newPriority);
    return;
  }

  case TaskStatusRecordKind::TaskDependency: {
    auto dependencyRecord = cast<TaskDependencyStatusRecord>(record);
    SWIFT_TASK_DEBUG_LOG("[Dependency] Escalating a task dependency record %p from %#x to %#x",
                    record, oldPriority, newPriority);
    dependencyRecord->performEscalationAction(task, oldPriority, newPriority);
    return;
  }

  // Cancellation notifications can be ignore.
  case TaskStatusRecordKind::CancellationNotification:
    return;
  /// Executor preference we can ignore.
  case TaskStatusRecordKind::TaskExecutorPreference:
    return;
  // Deadline records do not participate in priority escalation.
  case TaskStatusRecordKind::Deadline:
    return;
  // Cancellation scopes do not participate in priority escalation.
  case TaskStatusRecordKind::TaskCancellationScope:
    return;
  // Cancellation shields do not participate in priority escalation.
  case TaskStatusRecordKind::CancellationShield:
    return;
  // This should never be found, but the compiler complains if we don't check.
  case TaskStatusRecordKind::First_Reserved:
    break;
  }

  // Other cases can fall through here and be ignored.
  // FIXME: allow dynamic extension/correction?
}

namespace {
enum class EscalateStatusResult {
  Escalated,
  NothingToDo,
  HasRecords,
};
} // end anonymous namespace

/// Raise the priority stored in the task's status to `newPriority`. On return,
/// `oldStatus` is the status that was replaced (or that made escalation
/// unnecessary) and `newStatus` is the status now stored.
///
/// With `lockFreeOnly`, give up when the task has status records, because
/// the caller must hold the status record lock to escalate it.
static EscalateStatusResult escalateStatus(AsyncTask *task,
                                           ActiveTaskStatus &oldStatus,
                                           ActiveTaskStatus &newStatus,
                                           JobPriority newPriority,
                                           bool lockFreeOnly) {
  while (true) {
    auto oldPriority = oldStatus.getStoredPriority();

    // Fast path: check that the stored priority is already at least
    // as high as the desired priority.
    if (oldPriority >= newPriority) {
      SWIFT_TASK_DEBUG_LOG("Task is already at %#zx priority", oldPriority);
      return EscalateStatusResult::NothingToDo;
    }

    if (lockFreeOnly && oldStatus.getInnermostRecord() != nullptr)
      return EscalateStatusResult::HasRecords;

    if (oldStatus.isRunning()) {
      // Regardless of whether status record is locked or not, update the
      // priority and RO bit on the task status
      newStatus = oldStatus.withEscalatedPriority(newPriority);
    } else if (oldStatus.isComplete()) {
      // We raced with concurrent completion, nothing to escalate
      SWIFT_TASK_DEBUG_LOG("Escalated a task %p which had completed, do nothing", task);
      return EscalateStatusResult::NothingToDo;
    } else {
      // Task is suspended or enqueued.
      newStatus = oldStatus.withNewPriority(newPriority);
    }

    // consume here pairs with the release in addStatusRecord.
    if (task->_private()._status().compare_exchange_weak(oldStatus, newStatus,
            /* success */ SWIFT_MEMORY_ORDER_CONSUME,
            /* failure */ std::memory_order_relaxed)) {
      _swift_tsan_consume(task);
      return EscalateStatusResult::Escalated;
    }
  }
}

static void overrideRunningTask(AsyncTask *task, ActiveTaskStatus newStatus,
                                JobPriority oldPriority,
                                JobPriority newPriority) {
  if (newStatus.isRunning()) {
#if SWIFT_CONCURRENCY_ENABLE_PRIORITY_ESCALATION
    // The task is running, escalate the thread that is running it.
    ActiveTaskStatus *taskStatus;
    dispatch_lock_t *executionLock;

    taskStatus = (ActiveTaskStatus *) &task->_private()._status();
    executionLock = (dispatch_lock_t *) ((char*)taskStatus + ActiveTaskStatus::executionLockOffset());

    SWIFT_TASK_DEBUG_LOG("[Override] Escalating %p which is running on %#x from %#x to %#x",
                         task, newStatus.currentExecutionLockOwner(),
                         oldPriority, newPriority);
    swift_dispatch_lock_override_start_with_debounce(
        executionLock, newStatus.currentExecutionLockOwner(), (qos_class_t) newPriority);
#endif
  } else {
    //  Task is not running, it's either enqueued waiting to run or suspended
    //
    // When tasks are enqueued on any executor, they will have an
    // EnqueuedOnExecutor TaskDependencyStatusRecord which will have
    // performEscalationAction called on it. This will call
    // swift_executor_escalate which will enqueue a stealer if needed.
    SWIFT_TASK_DEBUG_LOG("[Override] Escalating %p which isn't running", task);
  }
}

SWIFT_CC(swift)
JobPriority
static swift_task_escalateImpl(AsyncTask *task, JobPriority newPriority) {
  SWIFT_TASK_DEBUG_LOG("Escalating %p to %#zx priority", task, newPriority);
  auto oldStatus = task->_private()._status().load(std::memory_order_relaxed);
  auto newStatus = oldStatus;

  switch (escalateStatus(task, oldStatus, newStatus, newPriority,
                         /*lockFreeOnly=*/true)) {
  case EscalateStatusResult::NothingToDo:
    return oldStatus.getStoredPriority();
  case EscalateStatusResult::Escalated:
    overrideRunningTask(task, newStatus, oldStatus.getStoredPriority(),
                        newPriority);
    return newStatus.getStoredPriority();
  case EscalateStatusResult::HasRecords:
    break;
  }

  // The task has status records. Raise the priority while holding the status
  // record lock, so the records notified are exactly the ones present when the
  // priority changed. Otherwise the task can see the new priority and add a
  // record that is then notified of an escalation that predates it, or remove
  // one before it hears about an escalation within its scope.
  JobPriority result;
  withStatusRecordLock(task, oldStatus, [&](ActiveTaskStatus status) {
    oldStatus = status;
    if (escalateStatus(task, oldStatus, newStatus, newPriority,
                       /*lockFreeOnly=*/false) !=
        EscalateStatusResult::Escalated) {
      result = oldStatus.getStoredPriority();
      return;
    }

    auto oldPriority = oldStatus.getStoredPriority();
    overrideRunningTask(task, newStatus, oldPriority, newPriority);

    SWIFT_TASK_DEBUG_LOG(
        "[Override] Escalating %p which has status records from %#x to %#x",
        task, oldPriority, newPriority);

    // Notify with the priority as of taking the lock rather than the one we
    // escalated to, so that the last notification a record receives always
    // carries the task's current priority.
    auto notifiedPriority =
        std::max(newPriority, newStatus.getStoredPriority());

    // We know that none of the escalation actions will recursively
    // modify the task status record list by adding or removing task records
    for (auto cur: newStatus.records()) {
      performEscalationAction(task, cur, oldPriority, notifiedPriority);
    }
    result = newStatus.getStoredPriority();
  });

  return result;
}

void TaskDependencyStatusRecord::performEscalationAction(
    AsyncTask *task, JobPriority oldPriority, JobPriority newPriority) {
  switch (this->DependencyKind) {
    case WaitingOnTask:
      SWIFT_TASK_DEBUG_LOG("[Dependency] Escalate dependent task %p noted in %p record",
        this->DependentOn.Task, this);
      swift_task_escalate(this->DependentOn.Task, newPriority);
      break;
    case WaitingOnContinuation:
      // We can't do anything meaningful to escalate this since we don't know
      // who will resume the continuation
      SWIFT_TASK_DEBUG_LOG("[Dependency] Escalate dependent continuation %p noted in %p record -- do nothing",
        this->DependentOn.Continuation, this);
      break;
    case WaitingOnTaskGroup:
      // If a task is being escalated while waiting on a task group, the task
      // should also have a TaskGroupTaskStatusRecord and the escalation
      // action on that record should do the needful to propagate the
      // escalation to the child tasks. We can short-circuit here.
      SWIFT_TASK_DEBUG_LOG("[Dependency] Escalate dependent taskgroup %p noted in %p record -- do nothing",
        this->DependentOn.TaskGroup, this);
      break;
    case EnqueuedOnExecutor:
      SWIFT_TASK_DEBUG_LOG("[Dependency] Escalate dependent executor %p noted "
                           "in %p record from %#x to %#x",
                           (void *)this->DependentOn.Executor.getIdentity(),
                           (void *)this, oldPriority, newPriority);
      swift_executor_escalate(this->DependentOn.Executor, task, newPriority);
      break;
  }
}

AsyncTask *TaskDependencyStatusRecord::getNextWaitingTask() {
  assert(this->DependencyKind == WaitingOnTask);
  return this->NextWaitingTask;
}

void TaskDependencyStatusRecord::setNextWaitingTask(AsyncTask *task) {
  assert(this->DependencyKind == WaitingOnTask);
  this->NextWaitingTask = task;
}

#define OVERRIDE_TASK_STATUS COMPATIBILITY_OVERRIDE
#include "../CompatibilityOverride/CompatibilityOverrideIncludePath.h"
