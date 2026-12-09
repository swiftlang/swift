//===----------------------------------------------------------------------===//
//
// This source file is part of the Swift.org open source project
//
// Copyright (c) 2021 - 2025 Apple Inc. and the Swift project authors
// Licensed under Apache License v2.0 with Runtime Library Exception
//
// See https://swift.org/LICENSE.txt for license information
// See https://swift.org/CONTRIBUTORS.txt for the list of Swift project authors
//
//===----------------------------------------------------------------------===//

import Swift

/// A service that can execute jobs.
@available(SwiftStdlib 5.1, *)
public protocol Executor: AnyObject, Sendable {

  // Since lack move-only type support in the SWIFT_STDLIB_TASK_TO_THREAD_MODEL_CONCURRENCY configuration
  // Do not deprecate the UnownedJob enqueue in that configuration just yet - as we cannot introduce the replacements.
  #if !SWIFT_STDLIB_TASK_TO_THREAD_MODEL_CONCURRENCY
  @available(SwiftStdlib 5.1, *)
  #endif // !SWIFT_STDLIB_TASK_TO_THREAD_MODEL_CONCURRENCY
  func enqueue(_ job: UnownedJob)

  // Cannot introduce these methods in SWIFT_STDLIB_TASK_TO_THREAD_MODEL_CONCURRENCY
  // since it lacks move-only type support.
  #if !SWIFT_STDLIB_TASK_TO_THREAD_MODEL_CONCURRENCY
  @available(StdlibDeploymentTarget 5.9, *)
  @available(*, deprecated, message: "Implement 'enqueue(_: consuming ExecutorJob)' instead")
  func enqueue(_ job: consuming Job)
  #endif // !SWIFT_STDLIB_TASK_TO_THREAD_MODEL_CONCURRENCY

  #if !SWIFT_STDLIB_TASK_TO_THREAD_MODEL_CONCURRENCY
  @available(StdlibDeploymentTarget 5.9, *)
  func enqueue(_ job: consuming ExecutorJob)
  #endif // !SWIFT_STDLIB_TASK_TO_THREAD_MODEL_CONCURRENCY
}

#if !$Embedded && !SWIFT_STDLIB_TASK_TO_THREAD_MODEL_CONCURRENCY

/// Represents the time at which a job should be scheduled.
///
/// A `SchedulingExecutorFireTime` is either relative or absolute, and
/// provides methods to convert to relative or absolute as required by its
/// user.
@_spi(ExperimentalScheduling)
@available(StdlibDeploymentTarget 6.5, *)
public enum SchedulingExecutorFireTime<C: Clock> {
  /// A relative time.
  case after(C.Duration)

  /// An absolute time.
  case at(C.Instant)

  /// Return the duration from now until the fire time.
  public func asDuration(clock: C) -> C.Duration {
    switch self {
    case let .after(duration):
      return duration
    case let .at(instant):
      return clock.now.duration(to: instant)
    }
  }

  /// Return the absolute time represented by the fire time.
  public func asInstant(clock: C) -> C.Instant {
    switch self {
    case let .after(duration):
      return clock.now.advanced(by: duration)
    case let .at(instant):
      return instant
    }
  }
}

@_spi(ExperimentalScheduling)
@available(StdlibDeploymentTarget 6.5, *)
extension SchedulingExecutorFireTime: Sendable {}

@_spi(ExperimentalScheduling)
@available(StdlibDeploymentTarget 6.5, *)
extension SchedulingExecutorFireTime: Equatable {
  /// Two fire times are equal if they are both relative to now and have equal
  /// durations, or are both absolute and have equal instants.  A relative time
  /// is never equal to an absolute time, even if they happen to describe the
  /// same moment, since that depends on what time it is.
  public static func == (lhs: Self, rhs: Self) -> Bool {
    switch (lhs, rhs) {
    case let (.after(a), .after(b)):
      return a == b
    case let (.at(a), .at(b)):
      return a == b
    default:
      return false
    }
  }
}

@_spi(ExperimentalScheduling)
@available(StdlibDeploymentTarget 6.5, *)
extension SchedulingExecutorFireTime: Hashable where C.Duration: Hashable {
  public func hash(into hasher: inout Hasher) {
    switch self {
    case let .after(duration):
      hasher.combine(0 as UInt8)
      hasher.combine(duration)
    case let .at(instant):
      hasher.combine(1 as UInt8)
      hasher.combine(instant)
    }
  }
}

/// The result of cancelling a scheduled job; see
/// `JobCanceller.cancel(jobWithToken:)`.
///
/// This is not to be ignored.  If it is `.removed`, it has the job, which nothing
/// else will run.
@_spi(ExperimentalScheduling)
@available(StdlibDeploymentTarget 6.5, *)
public enum JobCancellationResult: ~Copyable {
  /// The scheduler took the job off its timer and has given it back.  The
  /// caller owns it, and has to run it, enqueue it, or (if it made it, and has
  /// no use for it) dispose of it.
  case removed(ExecutorJob)

  /// The scheduler is running the job early, or will promptly, or it has
  /// already started, or finished, or been cancelled.  The caller has nothing to
  /// do for it, other than wait for it if it needs it to be gone.
  case cancelled
}

/// Something that can cancel or escalate a job that it scheduled.
///
/// Every `SchedulingExecutor` is one.  A `Clock` that schedules work itself
/// (see `SchedulingClock`) can conform to this as well, if it needs to be the
/// target of the tokens that it hands out.
///
/// Because `JobCanceller` is class-bound, a `Clock` that keeps jobs itself will
/// need to be a class.  This has no effect for `Executor` implementations,
/// because `Executor` is already class-bound.  (A non-class-bound existential
/// is five words; requiring `JobCanceller` to be class-bound reduces that to
/// two, which makes each token smaller.)
///
/// ### Implementing `cancel` and `escalate`
///
/// `cancel` and `escalate` can both be called from arbitrary threads, and in
/// particular they may be called within a task's cancellation or escalation
/// handlers.
///
/// Because the concurrency runtime runs these handlers with the task's status
/// record lock held, there are a number of restrictions on what implementations
/// may safely do within these methods.  Therefore:
///
/// * Avoid taking locks within these methods.  Remember that you can use
///   atomics instead for many operations.
///
/// * If you must take a lock, don't call out while holding it, and ensure that
///   no other thread that might hold that lock does so while performing any
///   operation on a task that might take the status record lock.
///
/// * As a last resort, you could _try_ to take a lock, and if you can't then
///   pass the request to whatever owns the lock or your timers (for `cancel`
///   specifically, in this case you'd return `.cancelled`).
///
/// Some executors may specify that they are for single-threaded use only, and
/// can therefore avoid some of these concerns, but in that case the
/// documentation for the executor should make very clear what the restrictions
/// are.
///
/// Note also that cancellation is inherently racy, so a result of `.cancelled`
/// from `cancel` does not provide any information to the caller other than that
/// the `JobCanceller` has handled the call.  It doesn't tell you that the job
/// was actually cancelled: it might have run already, or it might already have
/// been cancelled, or it might be just about to run.
///
/// Executors are expected to implement cancellation; waiting for the deadline
/// to release resources creates a risk of denial of service attacks and should
/// be avoided.
///
/// ### Deciding between the timer and `cancel`
///
/// There is a potential race between a timer firing and a cancellation, and in
/// that case we need at most one of the two to succeed.
///
/// To that end, `ExecutorJob` provides `claimForTimer()`, which an executor
/// calls when a job's timer fires.  An executor can call it and do nothing if
/// it fails; this works because the split continuation implementation knows
/// when it has been cancelled, so we can guarantee that _either_
/// `claimForTimer()` returns the job, _or_ cancellation happens, but not both.
///
/// Timer jobs created by the runtime are always split continuations; if
/// `claimForTimer()` is called on a job that is not a split continuation, it
/// will just return the job.
///
/// For other jobs, the token must do nothing if used after a job has gone.
/// However, for the specific case of timer jobs constructed by the runtime, the
/// runtime guarantees that it will call `cancel` at most once, and only while
/// the job hasn't yet run.  This makes it easier to use an address in the
/// token, but it does mean that the executor must not keep or copy the token,
/// or use it to cancel the job itself.
///
/// Note: some executors may allow `cancel` to run on another thread *and then
/// execute the job immediately*.  This would free the underlying job, and so
/// executors with this property cannot use `claimForTimer()` but must
/// implement their own claim mechanism not based on the job, because the job
/// may have gone away.  The Dispatch executor is an example of such an
/// executor.
///
/// ### Escalation
///
/// A job's priority is fixed when the job is created, and the job that resumes
/// a sleeping task takes the task's priority at that point.  If the task is
/// escalated while it sleeps, the job doesn't know, so an executor that
/// enqueues the job when its timer fires puts it in the queue at the old
/// priority, where it can wait behind work of lower priority than the task's,
/// creating a priority inversion.
///
/// To avoid this, the runtime installs an escalation handler while waiting for
/// a timer, and from that handler it calls `escalate(jobWithToken:to:)` on the
/// job's canceller, by way of `ScheduledJobToken.escalate(to:)`.  This call is
/// made once when the task starts to wait, and again each time the task is
/// escalated.
///
/// This allows an executor to handle the updated priority (for instance by
/// reordering the job in its internal queues, or by telling the operating
/// system to boost the timer's priority).
@_spi(ExperimentalScheduling)
@available(StdlibDeploymentTarget 6.5, *)
public protocol JobCanceller: AnyObject, Sendable {
  /// Cancel a scheduled job.
  ///
  /// This method can safely be called more than once, and may safely be called
  /// from any thread, as well as from a task's cancellation handler.
  ///
  /// - Parameter jobWithToken: The token returned when the job was scheduled.
  ///
  /// - Returns:
  ///   - `.cancelled`: there is nothing for the caller to do.  This may mean
  ///     that the job has already run, or is about to run, or that it has
  ///     already been cancelled.
  ///   - `.removed(job)`: the caller is now responsible for the job, which
  ///     generally means it must run, or enqueue the job.
  ///
  /// N.B. You *MUST NOT* ignore this result; if you get `.removed(job)`, your
  ///      code is responsible for running, enqueuing or otherwise disposing of
  ///      the job in question.
  ///
  /// N.B. Because this method may be called from a task's cancellation handler,
  ///      it may be called with a task's status record lock held.  It must
  ///      therefore take care not to take other locks, unless it can show that
  ///      the lock will not be held by another thread that is attempting to
  ///      take the status record lock.
  ///
  /// An implementation can rely only on the tokens that it issued.
  func cancel(jobWithToken: borrowing ScheduledJobToken)
    -> JobCancellationResult

  /// Called exactly once when a token that this canceller issued is destroyed,
  /// whether or not the job was cancelled.
  func release(token: borrowing ScheduledJobToken)

  /// Escalate a scheduled job.
  ///
  /// This method can safely be called from any thread, as well as from a task's
  /// escalation handler.
  ///
  /// - Parameters:
  ///   - jobWithToken: The token representing the scheduled job.
  ///   - newPriority: The new job priority.
  ///
  /// There is a default implementation that does nothing.
  ///
  /// N.B. Because this method may be called from a task's escalation handler,
  ///      it may be called with the task's status record lock held.  It must
  ///      therefore take care not to take other locks, unless it can show that
  ///      the lock will not be held by another thread that is attempting to
  ///      take the status record lock.
  func escalate(jobWithToken: borrowing ScheduledJobToken,
                to newPriority: JobPriority)
}

@_spi(ExperimentalScheduling)
@available(StdlibDeploymentTarget 6.5, *)
extension JobCanceller {
  public func release(token: borrowing ScheduledJobToken) {}

  public func escalate(jobWithToken: borrowing ScheduledJobToken,
                       to newPriority: JobPriority) {}
}

/// Represents a job that is scheduled for future execution.
///
/// The token records the entity responsible for cancellation and/or escalation
/// as a `JobCanceller`, which allows executors and/or clocks to delegate
/// cancellation, for example where they implement scheduling by asking some
/// other executor (or clock) to schedule a job.
///
/// The token also contains two words of `JobCanceller`-specific data, which can
/// be used to identify the job (for example by storing a job ID or a pointer to
/// a job record).  The initializer is marked `@unsafe` because the
/// `JobCanceller` implicitly trusts the data in the `opaqueData` array;
/// cancellers should rely only on tokens they have themselves issued and should
/// not inspect tokens issued by other cancellers.
///
/// When a token is destroyed, the canceller's `release(token:)` method will be
/// called, which allows cancellers the opportunity to perform some clean-up
/// where necessary.  Dropping the token without cancelling does not otherwise
/// affect the job.
///
/// The `cancel()` method _borrows_ the token, rather than _consuming_ it,
/// because doing the latter would force us to heap-box the token in order to
/// use it from a cancellation or escalation handler (since closures can't
/// capture a token that is being consumed).  The upshot of that is that it is
/// possible to call `cancel()` more than once, and `JobCanceller`
/// implementations must cope with that by returning `.cancelled` for every call
/// after the first.
@_spi(ExperimentalScheduling)
@available(StdlibDeploymentTarget 6.5, *)
public struct ScheduledJobToken: ~Copyable, Sendable {
  /// What to ask to cancel the job: the executor it was scheduled on or,
  /// for work scheduled by a `Clock`, possibly the clock.
  public let canceller: any JobCanceller

  /// Opaque, `JobCanceller`-specific data.
  public let opaqueData: InlineArray<2, Int>

  /// Create a token.  This is unsafe: executors trust the contents of the
  /// tokens they are given back, so a token that didn't come from `canceller`
  /// could make it misbehave.
  @unsafe
  public init(canceller: any JobCanceller,
              opaqueData: InlineArray<2, Int>) {
    self.canceller = canceller
    self.opaqueData = opaqueData
  }

  deinit {
    canceller.release(token: self)
  }

  /// A convenience method that calls `canceller.cancel(jobWithToken:)` with
  /// this token.
  ///
  /// This method can safely be called more than once, and may safely be called
  /// from any thread, as well as from a task's cancellation handler.
  ///
  /// - Returns:
  ///   - `.cancelled`: there is nothing for the caller to do.  This may mean
  ///     that the job has already run, or is about to run, or that it has
  ///     already been cancelled.
  ///   - `.removed(job)`: the caller is now responsible for the job, which
  ///     generally means it must run, or enqueue the job.
  ///
  /// N.B. You *MUST NOT* ignore this result; if you get `.removed(job)`, your
  ///      code is responsible for running, enqueuing or otherwise disposing of
  ///      the job in question.
  public borrowing func cancel() -> JobCancellationResult {
    return canceller.cancel(jobWithToken: self)
  }

  /// Tell the scheduler that the job's priority is now `newPriority`.
  public borrowing func escalate(to newPriority: JobPriority) {
    canceller.escalate(jobWithToken: self, to: newPriority)
  }
}

#endif // !$Embedded && !SWIFT_STDLIB_TASK_TO_THREAD_MODEL_CONCURRENCY

#if !$Embedded && !SWIFT_STDLIB_TASK_TO_THREAD_MODEL_CONCURRENCY
@_spi(ExperimentalScheduling)
@available(StdlibDeploymentTarget 6.5, *)
public protocol SchedulingExecutor: Executor, JobCanceller {

  /// Schedule a job to run at a specified time.
  ///
  /// - Parameters:
  ///   - job:       The job to schedule.
  ///   - at:        A `SchedulingExecutorFireTime` specifying when the job
  ///                should execute.  The job will not execute before the
  ///                specified time.
  ///   - tolerance: The maximum additional delay permissible before the job is
  ///                executed.  `nil` means that the executor chooses a default
  ///                (Dispatch, for example, allows about 6.7% of the delay, up
  ///                to a minute).
  ///   - clock:     The clock used to interpret `at`.
  ///
  /// - Returns: a `ScheduledJobToken` that can be used to cancel the job before
  ///            it runs.
  ///
  /// The default implementation handles the standard clocks by calling
  /// `scheduleContinuous` or `scheduleSuspending`, and any other clock by
  /// asking the clock, with `clock.schedule(_:at:tolerance:)`, to run a job
  /// that enqueues `job` on this executor.
  @available(StdlibDeploymentTarget 6.5, *)
  func schedule<C: Clock>(_ job: consuming ExecutorJob,
                          at: SchedulingExecutorFireTime<C>,
                          tolerance: C.Duration?,
                          clock: C) -> ScheduledJobToken

  /// Schedule a job against `ContinuousClock`.  The default implementation
  /// asks the default executor to run a job that enqueues `job` on this one;
  /// the default executor must override it.
  func scheduleContinuous(_ job: consuming ExecutorJob,
                          at: SchedulingExecutorFireTime<ContinuousClock>,
                          tolerance: Duration?) -> ScheduledJobToken

  /// Schedule a job against `SuspendingClock`.  As for `scheduleContinuous`.
  func scheduleSuspending(_ job: consuming ExecutorJob,
                          at: SchedulingExecutorFireTime<SuspendingClock>,
                          tolerance: Duration?) -> ScheduledJobToken

}
#else
@_spi(ExperimentalScheduling)
@available(StdlibDeploymentTarget 6.5, *)
public protocol SchedulingExecutor: Executor {
}
#endif // !$Embedded && !SWIFT_STDLIB_TASK_TO_THREAD_MODEL_CONCURRENCY

#if !$Embedded && !SWIFT_STDLIB_TASK_TO_THREAD_MODEL_CONCURRENCY
@_spi(ExperimentalScheduling)
@available(StdlibDeploymentTarget 6.5, *)
extension SchedulingExecutor {
  /// The default implementation handles the standard clocks by calling
  /// `scheduleContinuous` or `scheduleSuspending`, and any other clock by
  /// asking the clock, with `clock.schedule(_:at:tolerance:)`, to run a job
  /// that enqueues `job` on this executor.
  public func schedule<C: Clock>(_ job: consuming ExecutorJob,
                                 at fireTime: SchedulingExecutorFireTime<C>,
                                 tolerance: C.Duration?,
                                 clock: C) -> ScheduledJobToken {
    // A comparison of metadata pointers, rather than a dynamic cast.
    if C.self == ContinuousClock.self {
      return scheduleContinuous(
        job,
        at: unsafe unsafeBitCast(
          fireTime, to: SchedulingExecutorFireTime<ContinuousClock>.self),
        tolerance: unsafe unsafeBitCast(tolerance, to: Duration?.self))
    }
    if C.self == SuspendingClock.self {
      return scheduleSuspending(
        job,
        at: unsafe unsafeBitCast(
          fireTime, to: SchedulingExecutorFireTime<SuspendingClock>.self),
        tolerance: unsafe unsafeBitCast(tolerance, to: Duration?.self))
    }
    return _scheduleUsingClock(job, on: self, at: fireTime,
                               tolerance: tolerance, clock: clock)
  }

  public func scheduleContinuous(
    _ job: consuming ExecutorJob,
    at fireTime: SchedulingExecutorFireTime<ContinuousClock>,
    tolerance: Duration?
  ) -> ScheduledJobToken {
    return _scheduleViaDefaultExecutor(job, on: self, at: fireTime,
                                       tolerance: tolerance,
                                       clock: ContinuousClock())
  }

  public func scheduleSuspending(
    _ job: consuming ExecutorJob,
    at fireTime: SchedulingExecutorFireTime<SuspendingClock>,
    tolerance: Duration?
  ) -> ScheduledJobToken {
    return _scheduleViaDefaultExecutor(job, on: self, at: fireTime,
                                       tolerance: tolerance,
                                       clock: SuspendingClock())
  }
}
#endif // !$Embedded && !SWIFT_STDLIB_TASK_TO_THREAD_MODEL_CONCURRENCY

extension Actor {

  /// Perform an operation with the actor's ``SerialExecutor``.
  ///
  /// This converts the actor's ``Actor/unownedExecutor`` to a ``SerialExecutor`` while
  /// retaining the actor for the duration of the operation. This is to ensure the lifetime
  /// of the executor while performing the operation.
  @export(implementation)
  @available(SwiftStdlib 5.1, *)
  public nonisolated func withSerialExecutor<T: ~Copyable, E: Error>(_ operation: (any SerialExecutor) throws(E) -> T) throws(E) -> T {
    try operation(unsafe unsafeBitCast(self.unownedExecutor, to: (any SerialExecutor).self))
  }

  /// Perform an operation with the actor's ``SerialExecutor``.
  ///
  /// This converts the actor's ``Actor/unownedExecutor`` to a ``SerialExecutor`` while
  /// retaining the actor for the duration of the operation. This is to ensure the lifetime
  /// of the executor while performing the operation.
  @export(implementation)
  @available(SwiftStdlib 5.1, *)
  public nonisolated func withSerialExecutor<T: ~Copyable, E: Error>(_ operation: nonisolated(nonsending) (any SerialExecutor) async throws(E) -> T) async throws(E) -> T {
    try await operation(unsafe unsafeBitCast(self.unownedExecutor, to: (any SerialExecutor).self))
  }
}

extension Executor {

  #if !$Embedded
  /// Return this executor as a SchedulingExecutor, or nil if that is
  /// unsupported.
  ///
  /// Executors that implement SchedulingExecutor should provide their
  /// own copy of this method, which will allow the compiler to avoid a
  /// potentially expensive runtime cast.
  #if !os(Windows)
  @_weakLinked
  #endif
  @available(StdlibDeploymentTarget 6.5, *)
  internal var asSchedulingExecutor: (any SchedulingExecutor)? {
    return self as? SchedulingExecutor
  }
  #endif

}

extension Executor {
  @available(SwiftStdlib 6.2, *)
  @usableFromInline
  internal var _isComplexEquality: Bool { false }
}

extension Executor where Self: Equatable {
  @available(SwiftStdlib 6.2, *)
  @usableFromInline
  internal var _isComplexEquality: Bool { true }
}

extension Executor {

  #if os(WASI) || os(Emscripten) || !$Embedded
  // This defaults to `false` so that existing third-party Executor
  // implementations will work as expected.
  #if !os(Windows)
  @_weakLinked
  #endif
  @available(StdlibDeploymentTarget 6.3, *)
  internal var isMainExecutor: Bool {
    #if !$Embedded
    return self is any MainExecutor
    #else
    return false
    #endif
  }
  #endif // os(WASI) || os(Emscripten) || !$Embedded

}

// Delay support
@_spi(ExperimentalScheduling)
@available(StdlibDeploymentTarget 6.5, *)
extension SchedulingExecutor {

  #if !$Embedded && !SWIFT_STDLIB_TASK_TO_THREAD_MODEL_CONCURRENCY

  /// Schedule a job to run at a specified time, with no tolerance (which is the
  /// same as passing `nil` for the tolerance).
  @available(StdlibDeploymentTarget 6.5, *)
  public func schedule<C: Clock>(_ job: consuming ExecutorJob,
                                 at fireTime: SchedulingExecutorFireTime<C>,
                                 clock: C) -> ScheduledJobToken {
    return schedule(job, at: fireTime, tolerance: nil, clock: clock)
  }

  #endif // !$Embedded && !SWIFT_STDLIB_TASK_TO_THREAD_MODEL_CONCURRENCY
}

#if !$Embedded && !SWIFT_STDLIB_TASK_TO_THREAD_MODEL_CONCURRENCY

/// A continuation that has been scheduled to be resumed at some point in the
/// future.
///
/// It is resumed when the scheduled time arrives, unless it is cancelled before
/// then, which happens if this is passed to `ContinuationWaiter.wait(for:)`
/// and the task is cancelled while waiting.  Dropping this instead is fine
/// (and is what to do for a continuation whose error type isn't
/// `CancellationError`); the continuation will be resumed when its time comes.
@available(StdlibDeploymentTarget 6.5, *)
@safe
internal struct ScheduledContinuation<Failure: Error>: ~Copyable, Sendable {
  private let token: ScheduledJobToken
  private let continuation: UnsafeContinuation<Void, Failure>

  /// Give `continuation` to `schedule` as a job.
  ///
  /// The continuation must have had its scheduler storage allocated (see
  /// `_continuationAllocScheduledStorage`), by the caller, which is also the one
  /// that frees it, once the wait is over.
  internal init(
    _ continuation: UnsafeContinuation<Void, Failure>,
    schedule: (consuming ExecutorJob) -> ScheduledJobToken
  ) {
    unsafe self.continuation = continuation
    self.token = unsafe schedule(_jobToResume(continuation))
  }

  /// Tell the scheduler that the task waiting for the continuation has been
  /// escalated.  See ``JobCanceller/escalate(jobWithToken:to:)``.
  internal borrowing func _escalate(to priority: JobPriority) {
    token.escalate(to: priority)
  }

  /// Whether this is the continuation that `context` refers to.
  internal func _isContinuation(_ context: Builtin.RawUnsafeContinuation)
    -> Bool {
    return unsafe unsafeBitCast(continuation.context, to: UInt.self)
      == unsafeBitCast(context, to: UInt.self)
  }

  /// Arrange for the continuation to be resumed by throwing `error`, if the
  /// timer hasn't fired, and ask for the timer to fire now.
  ///
  /// This must only be called while the task that is waiting for the
  /// continuation can't have been resumed, which is to say from the
  /// cancellation handler of `ContinuationWaiter.wait(for:)`: the
  /// continuation's storage, where we record the error, is freed once it has.
  internal borrowing func _cancel(throwing error: Failure) {
    // The job that resumes the continuation is part of its storage, so the
    // executor still has it, and will run it; tell it to throw first.
    guard unsafe _continuationCancelScheduled(continuation.context, error) else {
      return
    }
    // Get the executor to give the job back, or to run it now rather than when
    // the timer fires.  The executor has to do one or the other (it is not
    // allowed to wait for the deadline), and it has to run the job exactly
    // once, whichever of the timer and this gets there first: either it decides
    // that itself, or it asks the job to, with `claimForTimer()`, which fails
    // now that we have recorded the error.
    switch token.cancel() {
    case .removed(let job):
      // It is ours, and nothing else will run it.  It was given to the
      // executor as the job that resumes this continuation, so that is what it
      // is, and all that running it does is resume the continuation (by
      // throwing the error that we have recorded), which only makes the task
      // runnable, so it is safe to do from a cancellation handler.
      let givenBack = UnownedJob(job)
      precondition(unsafe unsafeBitCast(givenBack, to: UInt.self)
                     == unsafeBitCast(continuation.context, to: UInt.self),
                   "a scheduler gave back a job other than the one it was given")
      unsafe _continuationRunCancelled(continuation.context)
    case .cancelled:
      break
    }
  }
}

/// Allocate, from the current task's allocator, the storage that a scheduler can
/// use for a continuation that is going to be scheduled as a job, and prepare
/// it to be run as one.  Only for a continuation with no result.  It must be
/// freed, with `_continuationFreeScheduledStorage`, by the function that
/// allocated it, after anything that was allocated after it has been freed.
@available(StdlibDeploymentTarget 6.5, *)
@_silgen_name("swift_continuation_allocScheduledStorage")
internal func _continuationAllocScheduledStorage(
  _ continuation: Builtin.RawUnsafeContinuation)

/// Free the storage allocated by `_continuationAllocScheduledStorage`.
@available(StdlibDeploymentTarget 6.5, *)
@_silgen_name("swift_continuation_freeScheduledStorage")
internal func _continuationFreeScheduledStorage(
  _ continuation: Builtin.RawUnsafeContinuation)

/// Run a split continuation as a job, which resumes it, by throwing the error
/// that `_continuationCancelScheduled` recorded.  The job must be one that an
/// executor has given back.
@available(StdlibDeploymentTarget 6.5, *)
@_silgen_name("swift_continuation_runCancelled")
internal func _continuationRunCancelled(
  _ continuation: Builtin.RawUnsafeContinuation)

/// Arrange for a split continuation that has been scheduled as a job to be
/// resumed by throwing `error` when the job runs, if the job hasn't run yet.
/// Takes ownership of `error`.
@available(StdlibDeploymentTarget 6.5, *)
@_silgen_name("swift_continuation_cancelScheduled")
internal func _continuationCancelScheduled(
  _ continuation: Builtin.RawUnsafeContinuation,
  _ error: __owned any Error
) -> Bool

@available(StdlibDeploymentTarget 6.5, *)
extension ContinuationWaiter
  where Success == Void, Failure == CancellationError {
  /// Suspend until the paired continuation, which has been scheduled, is
  /// resumed, or until the current task is cancelled.
  ///
  /// If the task is cancelled while we wait (or already has been), and the
  /// timer hasn't fired, the continuation is made to throw a
  /// `CancellationError` with the reason the task was cancelled with, and
  /// the executor is asked to fire the timer now, which it has to do without
  /// waiting for the deadline.  If the timer has already fired, this returns
  /// normally.
  ///
  /// - Parameters:
  ///   - scheduled: The scheduled continuation, which must be the one that
  ///     pairs with this waiter.
  internal nonisolated(nonsending) consuming func wait(
    for scheduled: consuming ScheduledContinuation<CancellationError>
  ) async throws(CancellationError) {
    precondition(scheduled._isContinuation(context),
                 "waiting for a scheduled continuation that isn't ours")
    var scheduled = scheduled
    defer { withExtendedLifetime(scheduled) {} }
    // The two handlers both need the scheduled continuation, which can't be
    // copied or captured by two closures, so they share it by address.  It is
    // a local, so it is in this function's frame, which is there until the
    // wait has finished and the handlers have been removed.
    nonisolated(unsafe) let shared = unsafe withUnsafeMutablePointer(
      to: &scheduled) { unsafe $0 }
    // A cancellation handler runs either before we suspend or while the task
    // can't get past the status record lock, so the continuation's storage is
    // there for `_cancel` to use.
    try await self.wait(
      onCancel: { reason in
        unsafe shared.pointee._cancel(throwing: CancellationError(
          reason: reason))
      },
      onPriorityEscalated: { _, newPriority in
        // This is called once when we start to wait, with the task's current
        // priority, and then whenever the task is escalated.
        unsafe shared.pointee._escalate(to: JobPriority(newPriority))
      })
  }
}

#endif // !$Embedded && !SWIFT_STDLIB_TASK_TO_THREAD_MODEL_CONCURRENCY

/// A service that executes jobs.
///
/// ### Custom Actor Executors
/// By default, all actor types execute tasks on a shared global concurrent pool.
/// The global pool does not guarantee any thread (or dispatch queue) affinity,
/// so actors are free to use different threads as they execute tasks.
///
/// > The runtime may perform various optimizations to minimize un-necessary
/// > thread switching.
///
/// Sometimes it is important to be able to customize the execution behavior
///  of an actor. For example, when an actor is known to perform heavy blocking
/// operations (such as IO), and we would like to keep this work *off* the global
/// shared pool, as blocking it may prevent other actors from being responsive.
///
/// You can implement a custom executor, by conforming a type to the
/// ``SerialExecutor`` protocol, and implementing the ``enqueue(_:)-7sypu`` method.
///
/// Once implemented, you can configure an actor to use such executor by
/// implementing the actor's ``Actor/unownedExecutor`` computed property.
/// For example, you could accept an executor in the actor's initializer,
/// store it as a variable (in order to retain it for the duration of the
/// actor's lifetime), and return it from the `unownedExecutor` computed
/// property like this:
///
/// ```
/// actor MyActor {
///   let myExecutor: MyExecutor
///
///   // accepts an executor to run this actor on.
///   init(executor: MyExecutor) {
///     self.myExecutor = executor
///   }
///
///   nonisolated var unownedExecutor: UnownedSerialExecutor {
///     self.myExecutor.asUnownedSerialExecutor()
///   }
/// }
/// ```
///
/// It is also possible to use a form of shared executor, either created as a
/// global or static property, which you can then re-use for every MyActor
/// instance:
///
/// ```
/// actor MyActor {
///   // Serial executor reused by *all* instances of MyActor!
///   static let sharedMyActorsExecutor = MyExecutor() // implements SerialExecutor
///
///
///   nonisolated var unownedExecutor: UnownedSerialExecutor {
///     Self.sharedMyActorsExecutor.asUnownedSerialExecutor()
///   }
/// }
/// ```
///
/// In the example above, *all* "MyActor" instances would be using the same
/// serial executor, which would result in only one of such actors ever being
/// run at the same time. This may be useful if some of your code has some
/// "specific thread" requirement when interoperating with non-Swift runtimes
/// for example.
///
/// Since the ``UnownedSerialExecutor`` returned by the `unownedExecutor`
/// property *does not* retain the executor, you must make sure the lifetime of
/// it extends beyond the lifetime of any actor or task using it, as otherwise
/// it may attempt to enqueue work on a released executor object, causing a crash.
/// The executor returned by unownedExecutor *must* always be the same object,
/// and returning different executors can lead to unexpected behavior.
///
/// Alternatively, you can also use existing serial executor implementations,
/// such as Dispatch's `DispatchSerialQueue` or others.
@available(SwiftStdlib 5.1, *)
public protocol SerialExecutor: Executor {
  // This requirement is repeated here as a non-override so that we
  // get a redundant witness-table entry for it.  This allows us to
  // avoid drilling down to the base conformance just for the basic
  // work-scheduling operation.
  @_nonoverride
  #if !SWIFT_STDLIB_TASK_TO_THREAD_MODEL_CONCURRENCY
  @available(SwiftStdlib 5.1, *)
  @available(*, deprecated, message: "Implement 'enqueue(_: consuming ExecutorJob)' instead")
  #endif // !SWIFT_STDLIB_TASK_TO_THREAD_MODEL_CONCURRENCY
  func enqueue(_ job: UnownedJob)

  #if !SWIFT_STDLIB_TASK_TO_THREAD_MODEL_CONCURRENCY
  // This requirement is repeated here as a non-override so that we
  // get a redundant witness-table entry for it.  This allows us to
  // avoid drilling down to the base conformance just for the basic
  // work-scheduling operation.
  @_nonoverride
  @available(StdlibDeploymentTarget 5.9, *)
  @available(*, deprecated, message: "Implement 'enqueue(_: consuming ExecutorJob)' instead")
  func enqueue(_ job: consuming Job)
  #endif // !SWIFT_STDLIB_TASK_TO_THREAD_MODEL_CONCURRENCY

  #if !SWIFT_STDLIB_TASK_TO_THREAD_MODEL_CONCURRENCY
  // This requirement is repeated here as a non-override so that we
  // get a redundant witness-table entry for it.  This allows us to
  // avoid drilling down to the base conformance just for the basic
  // work-scheduling operation.
  @_nonoverride
  @available(StdlibDeploymentTarget 5.9, *)
  func enqueue(_ job: consuming ExecutorJob)
  #endif // !SWIFT_STDLIB_TASK_TO_THREAD_MODEL_CONCURRENCY

  /// Convert this executor value to the optimized form of borrowed
  /// executor references.
  @unsafe
  func asUnownedSerialExecutor() -> UnownedSerialExecutor

  /// If this executor has complex equality semantics, and the runtime needs to
  /// compare two executors, it will first attempt the usual pointer-based
  /// equality / check, / and if it fails it will compare the types of both
  /// executors, if they are the same, / it will finally invoke this method,
  ///  in an
  /// attempt to let the executor itself decide / if this and the `other`
  /// executor represent the same serial, exclusive, isolation context.
  ///
  /// This method must be implemented with great care, as wrongly returning
  /// `true` would allow / code from a different execution context (e.g. thread)
  /// to execute code which was intended to be isolated by another actor.
  ///
  /// This check is not used when performing executor switching.
  ///
  /// This check is used when performing ``Actor/assertIsolated(_:file:line:)``,
  /// ``Actor/preconditionIsolated(_:file:line:)``,
  /// ``Actor/assumeIsolated(_:file:line:)`` and similar APIs which assert about
  /// the same "exclusive serial execution context".
  ///
  /// - Parameter other: the executor to compare with.
  /// - Returns: `true`, if `self` and the `other` executor actually are
  ///            mutually exclusive and it is safe–from a concurrency
  ///            perspective–to execute code assuming one on the other.
  @available(StdlibDeploymentTarget 5.9, *)
  func isSameExclusiveExecutionContext(other: Self) -> Bool

  /// Last resort "fallback" isolation check, called when the concurrency runtime
  /// is comparing executors e.g. during ``Actor/assumeIsolated(_:file:line:)``
  /// and is unable to prove serial equivalence between the expected
  /// (this object), and the current executor.
  ///
  /// During executor comparison, the Swift concurrency runtime attempts to compare
  /// current and expected executors in a few ways (including "complex" equality
  /// between executors (see ``isSameExclusiveExecutionContext(other:)``), and if all
  /// those checks fail, this method is invoked on the expected executor.
  ///
  /// This method MUST crash if it is unable to prove that the current execution
  /// context belongs to this executor. At this point usual executor comparison would
  /// have already failed, though the executor may have some external tracking of
  /// threads it owns, and may be able to prove isolation nevertheless.
  ///
  /// A default implementation is provided that unconditionally crashes the
  /// program, and prevents calling code from proceeding with potentially
  /// not thread-safe execution.
  ///
  /// - Warning: This method must crash and halt program execution if unable
  ///     to prove the isolation of the calling context.
  @available(StdlibDeploymentTarget 6.0, *)
  func checkIsolated()

  /// Checks if the current execution context is isolated by this executor.
  ///
  /// This function can be called by the runtime in order to perform assertions,
  /// or attempt to issue warnings about unexpected isolation.
  ///
  /// This method will be invoked _before_ `checkIsolated` and may also be invoked
  /// when crashing is not an acceptable outcome of a check (e.g. when attempting to issue isolation _warnings_).
  ///
  /// Implementations should prefer to implement this method rather than `checkIsolated()` since it can often
  /// result in more tailored error messages. It is allowed, and useful for backwards compatibility with old
  /// runtimes which are not able to invoke `isIsolatingCurrentContext()` to implement `checkIsolated()`,
  /// even if an implementation is able to implement this method. Often times an implementation of `checkIsolated()`,
  /// would then invoke `isIsolatingCurrentContext()` and crash if the returned value was `false`.
  ///
  /// The default implementation returns `nil` is used to indicate that it is "unknown" if the current context is
  /// isolated by this serial executor. The runtime then _may_ proceed to invoke `checkIsolated()` as a last-resort
  /// attempt to verify the isolation of the current context.
  @available(StdlibDeploymentTarget 6.2, *)
  func isIsolatingCurrentContext() -> Bool?

}

@available(StdlibDeploymentTarget 6.0, *)
extension SerialExecutor {

  #if os(WASI) || os(Emscripten) || (!$Embedded && !SWIFT_STDLIB_TASK_TO_THREAD_MODEL_CONCURRENCY)
  @available(StdlibDeploymentTarget 6.3, *)
  public var isMainExecutor: Bool { return MainActor.executor._isSameExecutor(self) }
  #endif // os(WASI) || os(Emscripten) || (!$Embedded && !SWIFT_STDLIB_TASK_TO_THREAD_MODEL_CONCURRENCY)

  @available(StdlibDeploymentTarget 6.0, *)
  public func checkIsolated() {
    #if !$Embedded
    fatalError("Unexpected isolation context, expected to be executing on \(Self.self)")
    #else
    Builtin.int_trap()
    #endif
  }

  #if SWIFT_CONCURRENCY_USES_DISPATCH
  @available(StdlibDeploymentTarget 6.3, *)
  private var _dispatchQueue: OpaquePointer? {
    return unsafe _getDispatchQueueForExecutor(self.asUnownedSerialExecutor())
  }
  #endif

  @available(StdlibDeploymentTarget 6.3, *)
  internal func _isSameExecutor(_ rhs: some SerialExecutor) -> Bool {
    if rhs === self {
      return true
    }
    #if SWIFT_CONCURRENCY_USES_DISPATCH
    if let rhsQueue = unsafe rhs._dispatchQueue {
      if let ourQueue = unsafe _dispatchQueue, ourQueue == rhsQueue {
        return true
      }
      return false
    }
    #endif
    if let rhs = rhs as? Self {
      return isSameExclusiveExecutionContext(other: rhs)
    }
    return false
  }
}

@available(StdlibDeploymentTarget 6.2, *)
extension SerialExecutor {

  @available(StdlibDeploymentTarget 6.2, *)
  public func isIsolatingCurrentContext() -> Bool? {
    return nil
  }
}

/// An executor that may be used as preferred executor by a task.
///
/// ### Impact of setting a task executor preference
/// By default, without setting a task executor preference, nonisolated
/// asynchronous functions, as well as methods declared on default actors --
/// that is actors which do not require a specific executor -- execute on
/// Swift's default global concurrent executor. This is an executor shared by
/// the entire runtime to execute any work which does not have strict executor
/// requirements.
///
/// By setting a task executor preference, either with a
/// ``withTaskExecutorPreference(_:isolation:operation:)`` or creating a task
/// with a preference -- using `Task(executorPreference:)` or
/// `group.addTask(executorPreference:)` -- the task and all of its child tasks
/// (unless a new preference is set) will be preferring to execute on
/// the provided task executor.
///
/// Unstructured tasks do not inherit the task executor.
@available(StdlibDeploymentTarget 6.0, *)
public protocol TaskExecutor: Executor {
  // This requirement is repeated here as a non-override so that we
  // get a redundant witness-table entry for it.  This allows us to
  // avoid drilling down to the base conformance just for the basic
  // work-scheduling operation.
  @_nonoverride
  func enqueue(_ job: UnownedJob)

  #if !SWIFT_STDLIB_TASK_TO_THREAD_MODEL_CONCURRENCY
  // This requirement is repeated here as a non-override so that we
  // get a redundant witness-table entry for it.  This allows us to
  // avoid drilling down to the base conformance just for the basic
  // work-scheduling operation.
  @_nonoverride
  @available(*, deprecated, message: "Implement 'enqueue(_: consuming ExecutorJob)' instead")
  func enqueue(_ job: consuming Job)
  #endif // !SWIFT_STDLIB_TASK_TO_THREAD_MODEL_CONCURRENCY

  #if !SWIFT_STDLIB_TASK_TO_THREAD_MODEL_CONCURRENCY
  // This requirement is repeated here as a non-override so that we
  // get a redundant witness-table entry for it.  This allows us to
  // avoid drilling down to the base conformance just for the basic
  // work-scheduling operation.
  @_nonoverride
  func enqueue(_ job: consuming ExecutorJob)
  #endif // !SWIFT_STDLIB_TASK_TO_THREAD_MODEL_CONCURRENCY

  func asUnownedTaskExecutor() -> UnownedTaskExecutor
}

@available(StdlibDeploymentTarget 6.0, *)
extension TaskExecutor {
  public func asUnownedTaskExecutor() -> UnownedTaskExecutor {
    unsafe UnownedTaskExecutor(ordinary: self)
  }
}

#if !SWIFT_STDLIB_TASK_TO_THREAD_MODEL_CONCURRENCY
@available(StdlibDeploymentTarget 5.9, *)
extension Executor {

  // Delegation goes like this:
  // Unowned Job -> Executor Job -> Job -> ---||---

  @inlinable
  public func enqueue(_ job: UnownedJob) {
    self.enqueue(ExecutorJob(job))
  }

  @inlinable
  @diagnose(DeprecatedDeclaration, as: ignored)
  public func enqueue(_ job: consuming ExecutorJob) {
    self.enqueue(Job(job))
  }

  @inlinable
  @diagnose(DeprecatedDeclaration, as: ignored)
  public func enqueue(_ job: consuming Job) {
    self.enqueue(UnownedJob(job))
  }
}
#endif // !SWIFT_STDLIB_TASK_TO_THREAD_MODEL_CONCURRENCY

@available(StdlibDeploymentTarget 5.9, *)
extension SerialExecutor {
  @available(StdlibDeploymentTarget 5.9, *)
  public func asUnownedSerialExecutor() -> UnownedSerialExecutor {
    unsafe UnownedSerialExecutor(ordinary: self)
  }
}

@available(StdlibDeploymentTarget 5.9, *)
extension SerialExecutor {

  @available(StdlibDeploymentTarget 5.9, *)
  public func isSameExclusiveExecutionContext(other: Self) -> Bool {
    return self === other
  }

}

@available(StdlibDeploymentTarget 6.3, *)
extension SerialExecutor where Self: Equatable {

  @available(StdlibDeploymentTarget 6.3, *)
  public func isSameExclusiveExecutionContext(other: Self) -> Bool {
    return self == other
  }

}

/// An executor that is backed by some kind of run loop.
///
/// The idea here is that some executors may work by running a loop
/// that processes events of some sort; we want a way to enter that loop,
/// and we would also like a way to trigger the loop to exit.
@_spi(ExperimentalCustomExecutors)
@available(StdlibDeploymentTarget 6.3, *)
public protocol RunLoopExecutor: Executor {
  /// Run the executor's run loop.
  ///
  /// This method will synchronously block the calling thread.  Nested calls to
  /// `run()` may be permitted, however it is not permitted to call `run()` on a
  /// single executor instance from more than one thread.
  func run() throws

  /// Run the executor's run loop until a condition is satisfied.
  ///
  /// Not every `RunLoopExecutor` will support this method; you must not call
  /// it unless you *know* that it is supported.  The default implementation
  /// generates a fatal error.
  ///
  /// Parameters:
  ///
  /// - condition: A closure that returns `true` if the run loop should
  ///              stop.
  func runUntil(_ condition: () -> Bool) throws

  /// Signal to the run loop to stop running and return.
  ///
  /// This method may be called from the same thread that is in the `run()`
  /// method, or from some other thread.  It will not wait for the run loop to
  /// stop; calling this method simply signals that the run loop *should*, as
  /// soon as is practicable, stop the innermost `run()` invocation and make
  /// that `run()` invocation return.
  func stop()
}

@_spi(ExperimentalCustomExecutors)
@available(StdlibDeploymentTarget 6.3, *)
extension RunLoopExecutor {

  public func runUntil(_ condition: () -> Bool) throws {
    fatalError("run(until condition:) not supported on this executor")
  }

}


/// The main executor must conform to these two protocols; we have to
/// make this a protocol for compatibility with Embedded Swift.
@_spi(ExperimentalCustomExecutors)
@available(StdlibDeploymentTarget 6.3, *)
public protocol MainExecutor: RunLoopExecutor, SerialExecutor {
}


/// An ExecutorFactory is used to create the default main and task
/// executors.
@_spi(ExperimentalCustomExecutors)
@available(StdlibDeploymentTarget 6.3, *)
public protocol ExecutorFactory {
  #if os(WASI) || os(Emscripten) || !$Embedded
  /// Constructs and returns the main executor, which is started implicitly
  /// by the `async main` entry point and owns the "main" thread.
  static var mainExecutor: any MainExecutor { get }
  #endif // os(WASI) || os(Emscripten) || !$Embedded

  /// Constructs and returns the default or global executor, which is the
  /// default place in which we run tasks.
  static var defaultExecutor: any TaskExecutor { get }
}

@available(StdlibDeploymentTarget 6.3, *)
typealias DefaultExecutorFactory = PlatformExecutorFactory

@_spi(ExperimentalCustomExecutors)
@available(StdlibDeploymentTarget 6.3, *)
@_silgen_name("swift_createExecutors")
public func _createExecutors<F: ExecutorFactory>(factory: F.Type) {
  #if os(WASI) || os(Emscripten) || (!$Embedded && !SWIFT_STDLIB_TASK_TO_THREAD_MODEL_CONCURRENCY)
  MainActor._executor = factory.mainExecutor
  #endif // os(WASI) || os(Emscripten) || (!$Embedded && !SWIFT_STDLIB_TASK_TO_THREAD_MODEL_CONCURRENCY)
  Task._defaultExecutor = factory.defaultExecutor
}

@available(SwiftStdlib 6.3, *)
@_silgen_name("swift_createDefaultExecutors")
func _createDefaultExecutors() {
  if Task._defaultExecutor == nil {
    _createExecutors(factory: DefaultExecutorFactory.self)
  }
}

#if os(WASI) || os(Emscripten) || (!$Embedded && !SWIFT_STDLIB_TASK_TO_THREAD_MODEL_CONCURRENCY)
extension MainActor {
  @available(StdlibDeploymentTarget 6.3, *)
  static var _executor: (any MainExecutor)? = nil

  /// The main executor, which is started implicitly by the `async main`
  /// entry point and owns the "main" thread.
  ///
  /// Attempting to set this after the first `enqueue` on the main
  /// executor is a fatal error.
  @_spi(ExperimentalCustomExecutors)
  @available(StdlibDeploymentTarget 6.3, *)
  public static var executor: any MainExecutor {
    // It would be good if there was a Swift way to do this
    _createDefaultExecutorsOnce()
    return _executor!
  }

  /// An unowned version of the above, for performance
  @available(StdlibDeploymentTarget 6.3, *)
  static var unownedExecutor: UnownedSerialExecutor {
    _createDefaultExecutorsOnce()
    return unsafe UnownedSerialExecutor(ordinary: _executor!)
  }
}
#endif // os(WASI) || os(Emscripten) || (!$Embedded && !SWIFT_STDLIB_TASK_TO_THREAD_MODEL_CONCURRENCY)

extension Task where Success == Never, Failure == Never {
  @available(StdlibDeploymentTarget 6.3, *)
  static var _defaultExecutor: (any TaskExecutor)? = nil

  /// The default or global executor, which is the default place in which
  /// we run tasks.
  ///
  /// Attempting to set this after the first `enqueue` on the global
  /// executor is a fatal error.
  @_spi(ExperimentalCustomExecutors)
  @available(StdlibDeploymentTarget 6.3, *)
  public static var defaultExecutor: any TaskExecutor {
    // It would be good if there was a Swift way to do this
    _createDefaultExecutorsOnce()
    return _defaultExecutor!
  }

  /// An unowned version of the above, for performance
  @available(StdlibDeploymentTarget 6.3, *)
  static var unownedDefaultExecutor: UnownedTaskExecutor {
    _createDefaultExecutorsOnce()
    return unsafe UnownedTaskExecutor(Builtin.buildOrdinaryTaskExecutorRef(_defaultExecutor!))
  }
}

extension Task where Success == Never, Failure == Never {
  /// Get the current executor; this is the executor that the currently
  /// executing task is executing on.
  ///
  /// This will return, in order of preference:
  ///
  ///   1. The custom executor associated with an `Actor` on which we are
  ///      currently running, or
  ///   2. The preferred executor for the currently executing `Task`, or
  ///   3. The task executor for the current thread
  ///
  ///  If none of these exist, returns the default executor.
  @available(StdlibDeploymentTarget 6.3, *)
  @_unavailableInEmbedded
  static var currentExecutor: any Executor {
    if let activeExecutor = unsafe _getActiveExecutor().asSerialExecutor() {
      return activeExecutor
    } else if let taskExecutor = unsafe _getPreferredTaskExecutor().asTaskExecutor() {
      return taskExecutor
    } else if let taskExecutor = unsafe _getCurrentTaskExecutor().asTaskExecutor() {
      return taskExecutor
    }
    return defaultExecutor
  }

  /// Get the preferred executor for the current `Task`, if any.
  @available(StdlibDeploymentTarget 6.3, *)
  static var preferredExecutor: (any TaskExecutor)? {
    if let taskExecutor = unsafe _getPreferredTaskExecutor().asTaskExecutor() {
      return taskExecutor
    }
    return nil
  }

  #if !$Embedded
  /// Get the executor that a timer for the current task should be scheduled
  /// on, if there is one.
  ///
  /// That is the current executor if it is a `SchedulingExecutor`, and
  /// otherwise the default executor, which every other executor's timers
  /// are handled by.  There is nothing to try in between.
  @available(StdlibDeploymentTarget 6.5, *)
  static var currentSchedulingExecutor: (any SchedulingExecutor)? {
    if let scheduling = currentExecutor.asSchedulingExecutor {
      return scheduling
    }
    if let scheduling = defaultExecutor.asSchedulingExecutor {
      return scheduling
    }
    return nil
  }
  #endif

}


/// An unowned reference to a serial executor (a `SerialExecutor`
/// value).
///
/// This is an optimized type used internally by the core scheduling
/// operations.  It is an unowned reference to avoid unnecessary
/// reference-counting work even when working with actors abstractly.
/// Generally there are extra constraints imposed on core operations
/// in order to allow this.  For example, keeping an actor alive must
/// also keep the actor's associated executor alive; if they are
/// different objects, the executor must be referenced strongly by the
/// actor.
@available(SwiftStdlib 5.1, *)
@unsafe
@frozen
public struct UnownedSerialExecutor: Sendable {
  @usableFromInline
  internal var executor: Builtin.Executor

  /// SPI: Do not use. Cannot be marked @_spi, since we need to use it from Distributed module
  /// which needs to reach for this from an @_transparent function which prevents @_spi use.
  @available(SwiftStdlib 5.9, *)
  public var _executor: Builtin.Executor {
    unsafe self.executor
  }

  @inlinable
  public init(_ executor: Builtin.Executor) {
    unsafe self.executor = executor
  }

  @inlinable
  public init<E: SerialExecutor>(ordinary executor: __shared E) {
    unsafe self.executor = Builtin.buildOrdinarySerialExecutorRef(executor)
  }

  /// Opts the executor into complex "same exclusive execution context" equality checks.
  ///
  /// This means what when asserting or assuming executors, and the current and expected
  /// executor are not the same instance (by object equality), the runtime may invoke
  /// `isSameExclusiveExecutionContext` in order to compare the executors for equality.
  ///
  /// Implementing such complex equality can be useful if multiple executor instances
  /// actually use the same underlying serialization context and can be therefore
  /// safely treated as the same serial exclusive execution context (e.g. multiple
  /// dispatch queues targeting the same serial queue).
  @available(SwiftStdlib 5.9, *)
  @inlinable
  public init<E: SerialExecutor>(complexEquality executor: __shared E) {
    unsafe self.executor = Builtin.buildComplexEqualitySerialExecutorRef(executor)
  }

  /// Automatically opt-in to complex equality semantics if the Executor
  /// implements `Equatable`.
  @available(SwiftStdlib 6.3, *)
  @inlinable
  public init<E: SerialExecutor>(_ executor: __shared E) {
    if executor._isComplexEquality {
      unsafe self.executor = Builtin.buildComplexEqualitySerialExecutorRef(executor)
    } else {
      unsafe self.executor = Builtin.buildOrdinarySerialExecutorRef(executor)
    }
  }

  @_spi(ConcurrencyExecutors)
  @available(SwiftStdlib 5.9, *)
  public var _isComplexEquality: Bool {
    unsafe _executor_isComplexEquality(self)
  }

  @available(StdlibDeploymentTarget 6.3, *)
  public func asSerialExecutor() -> (any SerialExecutor)? {
    // The low bits of the witness table are used to encode the executor kind.
    // any SerialExecutor needs a raw witness table pointer, so mask off the low
    // bits, knowing the witness table pointer is aligned to the pointer size.
    let rawExecutorData = unsafe unsafeBitCast(executor, to: (UInt, UInt).self)
    let mask = unsafe ~(UInt(MemoryLayout<UnsafeRawPointer>.alignment) - 1)
    let alignedExecutor = (rawExecutorData.0, rawExecutorData.1 & mask)
    return unsafe unsafeBitCast(alignedExecutor, to: (any SerialExecutor)?.self)
  }
}


@available(StdlibDeploymentTarget 6.0, *)
@unsafe
@frozen
public struct UnownedTaskExecutor: Sendable {
  @usableFromInline
  internal var executor: Builtin.Executor

  /// SPI: Do not use. Cannot be marked @_spi, since we need to use it from Distributed module
  /// which needs to reach for this from an @_transparent function which prevents @_spi use.
  @available(SwiftStdlib 6.0, *)
  public var _executor: Builtin.Executor {
    unsafe self.executor
  }

  @inlinable
  public init(_ executor: Builtin.Executor) {
    unsafe self.executor = executor
  }

  @inlinable
  public init<E: TaskExecutor>(ordinary executor: __shared E) {
    unsafe self.executor = Builtin.buildOrdinaryTaskExecutorRef(executor)
  }

  @available(StdlibDeploymentTarget 6.3, *)
  @inlinable
  public init<E: TaskExecutor>(_ executor: __shared E) {
    unsafe self.executor = Builtin.buildOrdinaryTaskExecutorRef(executor)
  }

  @available(StdlibDeploymentTarget 6.3, *)
  public func asTaskExecutor() -> (any TaskExecutor)? {
    return unsafe unsafeBitCast(executor, to: (any TaskExecutor)?.self)
  }
}

@available(SwiftStdlib 6.0, *)
extension UnownedTaskExecutor: Equatable {
  @inlinable
  public static func == (_ lhs: UnownedTaskExecutor, _ rhs: UnownedTaskExecutor) -> Bool {
    unsafe unsafeBitCast(lhs.executor, to: (Int, Int).self) == unsafeBitCast(rhs.executor, to: (Int, Int).self)
  }
}

@_unavailableInEmbedded
@available(SwiftStdlib 6.0, *)
extension UnownedTaskExecutor {
  /// Hash the executor identity into the given hasher.
  ///
  /// This function is available independently from the `Hashable` conformance,
  /// allowing back-deployment to older runtimes when implementing `Hashable`
  /// in user code
  @export(implementation)
  public func hash(into hasher: inout Hasher) {
    let (ident, impl) = unsafe unsafeBitCast(self.executor, to: (Int, Int).self)
    hasher.combine(ident)
    hasher.combine(impl)
  }
}

@_unavailableInEmbedded
@available(SwiftStdlib 6.4, *)
extension UnownedTaskExecutor: Hashable {}

/// Returns either `true` or will CRASH if called from a different executor
/// than the passed `executor`.
///
/// This method will attempt to verify the current executor against `executor`,
/// and as a last-resort call through to `SerialExecutor.checkIsolated`.
///
/// This method will never return `false`. It either can verify we're on the
/// correct executor, or will crash the program. It should be used in
/// isolation correctness guaranteeing APIs.
///
/// Generally, Swift programs should be constructed such that it is statically
/// known that a specific executor is used, for example by using global actors or
/// custom executors. However, in some APIs it may be useful to provide an
/// additional runtime check for this, especially when moving towards Swift
/// concurrency from other runtimes which frequently use such assertions.
///
/// - Parameter executor: The expected executor.
@_spi(ConcurrencyExecutors)
@available(SwiftStdlib 5.9, *)
@_silgen_name("swift_task_isOnExecutor") // This function will CRASH rather than return `false`!
public func _taskIsOnExecutor<Executor: SerialExecutor>(_ executor: Executor) -> Bool

@_spi(ConcurrencyExecutors)
@available(SwiftStdlib 5.9, *)
@_silgen_name("swift_executor_isComplexEquality")
public func _executor_isComplexEquality(_ executor: UnownedSerialExecutor) -> Bool

@available(SwiftStdlib 5.1, *)
@_transparent
public // COMPILER_INTRINSIC
func _checkExpectedExecutor(_filenameStart: Builtin.RawPointer,
                            _filenameLength: Builtin.Word,
                            _filenameIsASCII: Builtin.Int1,
                            _line: Builtin.Word,
                            _executor: Builtin.Executor) {
  if _taskIsCurrentExecutor(_executor) {
    return
  }

  _reportUnexpectedExecutor(
      _filenameStart, _filenameLength, _filenameIsASCII, _line, _executor)
}

/// Primarily a debug utility.
///
/// If the passed in ExecutorJob is a Task, returns the complete 64bit TaskId,
/// otherwise returns only the job's 32bit Id.
///
/// - Returns: the Id stored in this ExecutorJob or Task, for purposes of debug printing
@available(StdlibDeploymentTarget 5.9, *)
@usableFromInline
@_silgen_name("swift_task_getJobTaskId")
internal func _getJobTaskId(_ job: UnownedJob) -> UInt64

/// Returns the 64-bit TaskID of the currently-executing task, or 0 if there
/// is no current task.
@available(StdlibDeploymentTarget 6.5, *)
@usableFromInline
@_silgen_name("swift_task_getCurrentTaskId")
internal func _getCurrentTaskId() -> UInt64

@available(SwiftStdlib 5.9, *)
@_silgen_name("_task_serialExecutor_isSameExclusiveExecutionContext")
internal func _task_serialExecutor_isSameExclusiveExecutionContext<E>(current currentExecutor: E, executor: E) -> Bool
    where E: SerialExecutor {
  currentExecutor.isSameExclusiveExecutionContext(other: executor)
}

#if !$Embedded
@available(SwiftStdlib 6.0, *)
#endif
@_silgen_name("_task_serialExecutor_checkIsolated")
internal func _task_serialExecutor_checkIsolated<E>(executor: E)
    where E: SerialExecutor {
  executor.checkIsolated()
}

#if !$Embedded
@available(SwiftStdlib 6.2, *)
#endif
@_silgen_name("_task_serialExecutor_isIsolatingCurrentContext")
internal func _task_serialExecutor_isIsolatingCurrentContext<E>(executor: E) -> Int8
  where E: SerialExecutor {
  switch executor.isIsolatingCurrentContext() {
  case nil: -1 // unknown
  case .some(false): 0 // not isolated
  case .some(true): 1 // isolated!
  }
}

/// Obtain the executor ref by calling the executor's `asUnownedSerialExecutor()`.
/// The obtained executor ref will have all the user-defined flags set on the executor.
#if !$Embedded
@available(SwiftStdlib 5.9, *)
#endif
@_silgen_name("_task_serialExecutor_getExecutorRef")
internal func _task_serialExecutor_getExecutorRef<E>(_ executor: E) -> Builtin.Executor
    where E: SerialExecutor {
  return unsafe executor.asUnownedSerialExecutor().executor
}

/// Obtain the executor ref by calling the executor's `asUnownedTaskExecutor()`.
/// The obtained executor ref will have all the user-defined flags set on the executor.
#if !$Embedded
@available(SwiftStdlib 6.0, *)
#endif
@_silgen_name("_task_taskExecutor_getTaskExecutorRef")
internal func _task_taskExecutor_getTaskExecutorRef<E>(_ taskExecutor: E) -> Builtin.Executor
    where E: TaskExecutor {
  return unsafe taskExecutor.asUnownedTaskExecutor().executor
}

#if $Embedded
@_silgen_name("_swift_task_enqueueOnExecutor")
internal func _enqueueOnExecutor(job unownedJob: UnownedJob, executor: any SerialExecutor) {
  #if !SWIFT_STDLIB_TASK_TO_THREAD_MODEL_CONCURRENCY
  if #available(StdlibDeploymentTarget 5.9, *) {
    executor.enqueue(ExecutorJob(context: unownedJob._context))
  } else {
    fatalError("we shouldn't get here; if we have, availability is broken")
  }
  #else // SWIFT_STDLIB_TASK_TO_THREAD_MODEL_CONCURRENCY
  executor.enqueue(unownedJob)
  #endif // !SWIFT_STDLIB_TASK_TO_THREAD_MODEL_CONCURRENCY
}
#else
// Used by the concurrency runtime
@available(SwiftStdlib 5.1, *)
@_silgen_name("_swift_task_enqueueOnExecutor")
internal func _enqueueOnExecutor<E>(job unownedJob: UnownedJob, executor: E)
where E: SerialExecutor {
  #if !SWIFT_STDLIB_TASK_TO_THREAD_MODEL_CONCURRENCY
  if #available(StdlibDeploymentTarget 5.9, *) {
    executor.enqueue(ExecutorJob(context: unownedJob._context))
  } else {
    fatalError("we shouldn't get here; if we have, availability is broken")
  }
  #else // SWIFT_STDLIB_TASK_TO_THREAD_MODEL_CONCURRENCY
  executor.enqueue(unownedJob)
  #endif // !SWIFT_STDLIB_TASK_TO_THREAD_MODEL_CONCURRENCY
}
#endif // #if $Embedded

@_unavailableInEmbedded
@available(SwiftStdlib 6.0, *)
@_silgen_name("_swift_task_enqueueOnTaskExecutor")
internal func _enqueueOnTaskExecutor<E>(job unownedJob: UnownedJob, executor: E) where E: TaskExecutor {
  #if !SWIFT_STDLIB_TASK_TO_THREAD_MODEL_CONCURRENCY
  executor.enqueue(ExecutorJob(context: unownedJob._context))
  #else // SWIFT_STDLIB_TASK_TO_THREAD_MODEL_CONCURRENCY
  executor.enqueue(unownedJob)
  #endif // !SWIFT_STDLIB_TASK_TO_THREAD_MODEL_CONCURRENCY
}

#if SWIFT_CONCURRENCY_USES_DISPATCH
// This must take a DispatchQueueShim, not something like AnyObject,
// or else SILGen will emit a retain/release in unoptimized builds,
// which won't work because DispatchQueues aren't actually
// Swift-retainable.
@available(SwiftStdlib 5.1, *)
@_silgen_name("swift_task_enqueueOnDispatchQueue")
internal func _enqueueOnDispatchQueue(_ job: UnownedJob,
                                      queue: DispatchQueueShim)

/// Used by the runtime solely for the witness table it produces.
/// FIXME: figure out some way to achieve that which doesn't generate
/// all the other metadata
///
/// Expected to work for any primitive dispatch queue; note that this
/// means a dispatch_queue_t, which is not the same as DispatchQueue
/// on platforms where that is an instance of a wrapper class.
@available(SwiftStdlib 5.1, *)
internal final class DispatchQueueShim: @unchecked Sendable, SerialExecutor {
  func enqueue(_ job: UnownedJob) {
    _enqueueOnDispatchQueue(job, queue: self)
  }

  func asUnownedSerialExecutor() -> UnownedSerialExecutor {
    return unsafe UnownedSerialExecutor(ordinary: self)
  }
}
#endif // SWIFT_CONCURRENCY_USES_DISPATCH

@available(SwiftStdlib 6.1, *)
@_silgen_name("swift_task_deinitOnExecutor")
@usableFromInline
internal func _deinitOnExecutor(_ object: __owned AnyObject,
                                _ work: @convention(thin) (__owned AnyObject) -> Void,
                                _ executor: Builtin.Executor,
                                _ flags: Builtin.Word)
