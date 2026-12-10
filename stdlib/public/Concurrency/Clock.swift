//===----------------------------------------------------------------------===//
//
// This source file is part of the Swift.org open source project
//
// Copyright (c) 2014 - 2021 Apple Inc. and the Swift project authors
// Licensed under Apache License v2.0 with Runtime Library Exception
//
// See https://swift.org/LICENSE.txt for license information
// See https://swift.org/CONTRIBUTORS.txt for the list of Swift project authors
//
//===----------------------------------------------------------------------===//
import Swift

/// A mechanism in which to measure time, and delay work until a given point
/// in time.
///
/// Types that conform to the `Clock` protocol define a concept of "now" which
/// is the specific instant in time that property is accessed. Any pair of calls
/// to the `now` property may have a minimum duration between them - this
/// minimum resolution is exposed by the `minimumResolution` property to inform
/// any user of the type the expected granularity of accuracy.
///
/// One of the primary uses for clocks is to schedule task sleeping. This method
/// resumes the calling task after a given deadline has been met or passed with
/// a given tolerance value. The tolerance is expected as a leeway around the
/// deadline. The clock may reschedule tasks within the tolerance to ensure
/// efficient execution of resumptions by reducing potential operating system
/// wake-ups. If no tolerance is specified (i.e. nil is passed in) the sleep
/// function is expected to schedule with a default tolerance strategy.
///
/// For more information about specific clocks see `ContinuousClock` and
/// `SuspendingClock`.
@available(StdlibDeploymentTarget 5.7, *)
public protocol Clock<Duration>: Sendable {
  associatedtype Duration
  associatedtype Instant: InstantProtocol where Instant.Duration == Duration

  var now: Instant { get }
  var minimumResolution: Instant.Duration { get }

#if !SWIFT_STDLIB_TASK_TO_THREAD_MODEL_CONCURRENCY
  func sleep(until deadline: Instant, tolerance: Instant.Duration?) async throws
#endif
}

#if !$Embedded && !SWIFT_STDLIB_TASK_TO_THREAD_MODEL_CONCURRENCY
/// A clock that can schedule work itself.
///
/// In the proposal this is a pair of requirements on `Clock` itself; here, where
/// they can't be added to `Clock` as SPI with defaults, they are the
/// requirements of a protocol that refines it.  A clock that is not a
/// `SchedulingClock` is scheduled by way of a task that calls its
/// `sleep(until:tolerance:)`, which is what the default for these requirements
/// will be.
///
/// `ContinuousClock` and `SuspendingClock` implement both `sleep` and
/// `schedule`: `sleep` hands the job that resumes the task to the task's
/// executor with `scheduleContinuous` or `scheduleSuspending`, and `schedule`
/// hands the job to the *default* executor with the same requirement, which the
/// default executor is required to implement directly.  A clock must implement
/// `sleep` or `schedule` (the defaults call one another, so a clock that
/// implements neither never finishes).  We expect a clock that wraps a platform
/// notification system to implement `schedule`, and `sleep` to follow from it,
/// and an existing clock to keep its `sleep`, so that the default `schedule` is
/// for compatibility, and for operations such as deadlines that need to
/// schedule a job against a clock that has no better way.
///
/// A clock that implements `sleep` by calling the executor's `schedule` must
/// also implement `schedule` in a way that doesn't lead back to that executor:
/// it should schedule against one of the standard clocks, or keep the work
/// itself and enqueue the job when the time arrives, since an executor that does
/// not recognise the clock will call the clock's `schedule`, and if that calls
/// the executor's for the same clock, that never ends.
///
/// A clock that keeps jobs itself (one over a hardware timer, say) conforms to
/// `JobCanceller` as well (so it must be a class), and names itself in the
/// tokens it returns; one that forwards to an executor returns the executor's
/// token.
///
/// Creating the job that resumes a task is not something that a clock outside
/// the standard library can do at present, since it depends on runtime support
/// that is not public.
@_spi(ExperimentalScheduling)
@available(StdlibDeploymentTarget 6.5, *)
public protocol SchedulingClock<Duration>: Clock<Duration> {
  /// Run the given job on an unspecified executor at some point after the fire
  /// time.
  ///
  /// - Parameters:
  ///   - job:       The job we wish to run.
  ///   - at:        The time at which we would like it to run.
  ///   - tolerance: The ideal maximum delay we are willing to tolerate.
  ///
  /// - Returns: a `ScheduledJobToken` that can be used to cancel the job before
  ///            it runs.
  ///
  /// The default implementation creates a task that calls `sleep(until:)` and
  /// then runs the job.  It exists for compatibility, and a clock should
  /// implement this, or `sleep`, itself: it is used by `Executor`'s default
  /// implementation for a clock that it doesn't recognise, and so by anything
  /// that schedules a job (such as a deadline) against a clock.
  func schedule(_ job: consuming ExecutorJob,
                at: SchedulingExecutorFireTime<Self>,
                tolerance: Duration?) -> ScheduledJobToken
}

@_spi(ExperimentalScheduling)
@available(StdlibDeploymentTarget 6.5, *)
extension SchedulingClock {
  /// Suspend until the instant, with a default implementation built on the
  /// executor's `schedule` for the executor that the task is running on: it
  /// wakes the task by scheduling the job that resumes it, so that a clock need
  /// only implement `schedule(_:at:tolerance:)` to be usable with
  /// `Task.sleep()`.  The executor asks the clock to schedule the job unless it
  /// knows the clock itself.  Cancelling the task fires the timer early, if the
  /// clock can, which then throws.
  public func sleep(
    until deadline: Instant, tolerance: Duration?
  ) async throws {
    guard #available(StdlibDeploymentTarget 6.5, *) else {
      fatalError("we shouldn't get here; if we have, availability is broken")
    }

    try await Task<Never, Never>._sleep(
      run: .at(deadline), tolerance: tolerance, clock: self)
  }
}

/// The canceller for a job that has been scheduled by way of a trampoline: a job
/// that the clock has, and which enqueues the job that was asked for.
///
/// Cancelling the trampoline early is just what cancelling the job should do,
/// but the clock may give the trampoline back, and the caller is not expecting
/// to be given a job that it has never seen, since it wants the one that it
/// asked for.  So we cancel the clock's token ourselves, and if we are given the
/// trampoline, enqueue it, which is what the clock would have done when it
/// ran it.  (We don't run it, as we may be in a task's cancellation handler.)
@available(StdlibDeploymentTarget 6.5, *)
@safe
private final class _TrampolineCanceller: JobCanceller, @unchecked Sendable {
  /// The clock's token for the trampoline.  It is only here so that a token can
  /// be borrowed from a class, which it can't be as a stored property, so it is
  /// kept by pointer: put there by `init`, and removed by `release(token:)`.
  private let clockToken: UnsafeMutablePointer<ScheduledJobToken>

  init(_ token: consuming ScheduledJobToken) {
    unsafe clockToken = UnsafeMutablePointer.allocate(capacity: 1)
    unsafe clockToken.initialize(to: token)
  }

  func cancel(jobWithToken token: borrowing ScheduledJobToken)
    -> JobCancellationResult {
    switch unsafe clockToken.pointee.cancel() {
    case .removed(let trampoline):
      Task<Never, Never>.defaultExecutor.enqueue(trampoline)
    case .cancelled:
      break
    }
    return .cancelled
  }

  /// The clock has the trampoline, not the job, so it is the one that needs to
  /// know.
  func escalate(jobWithToken token: borrowing ScheduledJobToken,
                to newPriority: JobPriority) {
    unsafe clockToken.pointee.escalate(to: newPriority)
  }

  func release(token: borrowing ScheduledJobToken) {
    unsafe clockToken.deinitialize(count: 1)
    unsafe clockToken.deallocate()
  }
}

/// Run `job` on `executor` at some point after the fire time, by scheduling a
/// trampoline job on `clock`, which enqueues `job` on `executor` when it runs.
///
/// Cancelling the trampoline runs it early, which is just what cancelling `job`
/// should do, so the clock's token for it serves as the token for `job`, by way
/// of `_TrampolineCanceller`.
@available(StdlibDeploymentTarget 6.5, *)
internal func _scheduleUsingTrampoline<Clk: SchedulingClock>(
  _ job: consuming ExecutorJob,
  on executor: some Executor,
  at fireTime: SchedulingExecutorFireTime<Clk>,
  tolerance: Clk.Duration?,
  clock: Clk
) -> ScheduledJobToken {
  let original = UnownedJob(job)

  let flags = taskCreateFlags(
    priority: TaskPriority(ExecutorJob(original).priority),
    isChildTask: false,
    copyTaskLocals: false,
    inheritContext: false,
    enqueueJob: false,
    addPendingGroupTaskUnconditionally: false,
    isDiscardingTask: false,
    isSynchronousStart: false
  )
  // This must not hop to another executor to do it: a clock runs the
  // trampoline where it wants the original to be enqueued, and an executor
  // that is not thread safe (the cooperative executor, say) can't be enqueued
  // on from some other thread.
  @_unsafeInheritExecutor
  func enqueueOriginal() async {
    executor.enqueue(original)
  }
  let (trampolineTask, _) = Builtin.createAsyncTask(flags, enqueueOriginal)
  let trampoline = ExecutorJob(
    context: Builtin.convertTaskToJob(trampolineTask))

  let clockToken = clock.schedule(trampoline, at: fireTime,
                                  tolerance: tolerance)
  return unsafe ScheduledJobToken(
    canceller: _TrampolineCanceller(clockToken), opaqueData: [0, 0])
}

/// A canceller for work that was handed to the runtime's global enqueue
/// functions, which can't cancel a timer.
///
/// This is the one canceller that is allowed to report `false` for a job that is
/// still waiting for its timer (see `JobCanceller.cancel(jobWithToken:)`): the
/// job stays queued until its deadline, and cancelling a continuation
/// scheduled this way throws when the timer fires rather than at once.
/// `Task.sleep()` doesn't schedule that way, because it uses a helper task when
/// there is no `SchedulingExecutor` to hand its continuation to.
@available(StdlibDeploymentTarget 6.5, *)
private final class _NonCancellingCanceller: JobCanceller, @unchecked Sendable {
  static let shared = _NonCancellingCanceller()

  func cancel(jobWithToken token: borrowing ScheduledJobToken)
    -> JobCancellationResult {
    return .cancelled
  }
}

/// Hand a job to the runtime's global enqueue function, which is how an
/// executor written in C (against `ExecutorImpl.h`) schedules, and which handles
/// both of the standard clocks but can't cancel.  `args` gives us the arguments
/// for that function.
@available(StdlibDeploymentTarget 6.5, *)
private func _scheduleOnGlobalEnqueue<C: Clock>(
  _ job: consuming ExecutorJob,
  at fireTime: SchedulingExecutorFireTime<C>,
  tolerance: C.Duration?,
  clock: C,
  args: (clockID: Int32, seconds: Int64, nanoseconds: Int64,
         toleranceSeconds: Int64, toleranceNanoseconds: Int64)
) -> ScheduledJobToken {
  _enqueueJobGlobalWithDeadline(
    args.seconds, args.nanoseconds,
    args.toleranceSeconds, args.toleranceNanoseconds,
    args.clockID, UnownedJob(job))
  return unsafe ScheduledJobToken(canceller: _NonCancellingCanceller.shared,
                                     opaqueData: [0, 0])
}

@_spi(ExperimentalScheduling)
@available(StdlibDeploymentTarget 6.5, *)
extension ContinuousClock: SchedulingClock {
  /// Schedule the job on the default executor.
  public func schedule(_ job: consuming ExecutorJob,
                       at fireTime: SchedulingExecutorFireTime<ContinuousClock>,
                       tolerance: Duration?) -> ScheduledJobToken {
    if let executor = Task<Never, Never>.defaultExecutor.asSchedulingExecutor {
      return executor.scheduleContinuous(job, at: fireTime, tolerance: tolerance)
    }
    let (clockID, seconds, nanoseconds) =
      timestamp(for: fireTime.asInstant(clock: self))
    let (toleranceSeconds, toleranceNanoseconds) = tolerance.map {
      $0._saturatedSecondsAndNanoseconds
    } ?? (0, -1)
    return _scheduleOnGlobalEnqueue(
      job, at: fireTime, tolerance: tolerance, clock: self,
      args: (clockID: clockID.rawValue, seconds: seconds,
             nanoseconds: nanoseconds, toleranceSeconds: toleranceSeconds,
             toleranceNanoseconds: toleranceNanoseconds))
  }
}

@_spi(ExperimentalScheduling)
@available(StdlibDeploymentTarget 6.5, *)
extension SuspendingClock: SchedulingClock {
  /// Schedule the job on the default executor.
  public func schedule(_ job: consuming ExecutorJob,
                       at fireTime: SchedulingExecutorFireTime<SuspendingClock>,
                       tolerance: Duration?) -> ScheduledJobToken {
    if let executor = Task<Never, Never>.defaultExecutor.asSchedulingExecutor {
      return executor.scheduleSuspending(job, at: fireTime, tolerance: tolerance)
    }
    let (clockID, seconds, nanoseconds) =
      timestamp(for: fireTime.asInstant(clock: self))
    let (toleranceSeconds, toleranceNanoseconds) = tolerance.map {
      $0._saturatedSecondsAndNanoseconds
    } ?? (0, -1)
    return _scheduleOnGlobalEnqueue(
      job, at: fireTime, tolerance: tolerance, clock: self,
      args: (clockID: clockID.rawValue, seconds: seconds,
             nanoseconds: nanoseconds, toleranceSeconds: toleranceSeconds,
             toleranceNanoseconds: toleranceNanoseconds))
  }
}

// MARK: - Scheduling on an executor

/// Schedule a job on `executor`, which is a `SchedulingExecutor`: by way of the
/// requirement for the clock, if it is a standard one, so that there is no
/// generic call for the clocks that nearly everything uses, and otherwise by
/// way of the generic one.
@available(StdlibDeploymentTarget 6.5, *)
internal func _schedule<C: Clock>(
  _ job: consuming ExecutorJob,
  on executor: any SchedulingExecutor,
  at fireTime: SchedulingExecutorFireTime<C>,
  tolerance: C.Duration?,
  clock: C
) -> ScheduledJobToken {
  // A comparison of metadata pointers, rather than a dynamic cast.
  if C.self == ContinuousClock.self {
    return executor.scheduleContinuous(
      job,
      at: unsafe unsafeBitCast(
        fireTime, to: SchedulingExecutorFireTime<ContinuousClock>.self),
      tolerance: unsafe unsafeBitCast(tolerance, to: Duration?.self))
  }
  if C.self == SuspendingClock.self {
    return executor.scheduleSuspending(
      job,
      at: unsafe unsafeBitCast(
        fireTime, to: SchedulingExecutorFireTime<SuspendingClock>.self),
      tolerance: unsafe unsafeBitCast(tolerance, to: Duration?.self))
  }
  return executor.schedule(job, at: fireTime, tolerance: tolerance,
                           clock: clock)
}

/// What the default `scheduleContinuous` and `scheduleSuspending` do: schedule
/// a trampoline on the default executor, which enqueues `job` on `executor` when
/// the time comes.
///
/// The default executor has to do the scheduling itself, so that it does not
/// come back here for ever.
@available(StdlibDeploymentTarget 6.5, *)
internal func _scheduleViaDefaultExecutor<Clk: SchedulingClock>(
  _ job: consuming ExecutorJob,
  on executor: some Executor,
  at fireTime: SchedulingExecutorFireTime<Clk>,
  tolerance: Clk.Duration?,
  clock: Clk
) -> ScheduledJobToken {
  let defaultExecutor: AnyObject = Task<Never, Never>.defaultExecutor
  if (executor as AnyObject) === defaultExecutor {
    fatalError("""
      the default executor must implement scheduleContinuous and \
      scheduleSuspending itself, or provide its own \
      swift_task_enqueueGlobalWithDeadlineImpl
      """)
  }
  return _scheduleUsingTrampoline(job, on: executor, at: fireTime,
                                  tolerance: tolerance, clock: clock)
}

// MARK: - Forwarding from executors

@available(StdlibDeploymentTarget 6.5, *)
private func _open<E: SchedulingClock, C: Clock>(
  _ schedulingClock: E,
  _ job: consuming ExecutorJob,
  on executor: some Executor,
  at fireTime: SchedulingExecutorFireTime<C>,
  tolerance: C.Duration?
) -> ScheduledJobToken {
  // `E` is the dynamic type of the clock that `C` was, so these can't fail.
  return _scheduleUsingTrampoline(
    job, on: executor,
    at: fireTime as! SchedulingExecutorFireTime<E>,
    tolerance: tolerance as! E.Duration?,
    clock: schedulingClock)
}

/// The canceller for a job that is waiting for a task that calls a clock's
/// `sleep`, which is how we schedule against a clock that cannot schedule a
/// job itself.  Cancelling the task makes the sleep end, and the job is then
/// enqueued, so the job runs promptly.
@available(StdlibDeploymentTarget 6.5, *)
private final class _SleepTaskCanceller: JobCanceller, @unchecked Sendable {
  var task: Task<Void, Never>? = nil

  func cancel(jobWithToken token: borrowing ScheduledJobToken)
    -> JobCancellationResult {
    task?.cancel()
    return .cancelled
  }
}

/// Run a job on `executor` at some point after the fire time, against a clock
/// that cannot schedule a job: we make a task that sleeps until then, and
/// enqueues the job.
///
/// This is slower than a clock that schedules for itself, and is only for
/// compatibility with clocks that have only `sleep(until:tolerance:)`.
@available(StdlibDeploymentTarget 6.5, *)
private func _scheduleUsingSleepTask<C: Clock>(
  _ job: consuming ExecutorJob,
  on executor: some Executor,
  at fireTime: SchedulingExecutorFireTime<C>,
  tolerance: C.Duration?,
  clock: C
) -> ScheduledJobToken {
  let original = UnownedJob(job)
  let canceller = _SleepTaskCanceller()
  nonisolated(unsafe) let instant = fireTime.asInstant(clock: clock)
  nonisolated(unsafe) let tolerance = tolerance
  nonisolated(unsafe) let executor = executor
  canceller.task = Task.detached(
    priority: TaskPriority(ExecutorJob(original).priority)) {
    // A cancelled sleep throws, and that is how it ends early.
    try? await clock.sleep(until: instant, tolerance: tolerance)
    executor.enqueue(ExecutorJob(original))
  }
  return unsafe ScheduledJobToken(canceller: canceller, opaqueData: [0, 0])
}

/// Run a job on `executor` at some point after the fire time against a clock
/// that the executor does not recognise: by asking the clock to schedule a
/// trampoline that enqueues the job, if it is a `SchedulingClock`, and
/// otherwise by way of a task that sleeps.
@available(StdlibDeploymentTarget 6.5, *)
internal func _scheduleUsingClock<C: Clock>(
  _ job: consuming ExecutorJob,
  on executor: some Executor,
  at fireTime: SchedulingExecutorFireTime<C>,
  tolerance: C.Duration?,
  clock: C
) -> ScheduledJobToken {
  if let schedulingClock = clock as? any SchedulingClock {
    return _open(schedulingClock, job, on: executor,
                 at: fireTime, tolerance: tolerance)
  }
  return _scheduleUsingSleepTask(job, on: executor, at: fireTime,
                                 tolerance: tolerance, clock: clock)
}
#endif // !$Embedded && !SWIFT_STDLIB_TASK_TO_THREAD_MODEL_CONCURRENCY

@available(StdlibDeploymentTarget 5.7, *)
extension Clock {
  /// Measure the elapsed time to execute a closure.
  ///
  ///       let clock = ContinuousClock()
  ///       let elapsed = clock.measure {
  ///          someWork()
  ///       }
  @available(StdlibDeploymentTarget 5.7, *)
  public func measure(_ work: () throws -> Void) rethrows -> Instant.Duration {
    let start = now
    try work()
    let end = now
    return start.duration(to: end)
  }

  /// Measure the elapsed time to execute an asynchronous closure.
  ///
  ///       let clock = ContinuousClock()
  ///       let elapsed = await clock.measure {
  ///          await someWork()
  ///       }
  @available(StdlibDeploymentTarget 5.7, *)
  @export(implementation)
  public nonisolated(nonsending) func measure(
    _ work: nonisolated(nonsending) () async throws -> Void
  ) async rethrows -> Instant.Duration {
    let start = now
    try await work()
    let end = now
    return start.duration(to: end)
  }

  @available(StdlibDeploymentTarget 5.7, *)
  @export(implementation)
  @available(*, deprecated, message: "Replaced by nonisolated(nonsending) overload")
  public func measure(
    isolation: isolated (any Actor)? = #isolation,
    _ work: () async throws -> Void
  ) async rethrows -> Instant.Duration {
    let start = now
    try await work()
    let end = now
    return start.duration(to: end)
  }

  // Note: hack to stage out @_unsafeInheritExecutor forms of various functions
  // in favor of #isolation. The _unsafeInheritExecutor_ prefix is meaningful
  // to the type checker.
  //
  // This function also doubles as an ABI-compatibility shim predating the
  // introduction of #isolation.
  @available(StdlibDeploymentTarget 5.7, *)
  @_silgen_name("$ss5ClockPsE7measurey8DurationQzyyYaKXEYaKF")
  @_unsafeInheritExecutor // for ABI compatibility
  public func _unsafeInheritExecutor_measure(
    _ work: () async throws -> Void
  ) async rethrows -> Instant.Duration {
    let start = now
    try await work()
    let end = now
    return start.duration(to: end)
  }
}

#if !SWIFT_STDLIB_TASK_TO_THREAD_MODEL_CONCURRENCY
@available(StdlibDeploymentTarget 5.7, *)
extension Clock {
  /// Suspends for the given duration.
  ///
  /// Prefer to use the `sleep(until:tolerance:)` method on `Clock` if you have
  /// access to an absolute instant.
  @available(StdlibDeploymentTarget 5.7, *)
  @export(implementation)
  public func sleep(
    for duration: Instant.Duration,
    tolerance: Instant.Duration? = nil
  ) async throws {
    try await sleep(until: now.advanced(by: duration), tolerance: tolerance)
  }
}
#endif

@available(StdlibDeploymentTarget 5.7, *)
extension Duration {
  /// The duration as whole seconds and nanoseconds, rather than trapping if
  /// the seconds don't fit in an `Int64`.
  ///
  /// Durations beyond the range of `Int64` seconds saturate at the
  /// corresponding limit, `Int64.max` or `Int64.min`.
  internal var _saturatedSecondsAndNanoseconds:
    (seconds: Int64, nanoseconds: Int64)
  {
    // The duration is a 128-bit count of attoseconds, so its whole seconds
    // only fit in an Int64 when the high word is within +/- (2^63 * 1e18) / 2^64.
    let limit: Int64 = 500_000_000_000_000_000
    if _high >= limit {
      return (seconds: Int64.max, nanoseconds: 999_999_999)
    }
    if _high < -limit {
      return (seconds: Int64.min, nanoseconds: -999_999_999)
    }
    let (seconds, attoseconds) = components
    return (seconds: seconds, nanoseconds: attoseconds / 1_000_000_000)
  }
}

enum _ClockID: Int32 {
  case continuous = 1
  case suspending = 2
  case walltime = 3
}

/// Identifier for the standard library clocks.
@nonexhaustive
@available(StdlibDeploymentTarget 6.5, *)
public enum SystemClockID: UInt8, Sendable, Hashable {
  case continuous = 1
  case suspending = 2
}

@available(StdlibDeploymentTarget 5.7, *)
@_silgen_name("swift_get_time")
internal func _getTime(
  seconds: UnsafeMutablePointer<Int64>,
  nanoseconds: UnsafeMutablePointer<Int64>,
  clock: CInt)

@available(StdlibDeploymentTarget 5.7, *)
@_silgen_name("swift_get_clock_res")
internal func _getClockRes(
  seconds: UnsafeMutablePointer<Int64>,
  nanoseconds: UnsafeMutablePointer<Int64>,
  clock: CInt)

@available(StdlibDeploymentTarget 6.3, *)
@_silgen_name("swift_sleep")
internal func _sleep(
  seconds: Int64,
  nanoseconds: Int64)

#if $Embedded
@_extern(c, "_swift_clockContinuous_getTime")
internal func _platformContinuousTime(
  _ seconds: UnsafeMutablePointer<Int64>,
  _ nanoseconds: UnsafeMutablePointer<Int64>)

@_extern(c, "_swift_clockContinuous_getResolution")
internal func _platformContinuousResolution(
  _ seconds: UnsafeMutablePointer<Int64>,
  _ nanoseconds: UnsafeMutablePointer<Int64>)

@_extern(c, "_swift_clockSuspending_getTime")
internal func _platformSuspendingTime(
  _ seconds: UnsafeMutablePointer<Int64>,
  _ nanoseconds: UnsafeMutablePointer<Int64>)

@_extern(c, "_swift_clockSuspending_getResolution")
internal func _platformSuspendingResolution(
  _ seconds: UnsafeMutablePointer<Int64>,
  _ nanoseconds: UnsafeMutablePointer<Int64>)
#endif
