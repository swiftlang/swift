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

@available(StdlibDeploymentTarget 5.7, *)
extension Clock {
  /// Measure the elapsed time to execute a closure.
  ///
  ///       let clock = ContinuousClock()
  ///       let elapsed = clock.measure {
  ///          someWork()
  ///       }
  @available(StdlibDeploymentTarget 5.7, *)
  @export(implementation)
  public func measure(_ work: @once () throws -> Void) rethrows -> Instant.Duration {
    let start = now
    try work()
    let end = now
    return start.duration(to: end)
  }

  // ABI: Preserves the entry point from before `work` was exactly-once.
  @available(StdlibDeploymentTarget 5.7, *)
  @_spi(SwiftStdlibLegacyABI) @available(swift, obsoleted: 1)
  @abi(
    func measure(
      _ work: () throws -> Void
    ) rethrows -> Instant.Duration
  )
  @usableFromInline
  internal func __abi_measure(
    _ work: () throws -> Void
  ) rethrows -> Instant.Duration {
    return try measure(work)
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
    _ work: nonisolated(nonsending) @once () async throws -> Void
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
    _ work: @once () async throws -> Void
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
