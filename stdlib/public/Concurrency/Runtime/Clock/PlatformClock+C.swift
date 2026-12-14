//===----------------------------------------------------------------------===//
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
// The hosted clocks, read through the C functions of PlatformClock.c.
//===----------------------------------------------------------------------===//

import Swift

@_extern(c, "swift_concurrency_clockTime")
private func _platformClockTime(_ clock: CInt) -> UInt64

@_extern(c, "swift_concurrency_clockResolution")
private func _platformClockResolution(_ clock: CInt) -> UInt64

@_extern(c, "swift_concurrency_clockSleep")
private func _platformClockSleep(_ seconds: Int64, _ nanoseconds: Int64)

enum PlatformClock {
  static var continuousTime: (seconds: Int64, nanoseconds: Int64) {
    split(_platformClockTime(_ClockID.continuous.rawValue))
  }

  static var continuousResolution: (seconds: Int64, nanoseconds: Int64) {
    split(_platformClockResolution(_ClockID.continuous.rawValue))
  }

  static var suspendingTime: (seconds: Int64, nanoseconds: Int64) {
    split(_platformClockTime(_ClockID.suspending.rawValue))
  }

  static var suspendingResolution: (seconds: Int64, nanoseconds: Int64) {
    split(_platformClockResolution(_ClockID.suspending.rawValue))
  }

  static var wallTime: (seconds: Int64, nanoseconds: Int64) {
    split(_platformClockTime(_ClockID.walltime.rawValue))
  }

  static var wallResolution: (seconds: Int64, nanoseconds: Int64) {
    split(_platformClockResolution(_ClockID.walltime.rawValue))
  }

  static func sleep(seconds: Int64, nanoseconds: Int64) {
    _platformClockSleep(seconds, nanoseconds)
  }

  private static func split(
    _ nanoseconds: UInt64
  ) -> (seconds: Int64, nanoseconds: Int64) {
    (Int64(truncatingIfNeeded: nanoseconds / 1_000_000_000),
     Int64(truncatingIfNeeded: nanoseconds % 1_000_000_000))
  }
}
