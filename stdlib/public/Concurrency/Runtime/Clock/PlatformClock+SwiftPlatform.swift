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
// The clocks of Embedded Swift, read through the platform abstraction layer.
//===----------------------------------------------------------------------===//

import Swift
internal import SwiftPlatform

enum PlatformClock {
  static var continuousTime: (seconds: Int64, nanoseconds: Int64) {
    var value: (seconds: Int64, nanoseconds: Int64) = (0, 0)
    // SAFETY: both pointers are valid for the duration of the call.
    unsafe _swift_clockContinuous_getTime(&value.seconds, &value.nanoseconds)
    return value
  }

  static var continuousResolution: (seconds: Int64, nanoseconds: Int64) {
    var value: (seconds: Int64, nanoseconds: Int64) = (0, 0)
    // SAFETY: both pointers are valid for the duration of the call.
    unsafe _swift_clockContinuous_getResolution(
      &value.seconds, &value.nanoseconds)
    return value
  }

  static var suspendingTime: (seconds: Int64, nanoseconds: Int64) {
    var value: (seconds: Int64, nanoseconds: Int64) = (0, 0)
    // SAFETY: both pointers are valid for the duration of the call.
    unsafe _swift_clockSuspending_getTime(&value.seconds, &value.nanoseconds)
    return value
  }

  static var suspendingResolution: (seconds: Int64, nanoseconds: Int64) {
    var value: (seconds: Int64, nanoseconds: Int64) = (0, 0)
    // SAFETY: both pointers are valid for the duration of the call.
    unsafe _swift_clockSuspending_getResolution(
      &value.seconds, &value.nanoseconds)
    return value
  }
}
