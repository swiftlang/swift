/*===--- PlatformClock.c - The system clocks of the Swift clocks -*- C -*-===*
 *
 * This source file is part of the Swift.org open source project
 *
 * Copyright (c) 2026 Apple Inc. and the Swift project authors
 * Licensed under Apache License v2.0 with Runtime Library Exception
 *
 * See https://swift.org/LICENSE.txt for license information
 * See https://swift.org/CONTRIBUTORS.txt for the list of Swift project authors
 *
 *===----------------------------------------------------------------------===*
 * The system calls of the hosted Swift clocks.
 *===----------------------------------------------------------------------===*/

#include <stdint.h>

#if defined(_WIN32)
#define WIN32_LEAN_AND_MEAN
#define NOMINMAX
#include <Windows.h>
#include <realtimeapiset.h>
#else
#include <errno.h>
#include <time.h>
#endif

#if defined(_WIN32) || defined(__CYGWIN__)
#define SWIFT_CLOCK_HIDDEN
#else
#define SWIFT_CLOCK_HIDDEN __attribute__((__visibility__("hidden")))
#endif

// The values of swift_clock_id in swift/Runtime/Concurrency.h.
enum { ContinuousClock = 1, SuspendingClock = 2 };

#if !defined(_WIN32)

#if defined(__APPLE__)
#define SWIFT_CONTINUOUS_CLOCK CLOCK_MONOTONIC_RAW
#define SWIFT_SUSPENDING_CLOCK CLOCK_UPTIME_RAW
#define SWIFT_SUSPENDING_RESOLUTION_CLOCK CLOCK_UPTIME_RAW
#elif defined(__linux__)
#define SWIFT_CONTINUOUS_CLOCK CLOCK_BOOTTIME
#define SWIFT_SUSPENDING_CLOCK CLOCK_MONOTONIC
#define SWIFT_SUSPENDING_RESOLUTION_CLOCK CLOCK_MONOTONIC_RAW
#elif defined(__FreeBSD__) || defined(__OpenBSD__)
#define SWIFT_CONTINUOUS_CLOCK CLOCK_MONOTONIC
#define SWIFT_SUSPENDING_CLOCK CLOCK_UPTIME
#define SWIFT_SUSPENDING_RESOLUTION_CLOCK CLOCK_UPTIME
#elif defined(__wasi__) || defined(__EMSCRIPTEN__) || defined(__CYGWIN__) ||   \
    defined(__HAIKU__)
// On Cygwin and Haiku, std::chrono::steady_clock also reads CLOCK_MONOTONIC.
#define SWIFT_CONTINUOUS_CLOCK CLOCK_MONOTONIC
#define SWIFT_SUSPENDING_CLOCK CLOCK_MONOTONIC
#define SWIFT_SUSPENDING_RESOLUTION_CLOCK CLOCK_MONOTONIC
#else
#error "The Swift clocks need an explicit clock branch for this platform"
#endif

static uint64_t nanosecondsOf(struct timespec value) {
  return (uint64_t)value.tv_sec * 1000000000u + (uint64_t)value.tv_nsec;
}

#endif // !defined(_WIN32)

/// The time of a runtime clock in nanoseconds.
SWIFT_CLOCK_HIDDEN uint64_t swift_concurrency_clockTime(int clock) {
#if defined(_WIN32)
  // The Win32 times count 100 ns units. These clocks must match libdispatch.
  ULONGLONG time;
  switch (clock) {
  case ContinuousClock:
    QueryInterruptTimePrecise(&time);
    return time * 100;
  case SuspendingClock:
    QueryUnbiasedInterruptTimePrecise(&time);
    return time * 100;
  default: {
    // FILETIME counts 100 ns units from January 1, 1601 (UTC).
    static const ULONGLONG unixEpochBias = 11644473600ull * 1000000000ull;
    FILETIME fileTime;
    ULARGE_INTEGER value;
    GetSystemTimePreciseAsFileTime(&fileTime);
    value.LowPart = fileTime.dwLowDateTime;
    value.HighPart = fileTime.dwHighDateTime;
    return value.QuadPart * 100ull - unixEpochBias;
  }
  }
#else
  clockid_t systemClock = clock == ContinuousClock   ? SWIFT_CONTINUOUS_CLOCK
                          : clock == SuspendingClock ? SWIFT_SUSPENDING_CLOCK
                                                     : CLOCK_REALTIME;
#if defined(__APPLE__)
  // Darwin's clock_gettime reads this value and splits it.
  return clock_gettime_nsec_np(systemClock);
#else
  struct timespec time = {0, 0};
  (void)clock_gettime(systemClock, &time);
  return nanosecondsOf(time);
#endif
#endif
}

/// The resolution of a runtime clock in nanoseconds.
SWIFT_CLOCK_HIDDEN uint64_t swift_concurrency_clockResolution(int clock) {
#if defined(_WIN32)
  (void)clock;
  return 100;
#else
  clockid_t systemClock =
      clock == ContinuousClock   ? SWIFT_CONTINUOUS_CLOCK
      : clock == SuspendingClock ? SWIFT_SUSPENDING_RESOLUTION_CLOCK
                                 : CLOCK_REALTIME;
  struct timespec resolution = {0, 0};
  (void)clock_getres(systemClock, &resolution);
  return nanosecondsOf(resolution);
#endif
}

/// Blocks the thread for the duration, and continues after a signal.
SWIFT_CLOCK_HIDDEN void swift_concurrency_clockSleep(int64_t seconds,
                                                      int64_t nanoseconds) {
#if defined(_WIN32)
  ULONGLONG now;
  QueryInterruptTimePrecise(&now);
  ULONGLONG delay =
      (ULONGLONG)seconds * 10000000u + (ULONGLONG)(nanoseconds / 100);
  ULONGLONG deadline = now + delay;
  while (deadline > now) {
    DWORD milliseconds = (DWORD)(delay / 10000);
    // For a sleep of more than 15 ms, SleepEx can return up to 15 ms early.
    if (milliseconds > 15)
      milliseconds += 15;
    (void)SleepEx(milliseconds, TRUE);
    QueryInterruptTimePrecise(&now);
    delay = deadline - now;
  }
#else
  struct timespec remaining;
  remaining.tv_sec = (time_t)seconds;
  remaining.tv_nsec = (long)nanoseconds;
  while (nanosleep(&remaining, &remaining) == -1 && errno == EINTR) {
  }
#endif
}
