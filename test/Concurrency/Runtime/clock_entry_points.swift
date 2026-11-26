// RUN: %empty-directory(%t)
// RUN: %target-build-swift -target %target-swift-5.7-abi-triple -parse-as-library %s -o %t/a.out
// RUN: %target-codesign %t/a.out
// RUN: %target-run %t/a.out | %FileCheck %s

// Checks swift_get_time, swift_get_clock_res and swift_sleep.

// REQUIRES: executable_test
// REQUIRES: concurrency
// REQUIRES: concurrency_runtime

// UNSUPPORTED: back_deployment_runtime
// UNSUPPORTED: back_deploy_concurrency
// UNSUPPORTED: use_os_stdlib
// UNSUPPORTED: freestanding

#if canImport(Darwin)
import Darwin
#elseif canImport(Glibc)
import Glibc
#elseif canImport(Musl)
import Musl
#elseif canImport(Android)
import Android
#elseif canImport(WASILibc)
import WASILibc
#elseif canImport(EmscriptenLibc)
import EmscriptenLibc
#elseif canImport(CRT)
import CRT
#endif

@_silgen_name("swift_get_time")
func swift_get_time(
  _ seconds: UnsafeMutablePointer<Int64>,
  _ nanoseconds: UnsafeMutablePointer<Int64>,
  _ clock: CInt)

@_silgen_name("swift_get_clock_res")
func swift_get_clock_res(
  _ seconds: UnsafeMutablePointer<Int64>,
  _ nanoseconds: UnsafeMutablePointer<Int64>,
  _ clock: CInt)

@_silgen_name("swift_sleep")
func swift_sleep(_ seconds: Int64, _ nanoseconds: Int64)

let nanosecondsPerSecond: Int64 = 1_000_000_000

func nanoseconds(_ duration: Duration) -> Int64 {
  let (seconds, attoseconds) = duration.components
  return seconds * nanosecondsPerSecond + attoseconds / 1_000_000_000
}

func runtimeTime(_ clock: CInt) -> Int64 {
  var seconds: Int64 = 0
  var nanoseconds: Int64 = 0
  swift_get_time(&seconds, &nanoseconds, clock)
  return seconds * nanosecondsPerSecond + nanoseconds
}

func runtimeResolution(_ clock: CInt) -> (seconds: Int64, nanoseconds: Int64) {
  var seconds: Int64 = -1
  var nanoseconds: Int64 = -1
  swift_get_clock_res(&seconds, &nanoseconds, clock)
  return (seconds, nanoseconds)
}

// The time of the Swift clock with the same ID. An Instant stores only a
// Duration. The wall clock has no Swift clock, so time() gives whole seconds.
func referenceTime(_ clock: CInt) -> Int64 {
  switch clock {
  case 1: nanoseconds(unsafeBitCast(ContinuousClock.now, to: Duration.self))
  case 2: nanoseconds(unsafeBitCast(SuspendingClock.now, to: Duration.self))
  default: Int64(time(nil)) * nanosecondsPerSecond
  }
}

func referenceResolution(_ clock: CInt) -> Int64? {
  switch clock {
  case 1: nanoseconds(ContinuousClock().minimumResolution)
  case 2: nanoseconds(SuspendingClock().minimumResolution)
  default: nil
  }
}

#if canImport(Darwin) || os(Linux) || os(Android) || os(FreeBSD) || os(OpenBSD)
// The C library clocks of the runtime clock IDs: the clock of the time, and
// the clock of the resolution. Kept in sync with PlatformClock.c.
#if canImport(Darwin)
let systemClocks: [CInt: (time: clockid_t, resolution: clockid_t)] = [
  1: (CLOCK_MONOTONIC_RAW, CLOCK_MONOTONIC_RAW),
  2: (CLOCK_UPTIME_RAW, CLOCK_UPTIME_RAW),
  3: (CLOCK_REALTIME, CLOCK_REALTIME),
]
#elseif os(Linux) || os(Android)
let systemClocks: [CInt: (time: clockid_t, resolution: clockid_t)] = [
  1: (CLOCK_BOOTTIME, CLOCK_BOOTTIME),
  2: (CLOCK_MONOTONIC, CLOCK_MONOTONIC_RAW),
  3: (CLOCK_REALTIME, CLOCK_REALTIME),
]
#else
let systemClocks: [CInt: (time: clockid_t, resolution: clockid_t)] = [
  1: (CLOCK_MONOTONIC, CLOCK_MONOTONIC),
  2: (CLOCK_UPTIME, CLOCK_UPTIME),
  3: (CLOCK_REALTIME, CLOCK_REALTIME),
]
#endif

func systemTime(_ clock: clockid_t) -> Int64 {
  var time = timespec()
  clock_gettime(clock, &time)
  return Int64(time.tv_sec) * nanosecondsPerSecond + Int64(time.tv_nsec)
}

func matchesSystemTime(_ id: CInt) -> Bool {
  let clock = systemClocks[id]!.time
  let before = systemTime(clock)
  let value = runtimeTime(id)
  let after = systemTime(clock)
  return before <= value && value <= after
}

func matchesSystemResolution(_ id: CInt) -> Bool {
  var expected = timespec()
  clock_getres(systemClocks[id]!.resolution, &expected)
  return runtimeResolution(id) == (Int64(expected.tv_sec), Int64(expected.tv_nsec))
}
#elseif os(Windows)
func matchesSystemTime(_ id: CInt) -> Bool { true }

// The Win32 clocks of PlatformClock.c count 100 ns units.
func matchesSystemResolution(_ id: CInt) -> Bool {
  runtimeResolution(id) == (0, 100)
}
#else
// On WASI, clockid_t is a pointer that Swift cannot form, so only the checks
// against the Swift clocks run.
func matchesSystemTime(_ id: CInt) -> Bool { true }
func matchesSystemResolution(_ id: CInt) -> Bool { true }
#endif

@main
struct Main {
  static func main() {
    for (id, name) in [(CInt(1), "continuous"), (2, "suspending"), (3, "wall")] {
      // time() can lag the precise wall clock, and it drops the fraction.
      let slack = id == 3 ? nanosecondsPerSecond : 0
      let before = referenceTime(id)
      let value = runtimeTime(id)
      let after = referenceTime(id)
      let time = before - slack <= value && value <= after + slack
        && value <= runtimeTime(id) && matchesSystemTime(id)
      print("\(name) time: \(time)")

      let resolution = runtimeResolution(id)
      let positive = resolution.seconds == 0 && resolution.nanoseconds > 0
      let same = referenceResolution(id).map { $0 == resolution.nanoseconds }
      print("\(name) resolution: \(positive && same != false && matchesSystemResolution(id))")
    }
    // CHECK: continuous time: true
    // CHECK-NEXT: continuous resolution: true
    // CHECK-NEXT: suspending time: true
    // CHECK-NEXT: suspending resolution: true
    // CHECK-NEXT: wall time: true
    // CHECK-NEXT: wall resolution: true

    let start = runtimeTime(1)
    swift_sleep(0, 20_000_000)
    print("sleep: \(runtimeTime(1) - start >= 20_000_000)")
    // CHECK-NEXT: sleep: true
  }
}
