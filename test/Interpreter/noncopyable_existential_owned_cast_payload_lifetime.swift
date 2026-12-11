// RUN: %target-run-simple-swift(-target %target-future-triple -enable-experimental-feature NoncopyableCasting) | %FileCheck %s
// RUN: %target-run-simple-swift(-O -target %target-future-triple -enable-experimental-feature NoncopyableCasting) | %FileCheck %s

// REQUIRES: swift_feature_NoncopyableCasting
// REQUIRES: executable_test
// UNSUPPORTED: use_os_stdlib
// UNSUPPORTED: back_deployment_runtime

// A class payload that's cast out of an owned non-Copyable existential
// parameter must stay alive after the call. At -O, SILCombine used to pass
// the specialized callee a copy of the payload that was made after the
// payload had been moved out of the existential, and later optimizations
// dropped that copy, so the payload was released while still in use.

protocol P: ~Copyable {}

final class Tracked: P {
  static var live = 0
  init() { Tracked.live += 1 }
  deinit { Tracked.live -= 1 }
}

// `__owned` rather than `consuming`, so that the cast reads the parameter
// directly instead of a local `var` copy of it.
func extract(_ box: __owned any P & ~Copyable) -> Tracked? {
  if case let v as Tracked = box { return v }
  return nil
}

do {
  let survivor = extract(Tracked())
  // CHECK: 1 true
  print(Tracked.live, survivor != nil)
}
// CHECK-NEXT: 0
print(Tracked.live)
