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

// RUN: %target-run-simple-swift( -O -swift-version 6 -Xfrontend -disable-availability-checking %import-libdispatch)

// REQUIRES: executable_test
// REQUIRES: concurrency
// REQUIRES: libdispatch
// REQUIRES: synchronization
// REQUIRES: concurrency_runtime
// UNSUPPORTED: back_deployment_runtime
// UNSUPPORTED: back_deploy_concurrency
// UNSUPPORTED: freestanding
// UNSUPPORTED: single_threaded_concurrency

import Dispatch
import Synchronization

final class Probe: Sendable {
  let entered = DispatchSemaphore(value: 0)
  let calls = Mutex(0)
}

let rounds = 20_000
for iteration in 0..<rounds {
  let probe = Probe()
  let task = Task.detached {
    await withTaskCancellationHandler {
      probe.entered.signal()
      while !Task.isCancelled {}
    } onCancel: {
      probe.calls.withLock { $0 += 1 }
    }
  }

  precondition(probe.entered.wait(timeout: .now() + 10) == .success)
  task.cancel()
  await task.value
  let calls = probe.calls.withLock { $0 }
  if calls != 1 {
    fatalError("iteration \(iteration): expected one cancellation handler call, got \(calls)")
  }
}
