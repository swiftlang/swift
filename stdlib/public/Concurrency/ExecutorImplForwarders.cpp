//===--- ExecutorImplForwarders.cpp - ExecutorImpl.h entry points ---------===//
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
//
// Forwards the `swift_task_*Impl` entry points, which the runtime calls
// without the Concurrency PAL, to the `_swift_concurrency_*` functions of the
// executor library this file is compiled into.
//
//===----------------------------------------------------------------------===//

#include "SwiftPlatform/Concurrency.h"
#include "ExecutorImpl.h"

#if !SWIFT_USE_EMBEDDED_SWIFT_CONCURRENCY_PLATFORM

SWIFT_CC(swift) void swift_task_enqueueGlobalImpl(SwiftJob *job) {
  _swift_concurrency_enqueueGlobal(job);
}

SWIFT_CC(swift) void swift_task_enqueueMainExecutorImpl(SwiftJob *job) {
  _swift_concurrency_enqueueMainExecutor(job);
}

SWIFT_CC(swift) void swift_task_asyncMainDrainQueueImpl(void) {
  _swift_concurrency_asyncMain();
}

SWIFT_CC(swift) SwiftExecutorRef swift_task_getMainExecutorImpl(void) {
  return _swift_concurrency_getMainExecutor();
}

SWIFT_CC(swift) bool swift_task_isMainExecutorImpl(SwiftExecutorRef executor) {
  return _swift_concurrency_isMainExecutor(executor);
}

#endif
