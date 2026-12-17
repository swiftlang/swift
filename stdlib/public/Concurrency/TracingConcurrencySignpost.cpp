//===--- TracingSignpost.cpp - Tracing with the signpost API -------*- C++ -*-//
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
//
// Concurrency tracing implemented with the os_signpost API.
//
//===----------------------------------------------------------------------===//

#if SWIFT_STDLIB_TRACING

#include "TracingConcurrencySignpost.h"
#include "swift/Runtime/EnvironmentVariables.h"
#include <stdio.h>

#define SWIFT_LOG_CONCURRENCY_SUBSYSTEM "com.apple.swift.concurrency"
// Signposts that need backtraces from go in Task. Everything else goes in a
// .Compact category, which is configured to omit backtraces.
#define SWIFT_LOG_TASK_CATEGORY "Task"
#define SWIFT_LOG_TASK_COMPACT_CATEGORY "Task.Compact"
#define SWIFT_LOG_ACTOR_COMPACT_CATEGORY "Actor.Compact"

namespace swift {
namespace concurrency {
namespace trace {

os_log_t TaskLog;
os_log_t TaskCompactLog;
os_log_t ActorCompactLog;
swift::once_t LogsToken;
bool TracingEnabled;

void setupLogs(void *unused) {
  if (!swift::runtime::trace::shouldEnableTracing()) {
    TracingEnabled = false;
    return;
  }

  TracingEnabled = true;

  const char *subsystem = SWIFT_LOG_CONCURRENCY_SUBSYSTEM;
  const char *envSubsystem =
      runtime::environment::concurrencyTracingSubsystem();
  if (envSubsystem && envSubsystem[0] != '\0')
    subsystem = envSubsystem;

  TaskLog = os_log_create(subsystem, SWIFT_LOG_TASK_CATEGORY);
  TaskCompactLog = os_log_create(subsystem, SWIFT_LOG_TASK_COMPACT_CATEGORY);
  ActorCompactLog = os_log_create(subsystem, SWIFT_LOG_ACTOR_COMPACT_CATEGORY);
}

} // namespace trace
} // namespace concurrency
} // namespace swift

#endif
