// Without the Concurrency PAL, the runtime calls the `swift_task_*Impl`
// entry points, which this executor implements.

// RUN: %empty-directory(%t)
// RUN: split-file %s %t
// RUN: %target-swift-frontend -enable-experimental-feature Embedded -parse-as-library %t/main.swift -c -o %t/a.o
// RUN: %target-clang -x c -std=c11 -I %swift_obj_root/include -c %t/executor.c -o %t/executor.o
// RUN: %target-embedded-link %target-clang-resource-dir-opt %t/a.o %t/executor.o -o %t/a.out %swift_obj_root/lib/swift/embedded/%module-target-triple/libswift_Concurrency.a %target-embedded-concurrency-threading-shim -dead_strip
// RUN: %target-run %t/a.out | %FileCheck %s

// REQUIRES: executable_test
// REQUIRES: optimized_stdlib
// REQUIRES: OS=macosx
// REQUIRES: swift_feature_Embedded
// UNSUPPORTED: swift_embedded_concurrency_platform

// CHECK: main
// CHECK-NEXT: executor: draining
// CHECK-NEXT: task
// CHECK-NEXT: 42

//--- main.swift

import _Concurrency

@main
struct Main {
  static func main() async {
    print("main")
    let t = Task {
      print("task")
      return 42
    }
    let v = await t.value
    print(v == 42 ? "42" : "???")
  }
}

//--- executor.c

#include <swift/ExecutorImpl.h>

#include <assert.h>
#include <stdio.h>

// A FIFO queue threaded through each job's `schedulerPrivate[0]`.
static SwiftJob *head = NULL;
static SwiftJob *tail = NULL;

SWIFT_CC(swift) void swift_task_enqueueGlobalImpl(SwiftJob *job) {
  job->schedulerPrivate[0] = NULL;
  if (tail)
    tail->schedulerPrivate[0] = job;
  else
    head = job;
  tail = job;
}

SWIFT_CC(swift) void swift_task_enqueueMainExecutorImpl(SwiftJob *job) {
  swift_task_enqueueGlobalImpl(job);
}

SWIFT_CC(swift) SwiftExecutorRef swift_task_getMainExecutorImpl(void) {
  return swift_executor_generic();
}

SWIFT_CC(swift) bool swift_task_isMainExecutorImpl(SwiftExecutorRef executor) {
  return swift_executor_isGeneric(executor);
}

SWIFT_CC(swift) void swift_task_asyncMainDrainQueueImpl(void) {
  printf("executor: draining\n");
  while (true) {
    SwiftJob *job = head;
    assert(job && "We shouldn't run out of jobs here.");
    head = (SwiftJob *)job->schedulerPrivate[0];
    if (!head)
      tail = NULL;
    swift_job_runSynchronously(job, swift_executor_generic());
  }
}
