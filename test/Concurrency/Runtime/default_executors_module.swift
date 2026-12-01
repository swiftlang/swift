// The `swift_createExecutors()` call that installs the executor factory is only
// emitted with availability checking disabled, because the
// `CustomGlobalExecutors` feature availability is still `FUTURE`.
// RUN: %target-run-simple-swift(-parse-as-library -Xfrontend -disable-availability-checking -Xfrontend -enable-implicit-default-executors-module-import) | %FileCheck %s --check-prefix=PLATFORM
// RUN: %target-run-simple-swift(-parse-as-library -Xfrontend -disable-availability-checking -Xfrontend -enable-implicit-default-executors-module-import -D IMPORT_PLATFORM_EXECUTORS) | %FileCheck %s --check-prefixes=PLATFORM,BOTH
// RUN: %target-run-simple-swift(-parse-as-library -Xfrontend -disable-availability-checking) | %FileCheck %s --check-prefix=CONCURRENCY

// REQUIRES: executable_test
// REQUIRES: concurrency
// REQUIRES: concurrency_runtime
// REQUIRES: platform_executors
// REQUIRES: OS=linux-gnu

// UNSUPPORTED: back_deployment_runtime
// UNSUPPORTED: freestanding

// The program doesn't declare a `DefaultExecutorFactory`. With the implicit
// import of `_DefaultExecutors`, the `async` entry point installs the `pthread`
// executors of `PlatformExecutors`, whether or not the program imports it.
// Without it, the Dispatch executors of `_Concurrency`.

#if IMPORT_PLATFORM_EXECUTORS
@_spi(ExperimentalCustomExecutors) import PlatformExecutors
#endif
@_spi(ExperimentalCustomExecutors) import _Concurrency

actor Counter {
  var value = 0
  func increment() -> Int {
    value += 1
    return value
  }
}

@main struct Main {
  static func main() async {
    // PLATFORM: main executor: PlatformExecutors.PThreadMainExecutor
    // `_Concurrency` uses the ABI module name `Swift`.
    // CONCURRENCY: main executor: Swift.DispatchMainExecutor
    print("main executor: \(String(reflecting: type(of: MainActor.executor)))")

    // PLATFORM: default executor: PlatformExecutors.PThreadTaskExecutor
    // CONCURRENCY: default executor: Swift.DispatchGlobalTaskExecutor
    print("default executor: \(String(reflecting: type(of: Task.defaultExecutor)))")

#if IMPORT_PLATFORM_EXECUTORS
    // BOTH: PThreadTaskExecutor: PlatformExecutors.PThreadTaskExecutor
    print("PThreadTaskExecutor: \(String(reflecting: PThreadTaskExecutor.self))")
    // BOTH: PlatformExecutorFactory: PlatformExecutors.PlatformExecutorFactory
    print("PlatformExecutorFactory: \(String(reflecting: PlatformExecutorFactory.self))")
#endif

    // Run some tasks on the default executor and hop back to the main actor.
    let counter = Counter()
    let total = await withTaskGroup(of: Int.self) { group in
      for _ in 0..<100 {
        group.addTask { await counter.increment() }
      }
      return await group.reduce(0) { max($0, $1) }
    }
    await MainActor.run {
      // PLATFORM: total: 100
      // CONCURRENCY: total: 100
      print("total: \(total)")
    }
  }
}
