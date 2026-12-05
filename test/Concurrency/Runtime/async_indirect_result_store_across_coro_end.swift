// RUN: %target-run-simple-swift( -Xfrontend -disable-availability-checking -parse-as-library -Onone) | %FileCheck %s
// RUN: %target-run-simple-swift( -Xfrontend -disable-availability-checking -parse-as-library -O) | %FileCheck %s
// RUN: %target-run-simple-swift( -Xfrontend -disable-availability-checking -parse-as-library -Osize) | %FileCheck %s

// REQUIRES: executable_test
// REQUIRES: concurrency
// REQUIRES: concurrency_runtime
// UNSUPPORTED: freestanding
// UNSUPPORTED: back_deployment_runtime

// https://github.com/swiftlang/swift/issues/94708
//
// The child task returns its tuple indirectly. `id` is stored into the result
// buffer before the suspending call, and again on the `catch` path. Before
// lowering, both exits of the async function end in `llvm.coro.end.async`
// followed by `unreachable` rather than a `ret`. LLVM's DSE skipped such exits
// in its CFG walk, so it treated the store on the `catch` path as killing the
// first store and deleted it, and the success path returned a zeroed `id`.

func load(_ id: Int) async throws -> [String] {
  try await Task.sleep(for: .milliseconds(1))
  return ["\(id)"]
}

func run() async -> [Int] {
  await withTaskGroup(of: (Int, [String]?).self) { group in
    for id in [1, 2] {
      group.addTask {
        do { return (id, try await load(id)) } catch { return (id, nil) }
      }
    }
    var ids: [Int] = []
    for await (id, _) in group { ids.append(id) }
    return ids.sorted()
  }
}

@main enum Main {
  static func main() async {
    // CHECK: [1, 2]
    print(await run())
  }
}
