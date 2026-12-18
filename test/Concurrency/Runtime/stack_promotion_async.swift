// RUN: %empty-directory(%t)
// RUN: %target-build-swift -target %target-swift-5.1-abi-triple -O -module-name main -parse-as-library %s -o %t/a.out
// RUN: %target-codesign %t/a.out
// RUN: %target-run %t/a.out | %FileCheck %s --check-prefix=OUTPUT
// RUN: %target-build-swift -target %target-swift-5.1-abi-triple -O -wmo -module-name main -parse-as-library %s -o %t/a-wmo.out
// RUN: %target-codesign %t/a-wmo.out
// RUN: %target-run %t/a-wmo.out | %FileCheck %s --check-prefix=OUTPUT
// RUN: %target-swift-frontend -target %target-swift-5.1-abi-triple -O -module-name main -parse-as-library -emit-sil %s | %FileCheck %s --check-prefix=SIL

// REQUIRES: executable_test
// REQUIRES: concurrency
// REQUIRES: concurrency_runtime
// REQUIRES: optimized_stdlib
// UNSUPPORTED: back_deployment_runtime

// End-to-end tests for stack-promoted objects in async functions.
//
// A stack-promoted object that is alive across a suspension point lives in the
// async frame. The run lines check that it keeps its value across the
// suspension and that its deinit runs. The SIL checks make sure that the
// objects are still promoted, or, if they escape into a task, not promoted.

nonisolated(unsafe) var events: [String] = []

final class Tracked {
  var x: Int
  init(_ x: Int) { self.x = x }
  deinit { events.append("deinit \(x)") }
}

@inline(never) func look(_ t: Tracked) -> Int { t.x }

@inline(never) func pause(_ i: Int) async -> Int {
  await Task.yield()
  return i + 1
}

// SIL-LABEL: sil hidden [noinline] @$s4main11acrossAwaityS2iYaF :
// SIL:         alloc_ref [stack] $Tracked
// SIL:       } // end sil function '$s4main11acrossAwaityS2iYaF'
@inline(never) func acrossAwait(_ n: Int) async -> Int {
  let t = Tracked(n)
  let r = await pause(look(t))
  return r * 100 + look(t)
}

// A new object in each iteration, each alive across two suspension points.
// SIL-LABEL: sil hidden [noinline] @$s4main11awaitInLoopyS2iYaF :
// SIL:         alloc_ref [stack] $Tracked
// SIL:       } // end sil function '$s4main11awaitInLoopyS2iYaF'
@inline(never) func awaitInLoop(_ n: Int) async -> Int {
  var s = 0
  for i in 0..<n {
    let t = Tracked(i)
    s += await pause(look(t))
    s += await pause(look(t) * 10)
  }
  return s
}

// The object escapes into a child task. It must not be promoted.
// SIL-LABEL: sil hidden [noinline] @$s4main8intoTaskyS2iYaF :
// SIL-NOT:     [stack]
// SIL:       } // end sil function '$s4main8intoTaskyS2iYaF'
@inline(never) func intoTask(_ n: Int) async -> Int {
  let t = Tracked(n)
  let task = Task { () -> Int in
    await Task.yield()
    return look(t) * 2
  }
  return await task.value
}

// The object is captured by `async let`.
// SIL-LABEL: sil hidden [noinline] @$s4main8asyncLetyS2iYaF :
// SIL-NOT:     [stack]
// SIL:       } // end sil function '$s4main8asyncLetyS2iYaF'
@inline(never) func asyncLet(_ n: Int) async -> Int {
  let t = Tracked(n)
  async let v = pause(look(t))
  return await v + look(t)
}

func run(_ name: String, _ f: () async -> Int) async {
  events = []
  let r = await f()
  print("\(name): \(r) \(events.sorted())")
}

@main struct Main {
  static func main() async {
    // OUTPUT: acrossAwait: 403 ["deinit 3"]
    await run("acrossAwait") { await acrossAwait(3) }
    // OUTPUT: awaitInLoop: 39 ["deinit 0", "deinit 1", "deinit 2"]
    await run("awaitInLoop") { await awaitInLoop(3) }
    // OUTPUT: intoTask: 10 ["deinit 5"]
    await run("intoTask") { await intoTask(5) }
    // OUTPUT: asyncLet: 13 ["deinit 6"]
    await run("asyncLet") { await asyncLet(6) }
    // OUTPUT: done
    print("done")
  }
}
