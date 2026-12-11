// RUN: %target-run-simple-swift
// REQUIRES: executable_test

// UNSUPPORTED: use_os_stdlib
// UNSUPPORTED: back_deployment_runtime
// UNSUPPORTED: single_threaded_concurrency

// Ensure concurrent protocol conformance checks on a generic root class while
// its metadata is still completing do not dereference a null superclass.

import StdlibUnittest
import SwiftPrivateThreadExtras

protocol Decoder {}
protocol OtherProtocol {}

enum Part<Head, Body> {
  case head(Head)
  case body(Body)
  case end(Head?)
}

final class Dec<In, Out>: Decoder {
  var queue: [Int] = []
  init() {}
}

final class Handler<D: Decoder> {
  let d: D
  init(_ d: D) { self.d = d }
}

final class OtherHandler<D: OtherProtocol> {
  let d: D
  init(_ d: D) { self.d = d }
}

struct A<T> {}
struct B<T> {}
struct End {}

func mangledArg(_ n: Int) -> String {
  var result = "4main3EndV"
  for bit in 0..<9 {
    let wrapper = ((n >> bit) & 1) == 0 ? "1A" : "1B"
    result = "4main\(wrapper)Vy\(result)G"
  }
  return result
}

let ConcurrentRootClassConformanceTests = TestSuite(
  "ConcurrentRootClassConformance"
)

ConcurrentRootClassConformanceTests.test("concurrent root class conformance") {
  let threadCount = 4
  let barrier = _stdlib_Barrier(threadCount: threadCount)
  let conformingNames = (0..<256).map { n -> String in
    let arg = mangledArg(n)
    return "4main7HandlerCy4main3DecCy4main4PartOy\(arg)SSG4main4PartOySS\(arg)GGG"
  }
  let nonConformingNames = (256..<512).map { n -> String in
    let arg = mangledArg(n)
    return "4main12OtherHandlerCy4main3DecCy4main4PartOy\(arg)SSG4main4PartOySS\(arg)GGG"
  }

  func worker() {
    for name in conformingNames {
      barrier.wait()
      expectNotNil(_typeByName(name))
    }
    for name in nonConformingNames {
      barrier.wait()
      expectNil(_typeByName(name))
    }
  }

  var tids: [ThreadHandle] = []
  for _ in 0..<threadCount {
    let (ret, tid) = _stdlib_thread_create_block(worker, ())
    expectEqual(0, ret)
    tids.append(tid!)
  }
  for tid in tids {
    _ = _stdlib_thread_join(tid, Void.self)
  }
}

runAllTests()
