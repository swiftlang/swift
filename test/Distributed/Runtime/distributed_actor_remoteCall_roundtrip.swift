// RUN: %empty-directory(%t)
// RUN: %target-swift-frontend-emit-module -emit-module-path %t/FakeDistributedActorSystems.swiftmodule -module-name FakeDistributedActorSystems -target %target-swift-5.7-abi-triple %S/../Inputs/FakeDistributedActorSystems.swift
// RUN: %target-build-swift -module-name main -target %target-swift-5.7-abi-triple -j2 -parse-as-library -I %t %s %S/../Inputs/FakeDistributedActorSystems.swift -o %t/a.out
// RUN: %target-codesign %t/a.out
// RUN: %target-run %t/a.out | %FileCheck %s --enable-var-scope
// RUN: %target-build-swift -Xfrontend -enable-sil-opaque-values -module-name main -target %target-swift-5.7-abi-triple -j2 -parse-as-library -I %t %s %S/../Inputs/FakeDistributedActorSystems.swift -o %t/a-opaque-values.out
// RUN: %target-codesign %t/a-opaque-values.out
// RUN: %target-run %t/a-opaque-values.out | %FileCheck %s --enable-var-scope

// REQUIRES: executable_test
// REQUIRES: concurrency
// REQUIRES: distributed

// rdar://76038845
// UNSUPPORTED: use_os_stdlib
// UNSUPPORTED: back_deployment_runtime

// FIXME(distributed): Distributed actors currently have some issues on windows, isRemote always returns false. rdar://82593574
// UNSUPPORTED: OS=windows-msvc

import Dispatch
import Distributed
import FakeDistributedActorSystems

typealias DefaultDistributedActorSystem = FakeRoundtripActorSystem

distributed actor Greeter: CustomStringConvertible {
  distributed func echo(name: String) -> String {
    return "Echo: \(name) (impl on: \(self.id))"
  }

  distributed func error() throws -> String {
    throw SomeError()
  }

  nonisolated var description: String {
    "\(Self.self)(\(id))"
  }
}

struct SomeError: Error {}

// A serial executor on a dispatch queue that counts the jobs enqueued on it, so
// the test can tell whether anything ran on, or was enqueued on, the actor.
@available(SwiftStdlib 5.9, *)
final class CountingQueueExecutor: SerialExecutor, @unchecked Sendable {
  static let shared = CountingQueueExecutor()
  static let key = DispatchSpecificKey<Bool>()

  let queue = DispatchQueue(label: "CountingQueueExecutor")
  private var _enqueuedJobs = 0 // only accessed on `queue`

  init() {
    queue.setSpecific(key: Self.key, value: true)
  }

  var enqueuedJobs: Int { queue.sync { _enqueuedJobs } }

  func enqueue(_ job: consuming ExecutorJob) {
    let job = UnownedJob(job)
    queue.async {
      self._enqueuedJobs += 1
      job.runSynchronously(on: self.asUnownedSerialExecutor())
    }
  }

  func asUnownedSerialExecutor() -> UnownedSerialExecutor {
    UnownedSerialExecutor(ordinary: self)
  }
}

@available(SwiftStdlib 5.9, *)
distributed actor ConcurrentGreeter {
  nonisolated var unownedExecutor: UnownedSerialExecutor {
    CountingQueueExecutor.shared.asUnownedSerialExecutor()
  }

  // Not isolated to the actor: when invoked through 'executeDistributedTarget'
  // it runs on the generic executor, not on the actor's queue.
  @concurrent distributed func concurrentEcho(name: String) async -> String {
    let isolation = #isolation // not inside precondition's autoclosure
    precondition(isolation == nil, "expected no isolation")
    precondition(DispatchQueue.getSpecific(key: CountingQueueExecutor.key) == nil,
                 "ran on the actor's executor")
    return "Concurrent echo: \(name) (impl on: \(self.id))"
  }
}

// ==== Test -------------------------------------------------------------------

func test() async throws {
  let system = DefaultDistributedActorSystem()

  let local = Greeter(actorSystem: system)
  let ref = try Greeter.resolve(id: local.id, using: system)

  let reply = try await ref.echo(name: "Caplin")
  // CHECK: > encode argument name:name, value: Caplin
  // CHECK-NOT: > encode error type
  // CHECK: > encode return type: Swift.String
  // CHECK: > done recording
  // CHECK: >> remoteCall
  // CHECK: > decode return type: Swift.String
  // CHECK: > decode argument: Caplin
  // CHECK: << onReturn: Echo: Caplin (impl on: ActorAddress(address: "<unique-id>"))

  print("got: \(reply)")
  // CHECK: got: Echo: Caplin (impl on: ActorAddress(address: "<unique-id>"))

  // A '@concurrent distributed func' is not isolated to the actor, but a call
  // on a remote reference must still be a remote call.
  guard #available(SwiftStdlib 5.9, *) else { return }
  let concurrentLocal = ConcurrentGreeter(actorSystem: system)
  let concurrentRef = try ConcurrentGreeter.resolve(id: concurrentLocal.id, using: system)
  let enqueuedBefore = CountingQueueExecutor.shared.enqueuedJobs
  let concurrentReply = try await concurrentRef.concurrentEcho(name: "Caplin")
  // CHECK: > encode argument name:name, value: Caplin
  // CHECK: > encode return type: Swift.String
  // CHECK: > done recording
  // CHECK: >> remoteCall
  // CHECK: > decode argument: Caplin
  // CHECK: << onReturn: Concurrent echo: Caplin (impl on: ActorAddress(address: "<unique-id>"))

  print("got: \(concurrentReply)")
  // CHECK: got: Concurrent echo: Caplin (impl on: ActorAddress(address: "<unique-id>"))

  // Delivering the call must not have enqueued anything on the actor.
  print("enqueued on the actor: \(CountingQueueExecutor.shared.enqueuedJobs - enqueuedBefore)")
  // CHECK: enqueued on the actor: 0
}

@main struct Main {
  static func main() async {
    try! await test()
  }
}
