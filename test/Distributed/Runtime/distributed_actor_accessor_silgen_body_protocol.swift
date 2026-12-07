// RUN: %empty-directory(%t)
// RUN: %target-swift-frontend-emit-module -emit-module-path %t/FakeDistributedActorSystems.swiftmodule -module-name FakeDistributedActorSystems -target %target-swift-5.7-abi-triple %S/../Inputs/FakeDistributedActorSystems.swift
// RUN: %target-build-swift -module-name main -Xfrontend -enable-distributed-silgen-accessors -target %target-swift-5.7-abi-triple -parse-as-library -I %t %s %S/../Inputs/FakeDistributedActorSystems.swift -o %t/a.out
// RUN: %target-codesign %t/a.out
// RUN: %target-run %t/a.out | %FileCheck %s

// Same, but optimized
// RUN: %target-build-swift -O -module-name main -Xfrontend -enable-distributed-silgen-accessors -target %target-swift-5.7-abi-triple -parse-as-library -I %t %s %S/../Inputs/FakeDistributedActorSystems.swift -o %t/a-opt.out
// RUN: %target-codesign %t/a-opt.out
// RUN: %target-run %t/a-opt.out | %FileCheck %s

// REQUIRES: executable_test
// REQUIRES: concurrency
// REQUIRES: distributed

// UNSUPPORTED: use_os_stdlib
// UNSUPPORTED: back_deployment_runtime

// Remote calls of distributed targets declared in protocols, executed through
// the accessor bodies emitted by SILGen.

import Distributed
import FakeDistributedActorSystems

typealias DefaultDistributedActorSystem = FakeRoundtripActorSystem

protocol Watcher: DistributedActor where ActorSystem == FakeRoundtripActorSystem {
  var label: String { get }
}

extension Watcher {
  distributed func test<X: Codable & Sendable>(_ i: Int, _ x: X) -> X {
    print("test(\(i), \(x)) on \(label)")
    return x
  }

  distributed var name: String { "watcher \(label)" }
}

distributed actor W: Watcher {
  nonisolated var label: String { "W" }
}

@main struct Main {
  static func main() async throws {
    let system = FakeRoundtripActorSystem()
    let local = W(actorSystem: system)
    let remote = try W.resolve(id: local.id, using: system)

    // CHECK: > execute distributed target: test(_:_:), identifier: $s4main7WatcherPAAE4testyqd__Si_qd__tYaKSeRd__SERd__lFTE
    // CHECK: > decode generic subs: [main.W, Swift.String]
    // CHECK: > decode argument: 1
    // CHECK: > decode argument: two
    // CHECK: test(1, two) on W
    // CHECK: << remoteCall return: two
    print(try await remote.test(1, "two"))
    // CHECK: two

    // CHECK: << remoteCall return: watcher W
    print(try await remote.name)
    // CHECK: watcher W

    // CHECK: DONE
    print("DONE")
  }
}
