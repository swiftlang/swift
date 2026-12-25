// RUN: %empty-directory(%t)
// RUN: %target-swift-frontend -target %target-cpu-apple-macos14 -wmo -enable-experimental-feature Embedded -enable-experimental-feature OnewayCalls -parse-as-library %s %S/Inputs/EmbeddedFakeActorSystem.swift -c -o %t/a.o
// RUN: %target-embedded-link %t/a.o %target-embedded-posix-shim -o %t/a.out -L%swift_obj_root/lib/swift/embedded/%module-target-triple %target-clang-resource-dir-opt -lswift_Concurrency -lswiftDistributed %target-swift-default-executor-opt %target-embedded-concurrency-threading-shim -dead_strip
// RUN: %target-run %t/a.out | %FileCheck %s

// REQUIRES: executable_test
// REQUIRES: OS=macosx
// REQUIRES: swift_feature_Embedded
// REQUIRES: swift_feature_OnewayCalls
// REQUIRES: swift_embedded_concurrency_platform

import _Concurrency
import Distributed

typealias DefaultDistributedActorSystem = EmbeddedFakeRoundtripActorSystem

distributed actor Worker {
  var total: Int = 0

  @oneway distributed func add(_ n: Int) {
    total += n
  }

  distributed func readTotal() -> Int {
    total
  }
}

@main struct Main {
  static func main() async throws {
    let system = EmbeddedFakeRoundtripActorSystem()
    let local = Worker(actorSystem: system)

    // Local 'try nowait'
    try nowait local.add(10)
    try nowait local.add(20)
    let localSum = try await local.readTotal()
    print("localSum=\(localSum)")
    // CHECK: localSum=30

    // Remote 'try nowait' -> remoteCallOneway with onewayTarget: true
    let remote = try Worker.resolve(id: local.id, using: system)
    // CHECK: [swift] remoteCallOneway reached, onewayTarget: true
    try nowait remote.add(5)
    // CHECK: [swift] executeDistributedTarget: target: true
    try await remote.add(7)

    let remoteSum = try await remote.readTotal()
    print("remoteSum=\(remoteSum)")
    // CHECK: remoteSum=42
  }
}
