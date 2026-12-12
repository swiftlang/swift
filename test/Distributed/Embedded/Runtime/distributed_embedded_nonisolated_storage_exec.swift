// RUN: %empty-directory(%t)
// RUN: %target-swift-frontend -target %target-cpu-apple-macos14 -enable-experimental-feature Embedded -enable-experimental-feature NonisolatedDistributedFunctions -parse-as-library -plugin-path %swift-plugin-dir %s %S/Inputs/ResolvableWorker.swift %S/Inputs/PortableRoundtripActorSystem.swift -c -o %t/a.o
// RUN: %target-embedded-link %t/a.o %target-embedded-posix-shim -o %t/a.out -L%swift_obj_root/lib/swift/embedded/%module-target-triple %target-clang-resource-dir-opt -lswift_Concurrency -lswiftDistributed -lswiftSynchronization %target-swift-default-executor-opt %target-embedded-concurrency-threading-shim -dead_strip
// RUN: %target-run %t/a.out | %FileCheck %s

// REQUIRES: executable_test
// REQUIRES: optimized_stdlib
// REQUIRES: OS=macosx
// REQUIRES: swift_feature_Embedded
// REQUIRES: swift_feature_NonisolatedDistributedFunctions

// Local-only nonisolated stored properties in Embedded Swift: read on the
// local instance by nonisolated distributed funcs, both for local calls and
// for calls delivered through the actor system

import _Concurrency
import Distributed
import Synchronization

distributed actor Counter {
  nonisolated let name: String
  nonisolated let hits = Atomic<Int>(0)

  init(name: String, actorSystem: ActorSystem) {
    self.actorSystem = actorSystem
    self.name = name
  }

  // The portable system only serializes String values
  distributed func count() -> String { "\(hits.load(ordering: .relaxed))" }

  nonisolated(nonsending) distributed func record() async -> String {
    let hits = hits.add(1, ordering: .relaxed).newValue
    return "\(name): \(hits)"
  }

  @concurrent distributed func concurrentRecord() async -> String {
    let hits = hits.add(1, ordering: .relaxed).newValue
    return "\(name): \(hits)"
  }
}

func test_local() async {
  print("[swift] test_local")
  let system = PortableRoundtripActorSystem()
  let counter = Counter(name: "local", actorSystem: system)
  do {
    print("[swift] \(try await counter.record())")
    print("[swift] \(try await counter.concurrentRecord())")
    print("[swift] count: \(try await counter.count())")
  } catch {
    print("[swift] threw")
  }
}
// CHECK-LABEL: [swift] test_local
// CHECK-NEXT: [swift] local: 1
// CHECK-NEXT: [swift] local: 2
// CHECK-NEXT: [swift] count: 2

func test_roundtrip() async {
  print("[swift] test_roundtrip")
  let system = PortableRoundtripActorSystem()
  let local = Counter(name: "roundtrip", actorSystem: system)
  do {
    let ref = try Counter.resolve(id: local.id, using: system)
    print("[swift] \(try await ref.record())")
    print("[swift] \(try await ref.concurrentRecord())")
  } catch {
    print("[swift] threw")
  }
}
// CHECK-LABEL: [swift] test_roundtrip
// CHECK: [swift] roundtrip: 1
// CHECK: [swift] roundtrip: 2

@main struct Main {
  static func main() async {
    await test_local()
    await test_roundtrip()
  }
}
