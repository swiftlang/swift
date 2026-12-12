// RUN: %empty-directory(%t)
// RUN: %target-swift-frontend -target %target-cpu-apple-macos14 -enable-experimental-feature Embedded -enable-experimental-feature NonisolatedDistributedFunctions -parse-as-library -plugin-path %swift-plugin-dir %s %S/Inputs/PortableRoundtripActorSystem.swift -c -o %t/a.o
// RUN: %target-embedded-link %t/a.o %target-embedded-posix-shim -o %t/a.out -L%swift_obj_root/lib/swift/embedded/%module-target-triple %target-clang-resource-dir-opt -lswift_Concurrency -lswiftDistributed %target-swift-default-executor-opt %target-embedded-concurrency-threading-shim -dead_strip
// RUN: %target-run %t/a.out | %FileCheck %s
// RUN: %target-swift-frontend -emit-silgen -module-name main -target %target-cpu-apple-macos14 -enable-experimental-feature Embedded -enable-experimental-feature NonisolatedDistributedFunctions -parse-as-library -plugin-path %swift-plugin-dir %s %S/Inputs/PortableRoundtripActorSystem.swift | %FileCheck %s --check-prefix=SIL

// REQUIRES: executable_test
// REQUIRES: optimized_stdlib
// REQUIRES: OS=macosx || OS=wasip1
// REQUIRES: swift_feature_Embedded
// REQUIRES: swift_feature_NonisolatedDistributedFunctions

// `nonisolated(nonsending)` and `@concurrent` distributed funcs in Embedded
// Swift: calls from outside still go through the distributed thunk, and
// remote calls are delivered through `executeDistributedTarget`.

import _Concurrency
import Distributed

// The synthesized `_executeDistributedTarget` that receives calls in Embedded
// Swift is itself `nonisolated(nonsending)`, and passes its isolation on to a
// `nonisolated(nonsending)` target's thunk.
//
// SIL-LABEL: sil hidden [ossa] @$e4main9StatelessC25_executeDistributedTarget{{.*}} : $@convention(method) @caller_isolated @async (@sil_isolated @sil_implicit_leading_param @guaranteed Builtin.ImplicitActor,
// SIL:       bb0([[ISOLATION:%[0-9]+]] : @guaranteed $Builtin.ImplicitActor,
// SIL:       [[ECHO:%[0-9]+]] = function_ref @$e4main9StatelessC4echo4nameS2S_tYaKFTE : $@convention(method) @caller_isolated @async
// SIL-NEXT:  try_apply [[ECHO]]([[ISOLATION]], {{.*}})
// SIL:       function_ref @$e4main9StatelessC14concurrentEcho4nameS2S_tYaKFTE : $@convention(method) @async (@sil_sending @guaranteed String, @guaranteed Stateless)
// SIL:       } // end sil function '$e4main9StatelessC25_executeDistributedTarget{{.*}}'
distributed actor Stateless {
  nonisolated(nonsending) distributed func echo(name: String) async -> String {
    "echo: \(name)"
  }

  @concurrent distributed func concurrentEcho(name: String) async -> String {
    "concurrent echo: \(name)"
  }
}

@Resolvable
protocol StatelessService: DistributedActor where ActorSystem == PortableRoundtripActorSystem {
  nonisolated(nonsending) distributed func serviceEcho(name: String) async -> String
}

distributed actor StatelessServiceImpl: StatelessService {
  nonisolated(nonsending) distributed func serviceEcho(name: String) async -> String {
    "service echo: \(name)"
  }
}

func test_remote() async {
  print("[swift] test_remote")
  let system = PortableRoundtripActorSystem()
  let local = Stateless(actorSystem: system)
  do {
    let remote = try Stateless.resolve(id: local.id, using: system)
    print("[swift] result: \(try await remote.echo(name: "World"))")
    print("[swift] result: \(try await remote.concurrentEcho(name: "World"))")
  } catch {
    print("[swift] threw")
  }
}
// CHECK-LABEL: [swift] test_remote
// CHECK:      [swift] remoteCall reached
// CHECK-NEXT: [swift] result: echo: World
// CHECK-NEXT: [swift] remoteCall reached
// CHECK-NEXT: [swift] result: concurrent echo: World

func test_local() async {
  print("[swift] test_local")
  let system = PortableRoundtripActorSystem()
  let local = Stateless(actorSystem: system)
  do {
    // The thunk's local branch calls the function directly.
    print("[swift] result: \(try await local.echo(name: "local"))")
    print("[swift] result: \(try await local.concurrentEcho(name: "local"))")
  } catch {
    print("[swift] threw")
  }
}
// CHECK-LABEL: [swift] test_local
// CHECK-NOT:  remoteCall reached
// CHECK:      [swift] result: echo: local
// CHECK-NEXT: [swift] result: concurrent echo: local

func test_requirement() async {
  print("[swift] test_requirement")
  let system = PortableRoundtripActorSystem()
  let impl = StatelessServiceImpl(actorSystem: system)
  do {
    let stub = try $StatelessService.resolve(id: impl.id, using: system)
    print("[swift] result: \(try await stub.serviceEcho(name: "stub"))")
  } catch {
    print("[swift] threw")
  }
}
// CHECK-LABEL: [swift] test_requirement
// CHECK:      [swift] remoteCall reached
// CHECK-NEXT: [swift] result: service echo: stub

@main struct Main {
  static func main() async {
    await test_remote()
    await test_local()
    await test_requirement()
  }
}
