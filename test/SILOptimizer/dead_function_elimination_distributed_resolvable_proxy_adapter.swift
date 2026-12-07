// RUN: %empty-directory(%t)
// RUN: %target-swift-frontend-emit-module -emit-module-path %t/FakeDistributedActorSystems.swiftmodule -module-name FakeDistributedActorSystems -target %target-swift-6.0-abi-triple %S/../Distributed/Inputs/FakeDistributedActorSystems.swift -plugin-path %swift-plugin-dir
// RUN: %target-swift-frontend %s -O -emit-sil -target %target-swift-6.0-abi-triple -plugin-path %swift-plugin-dir -I %t | %FileCheck %s

// REQUIRES: concurrency
// REQUIRES: distributed
// REQUIRES: swift_swift_parser, asserts

// Verify that dead function elimination does NOT remove the synthesized
// `$distributedProxyAdapter$<base>` thunk that the distributed accessor body
// dispatches through when a `distributed func` / `distributed var` has a
// `@Resolvable any P` / `some P` parameter or result. The accessor bodies are
// emitted in SILGen and call the adapters, so the adapters stay alive; with
// -O, function signature optimization may specialize them (dropping the
// unused proxy parameter), but a specialized adapter must still exist.

import Distributed
import FakeDistributedActorSystems

@Resolvable
protocol Greeter: DistributedActor, Codable
where ActorSystem == FakeRoundtripActorSystem {
  distributed func sendAnyGreeter(_ g: any Greeter) async throws -> String
  distributed func sendSomeGreeter(_ g: some Greeter) async throws -> String
  distributed func echoActor(_ g: any Greeter) async throws -> any Greeter
  distributed var currentSelf: any Greeter { get }
}

distributed actor GreeterImpl: Greeter {
  distributed func sendAnyGreeter(_ g: any Greeter) async throws -> String { "" }
  distributed func sendSomeGreeter(_ g: some Greeter) async throws -> String { "" }
  distributed func echoActor(_ g: any Greeter) async throws -> any Greeter { g }
  distributed var currentSelf: any Greeter {
    try! $Greeter.resolve(id: id, using: actorSystem)
  }
}

// ==== -----------------------------------------------------------------------

// CHECK-LABEL: // Greeter<>.$distributedProxyAdapter$currentSelf()
// CHECK: sil hidden [distributed_proxy_adapter_thunk]
// CHECK-SAME: <Self where Self : _DistributedActorStub, Self : Greeter> (@guaranteed Self) -> (@owned $Greeter, @error any Error)

// CHECK-LABEL: // GreeterImpl.$distributedProxyAdapter$sendAnyGreeter(_:)
// CHECK: sil hidden [distributed_proxy_adapter_thunk]
// CHECK-SAME: $@convention(method) @async (@sil_sending @guaranteed $Greeter, @guaranteed GreeterImpl) -> (@owned String, @error any Error)

// CHECK-LABEL: // GreeterImpl.$distributedProxyAdapter$echoActor(_:)
// CHECK: sil hidden [distributed_proxy_adapter_thunk]
// CHECK-SAME: $@convention(method) @async (@sil_sending @guaranteed $Greeter, @guaranteed GreeterImpl) -> (@owned $Greeter, @error any Error)

// CHECK-LABEL: // GreeterImpl.$distributedProxyAdapter$currentSelf()
// CHECK: sil hidden [distributed_proxy_adapter_thunk]
// CHECK-SAME: $@convention(method) @async (@guaranteed GreeterImpl) -> (@owned $Greeter, @error any Error)

// CHECK-LABEL: // specialized Greeter<>.$distributedProxyAdapter$sendAnyGreeter(_:)
// CHECK: sil shared [distributed_proxy_adapter_thunk]
// CHECK-SAME: <Self where Self : _DistributedActorStub, Self : Greeter> (@guaranteed Self) -> (@owned String, @error any Error)

// CHECK-LABEL: // specialized Greeter<>.$distributedProxyAdapter$sendSomeGreeter<A>(_:)
// CHECK: sil shared [distributed_proxy_adapter_thunk]
// CHECK-SAME: <Self where Self : _DistributedActorStub, Self : Greeter><τ_1_0 where τ_1_0 : Greeter> (@guaranteed Self) -> (@owned String, @error any Error)

// CHECK-LABEL: // specialized Greeter<>.$distributedProxyAdapter$echoActor(_:)
// CHECK: sil shared [distributed_proxy_adapter_thunk]
// CHECK-SAME: <Self where Self : _DistributedActorStub, Self : Greeter> (@guaranteed Self) -> (@owned $Greeter, @error any Error)

// CHECK-LABEL: // specialized GreeterImpl.$distributedProxyAdapter$sendSomeGreeter<A>(_:)
// CHECK: sil shared [distributed_proxy_adapter_thunk]
// CHECK-SAME: $@convention(method) @async (@guaranteed GreeterImpl) -> (@owned String, @error any Error)
