// RUN: %empty-directory(%t)
// RUN: %target-build-swift -module-name main -j2 -parse-as-library -I %t %s -plugin-path %swift-plugin-dir -o %t/a.out
// RUN: %target-codesign %t/a.out
// RUN: %target-run %t/a.out | %FileCheck %s --color
// RUN: %target-build-swift -Xfrontend -enable-sil-opaque-values -module-name main -j2 -parse-as-library -I %t %s -plugin-path %swift-plugin-dir -o %t/a-opaque-values.out
// RUN: %target-codesign %t/a-opaque-values.out
// RUN: %target-run %t/a-opaque-values.out | %FileCheck %s --color

// Run again with library evolution:
// RUN: %target-build-swift -module-name main -j2 -parse-as-library -enable-library-evolution -I %t %s -plugin-path %swift-plugin-dir -o %t/evo.out
// RUN: %target-codesign %t/evo.out
// RUN: %target-run %t/evo.out | %FileCheck %s --color
// RUN: %target-build-swift -Xfrontend -enable-sil-opaque-values -module-name main -j2 -parse-as-library -enable-library-evolution -I %t %s -plugin-path %swift-plugin-dir -o %t/evo-opaque-values.out
// RUN: %target-codesign %t/evo-opaque-values.out
// RUN: %target-run %t/evo-opaque-values.out | %FileCheck %s --color

// REQUIRES: executable_test
// REQUIRES: concurrency
// REQUIRES: distributed

// rdar://76038845
// UNSUPPORTED: use_os_stdlib
// UNSUPPORTED: back_deployment_runtime

import Distributed

@available(SwiftStdlib 6.0, *)
distributed actor Worker<ActorSystem> where ActorSystem: DistributedActorSystem<any Codable> {
  distributed func distributedMethod() -> String {
    "implemented method"
  }

  distributed var distributedVariable: String {
    "implemented variable"
  }

  distributed func genericMethod<E: Codable>(_ value: E) async -> E {
    return value
  }
}

// The actor system of a generic distributed actor can also be a dependent
// member type of a generic parameter, rather than a generic parameter itself.
@available(SwiftStdlib 6.0, *)
protocol Service: DistributedActor
    where ActorSystem: DistributedActorSystem<any Codable> {
  distributed func fetch(id: Int) async throws -> String
}

@available(SwiftStdlib 6.0, *)
distributed actor RealService: Service {
  typealias ActorSystem = LocalTestingDistributedActorSystem

  distributed func fetch(id: Int) -> String {
    "fetched \(id)"
  }
}

@available(SwiftStdlib 6.0, *)
distributed actor Wrapper<Base: Service>: Service {
  typealias ActorSystem = Base.ActorSystem

  let base: Base

  init(_ base: Base) {
    self.base = base
    self.actorSystem = base.actorSystem
  }

  distributed func fetch(id: Int) async throws -> String {
    try await "wrapped " + base.fetch(id: id)
  }

  distributed var name: String {
    "wrapper"
  }
}

@available(SwiftStdlib 6.0, *)
func fetchThroughGenericWitness<S: Service>(_ service: S) async throws -> String {
  try await service.fetch(id: 2)
}

// ==== Execute ----------------------------------------------------------------
@available(SwiftStdlib 6.0, *)
@main struct Main {
  static func main() async throws {
    let system = LocalTestingDistributedActorSystem()

    let actor = Worker(actorSystem: system)

    let m = try await actor.distributedMethod()
    print("m = \(m)") // CHECK: m = implemented method

    let v = try await actor.distributedVariable
    print("v = \(v)") // CHECK: v = implemented variable

    let e = try await actor.genericMethod("echo")
    print("e = \(e)") // CHECK: e = echo

    let wrapper = Wrapper(RealService(actorSystem: system))

    let f = try await wrapper.fetch(id: 1)
    print("f = \(f)") // CHECK: f = wrapped fetched 1

    let g = try await fetchThroughGenericWitness(wrapper)
    print("g = \(g)") // CHECK: g = wrapped fetched 2

    let n = try await wrapper.name
    print("n = \(n)") // CHECK: n = wrapper
  }
}
