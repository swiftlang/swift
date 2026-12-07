// RUN: %empty-directory(%t)
// RUN: %target-swift-frontend-emit-module -emit-module-path %t/FakeDistributedActorSystems.swiftmodule -module-name FakeDistributedActorSystems -target %target-swift-5.7-abi-triple %S/../Inputs/FakeDistributedActorSystems.swift
// RUN: %target-build-swift -module-name main -Xfrontend -enable-experimental-distributed -target %target-swift-5.7-abi-triple -parse-as-library -I %t %s %S/../Inputs/FakeDistributedActorSystems.swift -o %t/a.out
// RUN: %target-codesign %t/a.out
// RUN: %target-run %t/a.out | %FileCheck %s

// Same, with the accessor bodies emitted by SILGen
// RUN: %target-build-swift -module-name main -Xfrontend -enable-experimental-distributed -Xfrontend -enable-distributed-silgen-accessors -target %target-swift-5.7-abi-triple -parse-as-library -I %t %s %S/../Inputs/FakeDistributedActorSystems.swift -o %t/a-silgen.out
// RUN: %target-codesign %t/a-silgen.out
// RUN: %target-run %t/a-silgen.out | %FileCheck %s

// Same, optimized
// RUN: %target-build-swift -O -module-name main -Xfrontend -enable-experimental-distributed -Xfrontend -enable-distributed-silgen-accessors -target %target-swift-5.7-abi-triple -parse-as-library -I %t %s %S/../Inputs/FakeDistributedActorSystems.swift -o %t/a-silgen-opt.out
// RUN: %target-codesign %t/a-silgen-opt.out
// RUN: %target-run %t/a-silgen-opt.out | %FileCheck %s

// REQUIRES: executable_test
// REQUIRES: concurrency
// REQUIRES: distributed

// UNSUPPORTED: use_os_stdlib
// UNSUPPORTED: back_deployment_runtime

// Distributed targets whose generic signature has generic parameters which
// are not key arguments (made concrete or equated to another type by a
// same-type requirement). The runtime binds the generic parameters of the
// target from the decoded substitutions in key argument order, so the caller
// must only record substitutions for the key generic parameters.

import Distributed
import FakeDistributedActorSystems

typealias DefaultDistributedActorSystem = FakeRoundtripActorSystem

distributed actor Box<G: Codable & Sendable> {
  // `U` is equated to the actor's `G` and is not a key argument
  distributed func same<U: Codable & Sendable>(_ u: U, _ g: G) -> String where U == G {
    "U=\(U.self) G=\(G.self) u=\(u) g=\(g)"
  }
}

extension Box where G == Int {
  // `G` is concrete, only `U` is a key argument
  distributed func concrete<U: Codable & Sendable>(_ u: U, _ g: G) -> String {
    "U=\(U.self) G=\(G.self) u=\(u) g=\(g)"
  }
}

extension Box where G == Int {
  // `G` is concrete and the method is not generic itself
  distributed func plain(_ g: G) -> String {
    "G=\(G.self) g=\(g)"
  }
}

extension Box where G == [String] {
  // `G` is concrete, `U` and `V` are key arguments
  distributed func concreteTwo<U: Codable & Sendable, V: Codable & Sendable>(
      _ u: U, _ v: V, _ g: G) -> String {
    "U=\(U.self) V=\(V.self) G=\(G.self) u=\(u) v=\(v) g=\(g)"
  }
}

distributed actor Pairs<K: Codable & Sendable, V: Codable & Sendable> {}

extension Pairs where K == Int {
  // `K` is concrete, `V` and `U` are key arguments
  distributed func put<U: Codable & Sendable>(_ k: K, _ v: V, _ u: U) -> String {
    "K=\(K.self) V=\(V.self) U=\(U.self) k=\(k) v=\(v) u=\(u)"
  }
}

// A generic actor system constrained to a concrete system in an extension
distributed actor Worker<ActorSystem>
    where ActorSystem: DistributedActorSystem,
          ActorSystem.SerializationRequirement == any Codable {}

extension Worker where ActorSystem == FakeRoundtripActorSystem {
  distributed func work(_ x: Int) -> String {
    "ActorSystem=\(ActorSystem.self) x=\(x)"
  }
}

func attempt(_ name: String, _ body: () async throws -> String) async {
  do {
    print("\(name): \(try await body())")
  } catch {
    print("\(name): threw \(error)")
  }
}

@main struct Main {
  static func main() async throws {
    let system = FakeRoundtripActorSystem()

    let localStringBox = Box<String>(actorSystem: system)
    let stringBox = try Box<String>.resolve(id: localStringBox.id, using: system)
    await attempt("same") { try await stringBox.same("a", "b") }
    // CHECK: same: U=String G=String u=a g=b

    let localIntBox = Box<Int>(actorSystem: system)
    let intBox = try Box<Int>.resolve(id: localIntBox.id, using: system)
    await attempt("concrete") { try await intBox.concrete("hello", 42) }
    // CHECK: concrete: U=String G=Int u=hello g=42

    await attempt("plain") { try await intBox.plain(7) }
    // CHECK: plain: G=Int g=7

    let localArrayBox = Box<[String]>(actorSystem: system)
    let arrayBox = try Box<[String]>.resolve(id: localArrayBox.id, using: system)
    await attempt("concreteTwo") { try await arrayBox.concreteTwo(1.5, true, ["x"]) }
    // CHECK: concreteTwo: U=Double V=Bool G=Array<String> u=1.5 v=true g=["x"]

    let localPairs = Pairs<Int, String>(actorSystem: system)
    let pairs = try Pairs<Int, String>.resolve(id: localPairs.id, using: system)
    await attempt("put") { try await pairs.put(7, "seven", 7.5) }
    // CHECK: put: K=Int V=String U=Double k=7 v=seven u=7.5

    let localWorker = Worker<FakeRoundtripActorSystem>(actorSystem: system)
    let worker = try Worker<FakeRoundtripActorSystem>.resolve(id: localWorker.id, using: system)
    await attempt("work") { try await worker.work(3) }
    // CHECK: work: ActorSystem=FakeRoundtripActorSystem x=3

    print("done")
    // CHECK: done
  }
}
