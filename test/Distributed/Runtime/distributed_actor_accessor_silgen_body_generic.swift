// RUN: %empty-directory(%t)
// RUN: %target-swift-frontend-emit-module -emit-module-path %t/FakeCodableForDistributedTests.swiftmodule -module-name FakeCodableForDistributedTests -target %target-swift-5.7-abi-triple %S/../Inputs/FakeCodableForDistributedTests.swift
// RUN: %target-swift-frontend-emit-module -emit-module-path %t/FakeDistributedActorSystems.swiftmodule -module-name FakeDistributedActorSystems -target %target-swift-5.7-abi-triple %S/../Inputs/FakeDistributedActorSystems.swift
// RUN: %target-build-swift -module-name main -Xfrontend -enable-experimental-distributed -Xfrontend -enable-distributed-silgen-accessors -target %target-swift-5.7-abi-triple -parse-as-library -I %t %s %S/../Inputs/FakeCodableForDistributedTests.swift %S/../Inputs/FakeDistributedActorSystems.swift -o %t/a.out
// RUN: %target-codesign %t/a.out
// RUN: %target-run %t/a.out | %FileCheck %s

// Same, but optimized
// RUN: %target-build-swift -O -module-name main -Xfrontend -enable-experimental-distributed -Xfrontend -enable-distributed-silgen-accessors -target %target-swift-5.7-abi-triple -parse-as-library -I %t %s %S/../Inputs/FakeCodableForDistributedTests.swift %S/../Inputs/FakeDistributedActorSystems.swift -o %t/a-opt.out
// RUN: %target-codesign %t/a-opt.out
// RUN: %target-run %t/a-opt.out | %FileCheck %s

// Same, with the accessors emitted by IRGen
// RUN: %target-build-swift -module-name main -Xfrontend -enable-experimental-distributed -target %target-swift-5.7-abi-triple -parse-as-library -I %t %s %S/../Inputs/FakeCodableForDistributedTests.swift %S/../Inputs/FakeDistributedActorSystems.swift -o %t/a-irgen.out
// RUN: %target-codesign %t/a-irgen.out
// RUN: %target-run %t/a-irgen.out | %FileCheck %s

// REQUIRES: executable_test
// REQUIRES: concurrency
// REQUIRES: distributed

// UNSUPPORTED: use_os_stdlib
// UNSUPPORTED: back_deployment_runtime

// Generic distributed accessors whose body is emitted by SILGen
// (-enable-distributed-silgen-accessors): the accessor entry point binds the
// generic parameters of the body from the runtime's substitution and witness
// table buffers, the decoder of a generic actor system is called through its
// witness table.

import Distributed
import FakeDistributedActorSystems
import FakeCodableForDistributedTests

typealias DefaultDistributedActorSystem = FakeRoundtripActorSystem

final class Tracked: Codable, @unchecked Sendable, CustomStringConvertible {
  nonisolated(unsafe) static var live = 0
  let id: Int
  init(_ id: Int) { self.id = id; Tracked.live += 1 }
  deinit { Tracked.live -= 1 }
  required init(from decoder: Decoder) throws { fatalError("not serialized") }
  func encode(to encoder: Encoder) throws { fatalError("not serialized") }
  var description: String { "Tracked(\(id))" }
}

protocol Named {
  var name: String { get }
}
extension Int: Named { var name: String { "int" } }
extension Tracked: Named { var name: String { "tracked" } }

// A generic method on a generic actor. The witness tables of `G` are
// fulfilled by the actor, the ones of `U` come from the runtime's buffer, at
// slots after the ones of `G`.
distributed actor Box<G: Codable & Sendable & Named> {
  distributed func pair<U: Codable & Sendable & Named>(_ u: U, _ g: G, _ t: Tracked) -> String {
    "U=\(U.self) G=\(G.self) u=\(u.name) g=\(g.name) t=\(t)"
  }

  // The generic result is returned indirectly
  distributed func echo<U: Codable & Sendable>(_ u: U, _ g: G) -> U { u }

  // Non-generic method of a generic actor
  distributed func plain(_ g: G, _ x: Int) -> String { "\(g.name) \(x)" }
}

class Animal: Codable, @unchecked Sendable {
  var sound: String { "..." }
}
final class Dog: Animal {
  override var sound: String { "woof" }
}

// A generic method on a non-generic actor
distributed actor Greeter {
  distributed func generic<T: Codable & Sendable & Named>(_ a: T, _ b: T, _ c: Tracked) -> String {
    "\(a.name) \(b.name) \(c)"
  }

  // Layout and superclass requirements don't add witness tables
  distributed func object<T: AnyObject & Codable & Sendable>(_ t: T, _ c: Tracked) -> String {
    "\(T.self) \(c)"
  }
  distributed func animal<T: Animal>(_ t: T, _ c: Tracked) -> String {
    "\(T.self) \(t.sound) \(c)"
  }
}

// A generic actor system: the decoder is called through the witness table of
// the `DistributedTargetInvocationDecoder` conformance of the runtime
// provided decoder type.
distributed actor Worker<ActorSystem>
    where ActorSystem: DistributedActorSystem,
          ActorSystem.SerializationRequirement == any Codable {
  distributed func work(_ a: Tracked, _ b: String) -> String { "\(a) \(b)" }
  distributed func generic<T: Codable & Sendable & Named>(_ t: T, _ u: Tracked) -> String {
    "\(t.name) \(u)"
  }
}

func attempt(_ name: String, failAt: Int?,
             _ body: () async throws -> String) async {
  FakeInvocationDecoder.failDecodingArgumentAt = failAt
  var outcome: String
  do {
    outcome = try await body()
  } catch {
    outcome = "threw"
  }
  FakeInvocationDecoder.failDecodingArgumentAt = nil
  print("\(name) failAt=\(failAt.map(String.init) ?? "-") \(outcome) live=\(Tracked.live)")
}

@main struct Main {
  static func main() async throws {
    let system = FakeRoundtripActorSystem()

    let localBox = Box<Tracked>(actorSystem: system)
    let box = try Box<Tracked>.resolve(id: localBox.id, using: system)
    for f in [nil, 0, 1, 2] as [Int?] {
      await attempt("pair", failAt: f) { try await box.pair(42, Tracked(2), Tracked(3)) }
    }
    // CHECK: pair failAt=- U=Int G=Tracked u=int g=tracked t=Tracked(3) live=0
    // CHECK: pair failAt=0 threw live=0
    // CHECK: pair failAt=1 threw live=0
    // CHECK: pair failAt=2 threw live=0

    for f in [nil, 1] as [Int?] {
      await attempt("echo", failAt: f) { "\(try await box.echo("hello", Tracked(1)))" }
    }
    // CHECK: echo failAt=- hello live=0
    // CHECK: echo failAt=1 threw live=0

    for f in [nil, 1] as [Int?] {
      await attempt("plain", failAt: f) { try await box.plain(Tracked(1), 7) }
    }
    // CHECK: plain failAt=- tracked 7 live=0
    // CHECK: plain failAt=1 threw live=0

    let localGreeter = Greeter(actorSystem: system)
    let greeter = try Greeter.resolve(id: localGreeter.id, using: system)
    for f in [nil, 0, 1, 2] as [Int?] {
      await attempt("generic", failAt: f) { try await greeter.generic(Tracked(1), Tracked(2), Tracked(3)) }
    }
    // CHECK: generic failAt=- tracked tracked Tracked(3) live=0
    // CHECK: generic failAt=0 threw live=0
    // CHECK: generic failAt=1 threw live=0
    // CHECK: generic failAt=2 threw live=0

    for f in [nil, 1] as [Int?] {
      await attempt("object", failAt: f) { try await greeter.object(Tracked(1), Tracked(2)) }
    }
    // CHECK: object failAt=- Tracked Tracked(2) live=0
    // CHECK: object failAt=1 threw live=0

    for f in [nil, 1] as [Int?] {
      await attempt("animal", failAt: f) { try await greeter.animal(Dog(), Tracked(2)) }
    }
    // CHECK: animal failAt=- Dog woof Tracked(2) live=0
    // CHECK: animal failAt=1 threw live=0

    let localWorker = Worker<FakeRoundtripActorSystem>(actorSystem: system)
    let worker = try Worker<FakeRoundtripActorSystem>.resolve(id: localWorker.id, using: system)
    for f in [nil, 0, 1] as [Int?] {
      await attempt("work", failAt: f) { try await worker.work(Tracked(1), "x") }
    }
    // CHECK: work failAt=- Tracked(1) x live=0
    // CHECK: work failAt=0 threw live=0
    // CHECK: work failAt=1 threw live=0

    for f in [nil, 1] as [Int?] {
      await attempt("workerGeneric", failAt: f) { try await worker.generic(5, Tracked(2)) }
    }
    // CHECK: workerGeneric failAt=- int Tracked(2) live=0
    // CHECK: workerGeneric failAt=1 threw live=0

    print("done live=\(Tracked.live)")
    // CHECK: done live=0
  }
}
