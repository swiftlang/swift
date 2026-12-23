// RUN: %empty-directory(%t)
// RUN: %target-swift-frontend-emit-module -emit-module-path %t/FakeCodableForDistributedTests.swiftmodule -module-name FakeCodableForDistributedTests -target %target-swift-5.7-abi-triple %S/../Inputs/FakeCodableForDistributedTests.swift
// RUN: %target-swift-frontend-emit-module -emit-module-path %t/FakeDistributedActorSystems.swiftmodule -module-name FakeDistributedActorSystems -target %target-swift-5.7-abi-triple %S/../Inputs/FakeDistributedActorSystems.swift
// RUN: %target-build-swift -module-name main -Xfrontend -enable-experimental-distributed -target %target-swift-5.7-abi-triple -parse-as-library -I %t %s %S/../Inputs/FakeCodableForDistributedTests.swift %S/../Inputs/FakeDistributedActorSystems.swift -o %t/a.out
// RUN: %target-codesign %t/a.out
// RUN: %target-run %t/a.out | %FileCheck %s

// Same, but optimized
// RUN: %target-build-swift -O -module-name main -Xfrontend -enable-experimental-distributed -target %target-swift-5.7-abi-triple -parse-as-library -I %t %s %S/../Inputs/FakeCodableForDistributedTests.swift %S/../Inputs/FakeDistributedActorSystems.swift -o %t/a-opt.out
// RUN: %target-codesign %t/a-opt.out
// RUN: %target-run %t/a-opt.out | %FileCheck %s

// REQUIRES: executable_test
// REQUIRES: concurrency
// REQUIRES: distributed

// UNSUPPORTED: use_os_stdlib
// UNSUPPORTED: back_deployment_runtime

// Generic distributed accessors whose body is emitted by SILGen: the accessor
// entry point binds the generic parameters of the body from the runtime's
// substitution and witness table buffers, the decoder of a generic actor
// system is called through its witness table.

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

// ==== ------------------------------------------------------------------------
// MARK: Generic method on a generic actor

// Generic method on a generic actor: the accessor must bind <G, U> from the
// runtime's substitution buffer in order, not start at index 0 for U only.

distributed actor GenericBox<G: Codable & Sendable> {
  distributed func pair<U: Codable & Sendable>(_ u: U, _ g: G) -> String {
    "U=\(U.self) G=\(G.self) u=\(u) g=\(g)"
  }
}


func testGenericMethodOnGenericActor() async throws {
  let system = FakeRoundtripActorSystem()
  let local = GenericBox<Tracked>(actorSystem: system)
  let remote = try GenericBox<Tracked>.resolve(id: local.id, using: system)
  print("RESULT: \(try await remote.pair(42, Tracked(2)))")
  // CHECK: RESULT: U=Int G=Tracked u=42 g=Tracked(2)
}

// ==== ------------------------------------------------------------------------
// MARK: Same-type constraints

// Distributed targets whose generic signature has generic parameters which
// are not key arguments (made concrete or equated to another type by a
// same-type requirement). The runtime binds the generic parameters of the
// target from the decoded substitutions in key argument order, so the caller
// must only record substitutions for the key generic parameters.

distributed actor SameTypeBox<G: Codable & Sendable> {
  // `U` is equated to the actor's `G` and is not a key argument
  distributed func same<U: Codable & Sendable>(_ u: U, _ g: G) -> String where U == G {
    "U=\(U.self) G=\(G.self) u=\(u) g=\(g)"
  }
}

extension SameTypeBox where G == Int {
  // `G` is concrete, only `U` is a key argument
  distributed func concrete<U: Codable & Sendable>(_ u: U, _ g: G) -> String {
    "U=\(U.self) G=\(G.self) u=\(u) g=\(g)"
  }
}

extension SameTypeBox where G == Int {
  // `G` is concrete and the method is not generic itself
  distributed func plain(_ g: G) -> String {
    "G=\(G.self) g=\(g)"
  }
}

extension SameTypeBox where G == [String] {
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
distributed actor ConcreteSystemWorker<ActorSystem>
    where ActorSystem: DistributedActorSystem,
          ActorSystem.SerializationRequirement == any Codable {}

extension ConcreteSystemWorker where ActorSystem == FakeRoundtripActorSystem {
  distributed func work(_ x: Int) -> String {
    "ActorSystem=\(ActorSystem.self) x=\(x)"
  }
}

func report(_ name: String, _ body: () async throws -> String) async {
  do {
    print("\(name): \(try await body())")
  } catch {
    print("\(name): threw \(error)")
  }
}


func testSameTypeConstraints() async throws {
  let system = FakeRoundtripActorSystem()

  let localStringBox = SameTypeBox<String>(actorSystem: system)
  let stringBox = try SameTypeBox<String>.resolve(id: localStringBox.id, using: system)
  await report("same") { try await stringBox.same("a", "b") }
  // CHECK: same: U=String G=String u=a g=b

  let localIntBox = SameTypeBox<Int>(actorSystem: system)
  let intBox = try SameTypeBox<Int>.resolve(id: localIntBox.id, using: system)
  await report("concrete") { try await intBox.concrete("hello", 42) }
  // CHECK: concrete: U=String G=Int u=hello g=42

  await report("plain") { try await intBox.plain(7) }
  // CHECK: plain: G=Int g=7

  let localArrayBox = SameTypeBox<[String]>(actorSystem: system)
  let arrayBox = try SameTypeBox<[String]>.resolve(id: localArrayBox.id, using: system)
  await report("concreteTwo") { try await arrayBox.concreteTwo(1.5, true, ["x"]) }
  // CHECK: concreteTwo: U=Double V=Bool G=Array<String> u=1.5 v=true g=["x"]

  let localPairs = Pairs<Int, String>(actorSystem: system)
  let pairs = try Pairs<Int, String>.resolve(id: localPairs.id, using: system)
  await report("put") { try await pairs.put(7, "seven", 7.5) }
  // CHECK: put: K=Int V=String U=Double k=7 v=seven u=7.5

  let localWorker = ConcreteSystemWorker<FakeRoundtripActorSystem>(actorSystem: system)
  let worker = try ConcreteSystemWorker<FakeRoundtripActorSystem>.resolve(id: localWorker.id, using: system)
  await report("work") { try await worker.work(3) }
  // CHECK: work: ActorSystem=FakeRoundtripActorSystem x=3

}

// ==== ------------------------------------------------------------------------
// MARK: Witness tables, layout and superclass requirements, generic actor systems

protocol Named {
  var name: String { get }
}
extension Int: Named { var name: String { "int" } }
extension Tracked: Named { var name: String { "tracked" } }

// A generic method on a generic actor. The witness tables of `G` are
// fulfilled by the actor, the ones of `U` come from the runtime's buffer, at
// slots after the ones of `G`.
distributed actor NamedBox<G: Codable & Sendable & Named> {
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


func testWitnessTables() async throws {
  let system = FakeRoundtripActorSystem()

  let localBox = NamedBox<Tracked>(actorSystem: system)
  let box = try NamedBox<Tracked>.resolve(id: localBox.id, using: system)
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

@main struct Main {
  static func main() async throws {
    try await testGenericMethodOnGenericActor()
    try await testSameTypeConstraints()
    try await testWitnessTables()
  }
}
