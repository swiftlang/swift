// RUN: %target-swift-frontend -typecheck -verify -enable-experimental-feature Embedded -enable-experimental-feature NonisolatedDistributedFunctions -parse-as-library -wmo -target %target-cpu-apple-macos14 %s %S/Runtime/Inputs/EmbeddedFakeActorSystem.swift

// REQUIRES: OS=macosx
// REQUIRES: swift_feature_Embedded
// REQUIRES: swift_feature_NonisolatedDistributedFunctions
// REQUIRES: optimized_stdlib

// Local-only nonisolated stored properties are checked the same way in
// Embedded Swift

import _Concurrency
import Distributed
import Synchronization

typealias DefaultDistributedActorSystem = EmbeddedFakeRoundtripActorSystem

protocol HasName {
  var name: String { get }
}

distributed actor LocalOnly {
  nonisolated let name: String
  // expected-error@-1{{nonisolated stored property 'name' of distributed actor 'LocalOnly' cannot satisfy requirement 'name' of protocol 'HasName'}}
  nonisolated let hits = Atomic<Int>(0)
  let isolatedName: String = "isolated"

  init(name: String, actorSystem: ActorSystem) {
    self.actorSystem = actorSystem
    self.name = name
  }

  distributed func count() -> Int { hits.load(ordering: .relaxed) }

  nonisolated(nonsending) distributed func greet() async -> String {
    hits.add(1, ordering: .relaxed)
    _ = await count()
    return name + isolatedName
  }

  @concurrent distributed func concurrentGreet() async -> String {
    name
  }

  nonisolated func helper() -> String {
    name // expected-error{{nonisolated stored property 'name' of distributed actor 'LocalOnly' can only be accessed on a known to be local distributed actor instance}}
    // expected-note@-1{{access it from a 'distributed' function or with 'whenLocal'}}
  }
}

extension LocalOnly: HasName {}

func test(system: EmbeddedFakeRoundtripActorSystem, id: LocalOnly.ID) async throws {
  let remote = try LocalOnly.resolve(id: id, using: system)
  _ = remote.name // expected-error{{nonisolated stored property 'name' of distributed actor 'LocalOnly' can only be accessed on a known to be local distributed actor instance}}
  // expected-note@-1{{access it from a 'distributed' function or with 'whenLocal'}}
  _ = \LocalOnly.name // expected-error{{cannot form key path to nonisolated stored property 'name' of distributed actor 'LocalOnly', because it may be remote}}
  _ = try await remote.greet()
}
