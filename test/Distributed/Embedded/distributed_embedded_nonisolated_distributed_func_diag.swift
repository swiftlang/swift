// The distributed thunk synthesized for the invalid synchronous 'syncEcho(name:)'
// produces an 'await' warning at an unknown location.
// RUN: %target-swift-frontend -typecheck -verify -verify-ignore-unknown -enable-experimental-feature Embedded -enable-experimental-feature NonisolatedDistributedFunctions -parse-as-library -wmo -target %target-cpu-apple-macos14 -plugin-path %swift-plugin-dir %s %S/Runtime/Inputs/PortableRoundtripActorSystem.swift

// REQUIRES: OS=macosx
// REQUIRES: swift_feature_Embedded
// REQUIRES: swift_feature_NonisolatedDistributedFunctions
// REQUIRES: optimized_stdlib

// `nonisolated(nonsending)` and `nonisolated` distributed funcs in Embedded
// Swift are checked the same way as in ordinary Swift.

import _Concurrency
import Distributed

distributed actor Stateless {
  typealias ActorSystem = PortableRoundtripActorSystem

  var state: Int = 0
  // expected-note@-1{{access to property 'state' is only permitted within distributed actor 'Stateless'}}

  nonisolated(nonsending) distributed func echo(name: String) async -> String {
    _ = self.state // expected-error{{distributed actor-isolated property 'state' can not be accessed from a nonisolated context}}
    return name
  }

  nonisolated distributed func plainEcho(name: String) async -> String { name }

  nonisolated distributed func syncEcho(name: String) -> String { name }
  // expected-error@-1{{'nonisolated' distributed instance method 'syncEcho(name:)' must be 'async'}}{{3-15=}}

  @concurrent distributed func concurrentEcho(name: String) async -> String { name }
}

func test_calls(s: Stateless) async throws {
  // The actor may be remote, so these calls go through the distributed thunk
  // and can throw.
  _ = await s.echo(name: "")
  // expected-error@-1{{call can throw but is not marked with 'try'}}
  // expected-note@-2{{did you mean to use 'try'?}}
  // expected-note@-3{{did you mean to handle error as optional value?}}
  // expected-note@-4{{did you mean to disable error propagation?}}
  _ = try await s.echo(name: "")
  _ = try await s.plainEcho(name: "")
  _ = try await s.concurrentEcho(name: "")
}
