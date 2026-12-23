// RUN: %empty-directory(%t)
// RUN: %target-swift-frontend-emit-module -emit-module-path %t/FakeDistributedActorSystems.swiftmodule -module-name FakeDistributedActorSystems %S/../Inputs/FakeDistributedActorSystems.swift
// RUN: %target-build-swift -module-name main -target %target-swift-6.0-abi-triple -plugin-path %swift-plugin-dir -enable-experimental-feature ProtocolMetatypeExtensions -j2 -parse-as-library -I %t %s %S/../Inputs/FakeDistributedActorSystems.swift -o %t/a.out
// RUN: %target-codesign %t/a.out
// RUN: %target-run %t/a.out | %FileCheck %s
// RUN: %target-build-swift -O -module-name main -target %target-swift-6.0-abi-triple -plugin-path %swift-plugin-dir -enable-experimental-feature ProtocolMetatypeExtensions -j2 -parse-as-library -I %t %s %S/../Inputs/FakeDistributedActorSystems.swift -o %t/a-O.out
// RUN: %target-codesign %t/a-O.out
// RUN: %target-run %t/a-O.out | %FileCheck %s
//
// REQUIRES: executable_test
// REQUIRES: concurrency
// REQUIRES: distributed
// REQUIRES: swift_swift_parser, asserts
// REQUIRES: swift_feature_ProtocolMetatypeExtensions
//
// UNSUPPORTED: use_os_stdlib
// UNSUPPORTED: back_deployment_runtime

// Resolve remote references through the protocol metatype extension that
// `@Resolvable` emits, `P.resolve(id:using:)`, without spelling the `$P` stub.

import Distributed
import FakeDistributedActorSystems

@Resolvable
protocol Greeter: DistributedActor where ActorSystem: DistributedActorSystem<any Codable> {
  distributed func greet(name: String) -> String
}

protocol FakeTransportActor: DistributedActor where ActorSystem == FakeRoundtripActorSystem {}

@Resolvable
protocol Chat: FakeTransportActor {
  distributed func send(_ message: String) -> String
}

distributed actor GreeterImpl: Greeter {
  typealias ActorSystem = FakeRoundtripActorSystem
  distributed func greet(name: String) -> String { "Hello, \(name)!" }
}

distributed actor ChatImpl: Chat {
  distributed func send(_ message: String) -> String { "echo: \(message)" }
}

// A generic helper that never names a stub type.
func greetAll(_ greeters: [any Greeter]) async throws {
  for g in greeters {
    print(try await g.greet(name: "Caplin"))
  }
}

@main struct Main {
  static func main() async throws {
    // FakeRoundtripActorSystem assigns every actor the same ID, so use one
    // system per actor.
    let greeterSystem = FakeRoundtripActorSystem()
    let chatSystem = FakeRoundtripActorSystem()
    let greeterImpl = GreeterImpl(actorSystem: greeterSystem)
    let chatImpl = ChatImpl(actorSystem: chatSystem)

    // CHECK: greeter: $Greeter<FakeRoundtripActorSystem>
    let greeter = try Greeter.resolve(id: greeterImpl.id, using: greeterSystem)
    print("greeter: \(type(of: greeter))")
    // CHECK: >> remoteCall: on:main.$Greeter<main.FakeRoundtripActorSystem>, target:main.$Greeter.greet(name:)
    // CHECK: Hello, Caplin!
    try await greetAll([greeter])

    // CHECK: chat: $Chat
    let chat = try Chat.resolve(id: chatImpl.id, using: chatSystem)
    print("chat: \(type(of: chat))")
    // CHECK: echo: hi
    print(try await chat.send("hi"))

    // The protocol metatype is a value, and resolving through it works too.
    let chatProtocol = (any Chat).self
    // CHECK: echo: again
    print(try await chatProtocol.resolve(id: chatImpl.id, using: chatSystem).send("again"))

    // CHECK: done
    print("done")
  }
}
