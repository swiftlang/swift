// RUN: %empty-directory(%t)
// RUN: %target-swift-frontend-emit-module -emit-module-path %t/FakeDistributedActorSystems.swiftmodule -module-name FakeDistributedActorSystems %S/../Inputs/FakeDistributedActorSystems.swift
// RUN: %target-build-swift -module-name main -target %target-swift-6.0-abi-triple -plugin-path %swift-plugin-dir -enable-experimental-feature ProtocolMetatypeExtensions -j2 -parse-as-library -I %t %s %S/../Inputs/FakeDistributedActorSystems.swift -o %t/a.out
// RUN: %target-codesign %t/a.out
// RUN: %target-run %t/a.out | %FileCheck %s
//
// REQUIRES: executable_test
// REQUIRES: concurrency
// REQUIRES: distributed
// REQUIRES: swift_swift_parser, asserts
// REQUIRES: swift_feature_ProtocolMetatypeExtensions
//
// UNSUPPORTED: use_os_stdlib
// UNSUPPORTED: back_deployment_runtime

// The API shapes of a networking actor system library, written so that users
// never spell a `$P` stub type and never declare `typealias Stub = $P` on the
// actors they serve:
//
//   client: `connect(resolving: ChatProtocol.resolve)`, a pack in `withSession`
//   server: `serve(chat, as: (any ChatProtocol).self)`

import Distributed
import FakeDistributedActorSystems

typealias TransportActorSystem = FakeRoundtripActorSystem

protocol TransportActor: DistributedActor where ActorSystem == TransportActorSystem {}

// ==== -----------------------------------------------------------------------
// MARK: Library

/// A function that resolves a remote reference, such as the
/// `ChatProtocol.resolve` that `@Resolvable` adds to the protocol metatype.
typealias Resolver<P> = (TransportActorSystem.ActorID, TransportActorSystem) throws -> P

final class Session {
  /// Served actors, keyed by the name a peer resolves them by.
  private var served: [String: (id: TransportActorSystem.ActorID, system: TransportActorSystem)] = [:]

  /// The wire name for `P`: `$ChatProtocol` whether `P` is the existential
  /// `any ChatProtocol` (from `serve(_:as:)`) or the opaque `$ChatProtocol`
  /// type returned by `ChatProtocol.resolve` (`some ChatProtocol`).
  static func servedName<P>(_ type: P.Type) -> String {
    if type is any DistributedActor.Type {
      return String(describing: type)
    }
    return "$" + String(describing: type)
  }

  /// Serves `actor` for the `@Resolvable` protocol `type`.
  func serve<P>(_ actor: some TransportActor, as type: P.Type) {
    precondition(actor is P, "\(actor) does not conform to \(type)")
    served[Self.servedName(type)] = (actor.id, actor.actorSystem)
  }

  /// Returns a proxy for the peer's actor served for `P`.
  func resolve<P: TransportActor>(_ resolve: Resolver<P>) throws -> P {
    guard let (id, system) = served[Self.servedName(P.self)] else {
      fatalError("nothing served as \(Self.servedName(P.self))")
    }
    return try resolve(id, system)
  }
}

extension TransportActorSystem {
  /// One proxy.
  static func connect<P: TransportActor>(to session: Session, resolving first: Resolver<P>) throws -> P {
    try session.resolve(first)
  }

  /// One proxy per resolver, passed to `operation`.
  static func withSession<First: TransportActor, each Other: TransportActor, R>(
    to session: Session,
    resolving first: Resolver<First>,
    _ others: repeat Resolver<each Other>,
    perform operation: (First, repeat each Other) async throws -> R
  ) async throws -> R {
    try await operation(session.resolve(first), repeat session.resolve(each others))
  }
}

// ==== -----------------------------------------------------------------------
// MARK: User code

@Resolvable
protocol ChatProtocol: TransportActor {
  distributed func send(_ message: String) -> String
}

@Resolvable
protocol NotifierProtocol: TransportActor {
  distributed func notify(_ message: String) -> String
}

distributed actor Chat: ChatProtocol {
  distributed func send(_ message: String) -> String { "chat got: \(message)" }
}

distributed actor Notifier: NotifierProtocol {
  distributed func notify(_ message: String) -> String { "notified: \(message)" }
}

/// A type that stores a proxy, without naming the stub.
struct ChatClient {
  let chat: any ChatProtocol

  init(session: Session) throws {
    chat = try TransportActorSystem.connect(to: session, resolving: ChatProtocol.resolve)
  }
}

@main struct Main {
  static func main() async throws {
    let session = Session()

    // Server side. FakeRoundtripActorSystem assigns every actor the same ID,
    // so each served actor gets its own system.
    session.serve(Chat(actorSystem: TransportActorSystem()), as: (any ChatProtocol).self)
    session.serve(Notifier(actorSystem: TransportActorSystem()), as: (any NotifierProtocol).self)

    // CHECK: served name: $ChatProtocol, stub name: $ChatProtocol
    print("served name: \(Session.servedName((any ChatProtocol).self)), stub name: \(String(describing: $ChatProtocol.self))")

    // Client side: one proxy.
    let chat = try TransportActorSystem.connect(to: session, resolving: ChatProtocol.resolve)
    // CHECK: chat got: hello
    print(try await chat.send("hello"))

    // Stored in a type.
    let client = try ChatClient(session: session)
    // CHECK: chat got: stored
    print(try await client.chat.send("stored"))

    // Client side: several proxies over one session.
    let result = try await TransportActorSystem.withSession(
      to: session,
      resolving: ChatProtocol.resolve, NotifierProtocol.resolve
    ) { chat, notifier in
      try await chat.send("pack") + " / " + notifier.notify("pack")
    }
    // CHECK: chat got: pack / notified: pack
    print(result)

    // CHECK: proxy type: $ChatProtocol
    print("proxy type: \(type(of: chat))")
  }
}
