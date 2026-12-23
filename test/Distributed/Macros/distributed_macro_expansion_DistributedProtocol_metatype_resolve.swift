// REQUIRES: swift_swift_parser, asserts
//
// UNSUPPORTED: back_deploy_concurrency
// REQUIRES: concurrency
// REQUIRES: distributed
//
// RUN: %empty-directory(%t)
// RUN: %target-swift-frontend-emit-module -emit-module-path %t/FakeDistributedActorSystems.swiftmodule -module-name FakeDistributedActorSystems %S/../Inputs/FakeDistributedActorSystems.swift

// DEFINE: %{flags} = -typecheck -verify -verify-ignore-macro-note -target %target-swift-6.0-abi-triple -plugin-path %swift-plugin-dir -I %t

// RUN: %target-swift-frontend %{flags} -enable-experimental-feature ProtocolMetatypeExtensions -dump-macro-expansions %s 2>&1 | %FileCheck %s
// RUN: %target-swift-frontend %{flags} -verify-additional-prefix flag- -enable-experimental-feature ProtocolMetatypeExtensions -D HANDWRITTEN %s
// RUN: %target-swift-frontend %{flags} -verify-additional-prefix noflag- -D NOFLAG -D HANDWRITTEN %s

// REQUIRES: swift_feature_ProtocolMetatypeExtensions

// `@Resolvable` emits `extension P.Protocol { func resolve(id:using:) }`, so
// callers resolve a remote reference with `P.resolve(id:using:)` and never
// spell the generated `$P` stub type. Protocol metatype extension members are
// not inherited by conforming types.

import Distributed
import FakeDistributedActorSystems

// ==== -----------------------------------------------------------------------
// MARK: Generic over the actor system

@Resolvable
protocol Greeter: DistributedActor where ActorSystem: DistributedActorSystem<any Codable> {
  distributed func greet(name: String) -> String
}

// CHECK:      extension Greeter.Protocol {
// CHECK-NEXT:   #if hasFeature(ProtocolMetatypeExtensions)
// CHECK-NEXT:   func resolve<ActorSystem: DistributedActorSystem<any Codable>>(
// CHECK-NEXT:     id: ActorSystem.ActorID,
// CHECK-NEXT:     using actorSystem: ActorSystem
// CHECK-NEXT:   ) throws -> some Greeter {
// CHECK-NEXT:     try $Greeter<ActorSystem>.resolve(id: id, using: actorSystem)
// CHECK-NEXT:   }
// CHECK-NEXT:   #endif
// CHECK-NEXT: }

@Resolvable
protocol PrimarySystemGreeter<ActorSystem>: DistributedActor where ActorSystem: DistributedActorSystem<any Codable> {
  distributed func greet(name: String) -> String
}

// CHECK:      extension PrimarySystemGreeter.Protocol {
// CHECK-NEXT:   #if hasFeature(ProtocolMetatypeExtensions)
// CHECK-NEXT:   func resolve<ActorSystem: DistributedActorSystem<any Codable>>(
// CHECK-NEXT:     id: ActorSystem.ActorID,
// CHECK-NEXT:     using actorSystem: ActorSystem
// CHECK-NEXT:   ) throws -> some PrimarySystemGreeter<ActorSystem> {
// CHECK-NEXT:     try $PrimarySystemGreeter<ActorSystem>.resolve(id: id, using: actorSystem)
// CHECK-NEXT:   }
// CHECK-NEXT:   #endif
// CHECK-NEXT: }

// ==== -----------------------------------------------------------------------
// MARK: Concrete actor system

@Resolvable
public protocol ConcreteSystemGreeter: DistributedActor where ActorSystem == FakeRoundtripActorSystem {
  distributed func greet(name: String) -> String
}

// CHECK:      extension ConcreteSystemGreeter.Protocol {
// CHECK-NEXT:   #if hasFeature(ProtocolMetatypeExtensions)
// CHECK-NEXT:   public func resolve(
// CHECK-NEXT:     id: FakeRoundtripActorSystem.ActorID,
// CHECK-NEXT:     using actorSystem: FakeRoundtripActorSystem
// CHECK-NEXT:   ) throws -> some ConcreteSystemGreeter {
// CHECK-NEXT:     try $ConcreteSystemGreeter.resolve(id: id, using: actorSystem)
// CHECK-NEXT:   }
// CHECK-NEXT:   #endif
// CHECK-NEXT: }

// Both a conformance and a same-type requirement: the same-type requirement
// wins, matching the non-generic `$ConstrainedAndConcreteGreeter` stub.
@Resolvable
protocol ConstrainedAndConcreteGreeter: DistributedActor
  where ActorSystem: DistributedActorSystem<any Codable>,
        ActorSystem == FakeRoundtripActorSystem
{
  distributed func greet(name: String) -> String
}

// CHECK:      extension ConstrainedAndConcreteGreeter.Protocol {
// CHECK-NEXT:   #if hasFeature(ProtocolMetatypeExtensions)
// CHECK-NEXT:   func resolve(
// CHECK-NEXT:     id: FakeRoundtripActorSystem.ActorID,
// CHECK-NEXT:     using actorSystem: FakeRoundtripActorSystem
// CHECK-NEXT:   ) throws -> some ConstrainedAndConcreteGreeter {
// CHECK-NEXT:     try $ConstrainedAndConcreteGreeter.resolve(id: id, using: actorSystem)
// CHECK-NEXT:   }
// CHECK-NEXT:   #endif
// CHECK-NEXT: }

// ==== -----------------------------------------------------------------------
// MARK: Actor system inherited from a refined protocol

protocol FakeTransportActor: DistributedActor where ActorSystem == FakeRoundtripActorSystem {}

@Resolvable
protocol Chat: FakeTransportActor {
  distributed func send(_ message: String) -> String
}

// CHECK:      extension Chat.Protocol {
// CHECK-NEXT:   #if hasFeature(ProtocolMetatypeExtensions)
// CHECK-NEXT:   func resolve(
// CHECK-NEXT:     id: $Chat.ActorSystem.ActorID,
// CHECK-NEXT:     using actorSystem: $Chat.ActorSystem
// CHECK-NEXT:   ) throws -> some Chat {
// CHECK-NEXT:     try $Chat.resolve(id: id, using: actorSystem)
// CHECK-NEXT:   }
// CHECK-NEXT:   #endif
// CHECK-NEXT: }

// A protocol without requirements still gets the resolve function.
@Resolvable
protocol Empty: FakeTransportActor {}

// CHECK:      extension Empty.Protocol {
// CHECK-NEXT:   #if hasFeature(ProtocolMetatypeExtensions)
// CHECK-NEXT:   func resolve(

distributed actor ChatImpl: Chat {
  distributed func send(_ message: String) -> String { message }
}

// ==== -----------------------------------------------------------------------
// MARK: Uses

#if !NOFLAG
func uses(id: FakeRoundtripActorSystem.ActorID, system: FakeRoundtripActorSystem) throws {
  let g: any Greeter = try Greeter.resolve(id: id, using: system)
  let g2 = try (any Greeter).resolve(id: id, using: system)
  let pg = try PrimarySystemGreeter.resolve(id: id, using: system)
  let _: FakeRoundtripActorSystem = pg.actorSystem
  let pgAny: any PrimarySystemGreeter<FakeRoundtripActorSystem> = pg
  let c: any ConcreteSystemGreeter = try ConcreteSystemGreeter.resolve(id: id, using: system)
  let chat: any Chat = try Chat.resolve(id: id, using: system)
  let e: any Empty = try Empty.resolve(id: id, using: system)

  // The protocol metatype value can be stored and used later.
  let proto = (any Chat).self
  let chat2: any Chat = try proto.resolve(id: id, using: system)

  // Conforming types are unaffected: `DistributedActor.resolve` returns `Self`.
  let impl: ChatImpl = try ChatImpl.resolve(id: id, using: system)
  // The stub type keeps working too.
  let stub: $Chat = try $Chat.resolve(id: id, using: system)

  _ = (g, g2, pg, pgAny, c, chat, e, chat2, impl, stub)
}
#else
// Without the feature nothing changes: `P.resolve` is still not available.
func usesWithoutFeature(id: FakeRoundtripActorSystem.ActorID, system: FakeRoundtripActorSystem) throws {
  _ = try Chat.resolve(id: id, using: system)
  // expected-noflag-error@-1:11 {{static member 'resolve' cannot be used on protocol metatype '(any Chat).Type'}}
  // expected-noflag-warning@-2:11 {{use of protocol 'Chat' as a type must be written 'any Chat'}}
  let impl: ChatImpl = try ChatImpl.resolve(id: id, using: system)
  let stub: $Chat = try $Chat.resolve(id: id, using: system)
  _ = (impl, stub)
}
#endif

// ==== -----------------------------------------------------------------------
// MARK: Hand-written protocol metatype extensions

#if HANDWRITTEN
// A hand-written extension on a distributed actor protocol needs the flag.
extension Chat.Protocol { // expected-noflag-error {{protocol metatype extensions are reserved for COM, or can be enabled with '-enable-experimental-feature ProtocolMetatypeExtensions'}}
  func connect(id: FakeRoundtripActorSystem.ActorID, _ system: FakeRoundtripActorSystem) throws -> any Chat {
    try $Chat.resolve(id: id, using: system)
  }
}

// Any protocol may have one with the flag; see
// test/Sema/metatype-extension.swift.
protocol NotDistributed {}
extension NotDistributed.Protocol {} // expected-noflag-error {{protocol metatype extensions are reserved for COM, or can be enabled with '-enable-experimental-feature ProtocolMetatypeExtensions'}}
#endif
