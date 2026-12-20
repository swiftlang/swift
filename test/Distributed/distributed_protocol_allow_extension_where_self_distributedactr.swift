// RUN: %target-typecheck-verify-swift -target %target-swift-5.7-abi-triple -D VERIFY_ISOLATION -verify-additional-prefix isolation-
// RUN: %target-swift-frontend -emit-sil -verify -target %target-swift-5.7-abi-triple %s | %FileCheck %s
// REQUIRES: concurrency
// REQUIRES: distributed

import Distributed

/// This adds test coverage for rdar://91857262 in which the extension below would cause a crash.
protocol GamePlayer: Sendable, Identifiable where ID == LocalTestingDistributedActorSystem.ActorID {}

extension GamePlayer where Self: DistributedActor, ActorSystem == LocalTestingDistributedActorSystem {
  // A 'distributed func' in a protocol extension constrained to a distributed
  // actor is isolated to 'self', like a 'distributed func' in the actor itself.
  // CHECK-LABEL: sil hidden [thunk] [distributed]{{.*}}@$s{{.*}}10GamePlayerP{{.*}}start{{.*}}TE
  // CHECK: {{^}}// GamePlayer<>.startGame(with:)
  // CHECK-NEXT: // Isolation: actor_instance. name: 'self'
  // CHECK-NEXT: sil hidden [distributed] @$s{{.*}}10GamePlayerP{{.*}}start{{.*}}F :
  distributed func startGame(with opponent: String) -> String { opponent }
}

distributed actor FishPlayer: GamePlayer {
  typealias ActorSystem = LocalTestingDistributedActorSystem
}

extension GamePlayer where Self == FishPlayer {
  // CHECK-LABEL: sil hidden [thunk] [distributed]{{.*}}@$s{{.*}}10GamePlayerP{{.*}}9describeU{{.*}}TE
  // CHECK: {{^}}// GamePlayer<>.describeU<A>(_:)
  // CHECK-NEXT: // Isolation: actor_instance. name: 'self'
  // CHECK-NEXT: sil hidden [distributed] @$s{{.*}}10GamePlayerP{{.*}}9describeU{{.*}}F :
  distributed func describeU<U: Codable & Sendable>(_ u: U) -> String {
    "\(Self.self) \(U.self) \(u)"
  }

  // CHECK-LABEL: sil hidden [thunk] [distributed]{{.*}}@$s{{.*}}10GamePlayerP{{.*}}18describeNonGeneric{{.*}}TE
  // CHECK: {{^}}// GamePlayer<>.describeNonGeneric()
  // CHECK-NEXT: // Isolation: actor_instance. name: 'self'
  // CHECK-NEXT: sil hidden [distributed] @$s{{.*}}10GamePlayerP{{.*}}18describeNonGeneric{{.*}}F :
  distributed func describeNonGeneric() -> String {
    "\(Self.self)"
  }
}

distributed actor GenericFishPlayer<ActorSystem: DistributedActorSystem>: GamePlayer
  where ActorSystem.ActorID == LocalTestingDistributedActorSystem.ActorID,
        ActorSystem.SerializationRequirement == any Codable {}

extension GamePlayer where Self == GenericFishPlayer<LocalTestingDistributedActorSystem> {
  // CHECK-LABEL: sil hidden [thunk] [distributed]{{.*}}@$s{{.*}}10GamePlayerP{{.*}}GenericFish{{.*}}describe{{.*}}TE
  // CHECK: {{^}}// GamePlayer<>.describeGeneric<A>(_:)
  // CHECK-NEXT: // Isolation: actor_instance. name: 'self'
  // CHECK-NEXT: sil hidden [distributed] @$s{{.*}}10GamePlayerP{{.*}}GenericFish{{.*}}describe{{.*}}F :
  distributed func describeGeneric<U: Codable & Sendable>(_ u: U) -> String {
    "\(Self.self) \(U.self) \(u)"
  }
}

/// 'Self' is bound to a generic distributed actor whose 'ActorSystem' stays
/// generic: the 'ActorSystem' type witness is a type parameter, which must not
/// be returned as if it were a concrete actor system.
protocol GamePlayer2: DistributedActor {}
extension GenericFishPlayer: GamePlayer2 {}

extension GamePlayer2 {
  // CHECK-LABEL: sil hidden [thunk] [distributed]{{.*}}@$s{{.*}}11GamePlayer2P{{.*}}21describeGenericSystem{{.*}}TE
  distributed func describeGenericSystem<Sys>() -> String
    where Self == GenericFishPlayer<Sys>,
          Sys.ActorID == LocalTestingDistributedActorSystem.ActorID,
          Sys.SerializationRequirement == any Codable {
    "\(Self.self)"
  }
}

#if VERIFY_ISOLATION
distributed actor ScoredFishPlayer: GamePlayer {
  typealias ActorSystem = LocalTestingDistributedActorSystem
  var score: Int = 0 // expected-isolation-note{{access to property 'score' is only permitted within distributed actor 'ScoredFishPlayer'}}
}

extension GamePlayer where Self == ScoredFishPlayer {
  distributed func readScore() -> Int {
    self.score // OK, isolated to 'self'
  }

  nonisolated func readScoreFromNonisolated() -> Int {
    // expected-isolation-error@+1:10{{distributed actor-isolated property 'score' can not be accessed from a nonisolated context}}
    self.score
  }
}
#endif
