// RUN: %target-typecheck-verify-swift -target %target-swift-5.7-abi-triple
// RUN: %target-swift-frontend -emit-sil -verify -target %target-swift-5.7-abi-triple %s | %FileCheck %s
// REQUIRES: concurrency
// REQUIRES: distributed

import Distributed

/// This adds test coverage for rdar://91857262 in which the extension below would cause a crash.
protocol GamePlayer: Sendable, Identifiable where ID == LocalTestingDistributedActorSystem.ActorID {}

extension GamePlayer where Self: DistributedActor, ActorSystem == LocalTestingDistributedActorSystem {
  distributed func startGame(with opponent: String) -> String { opponent }
}

distributed actor FishPlayer: GamePlayer {
  typealias ActorSystem = LocalTestingDistributedActorSystem
}

extension GamePlayer where Self == FishPlayer {
  // CHECK-LABEL: sil hidden [thunk] [distributed]{{.*}}@$s{{.*}}10GamePlayerP{{.*}}9describeU{{.*}}TE
  distributed func describeU<U: Codable & Sendable>(_ u: U) -> String {
    "\(Self.self) \(U.self) \(u)"
  }

  // CHECK-LABEL: sil hidden [thunk] [distributed]{{.*}}@$s{{.*}}10GamePlayerP{{.*}}18describeNonGeneric{{.*}}TE
  distributed func describeNonGeneric() -> String {
    "\(Self.self)"
  }
}

distributed actor GenericFishPlayer<ActorSystem: DistributedActorSystem>: GamePlayer
  where ActorSystem.ActorID == LocalTestingDistributedActorSystem.ActorID,
        ActorSystem.SerializationRequirement == any Codable {}

extension GamePlayer where Self == GenericFishPlayer<LocalTestingDistributedActorSystem> {
  // CHECK-LABEL: sil hidden [thunk] [distributed]{{.*}}@$s{{.*}}10GamePlayerP{{.*}}GenericFish{{.*}}describe{{.*}}TE
  distributed func describeGeneric<U: Codable & Sendable>(_ u: U) -> String {
    "\(Self.self) \(U.self) \(u)"
  }
}
