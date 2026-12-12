// RUN: %empty-directory(%t)
// RUN: %target-swift-frontend-emit-module -emit-module-path %t/FakeDistributedActorSystems.swiftmodule -module-name FakeDistributedActorSystems -target %target-swift-6.0-abi-triple %S/../Inputs/FakeDistributedActorSystems.swift
// RUN: %target-swift-frontend-emit-module -emit-module-path %t/FakeNonsendingActorSystems.swiftmodule -module-name FakeNonsendingActorSystems -target %target-swift-6.0-abi-triple -I %t %S/../Inputs/FakeNonsendingActorSystems.swift
// RUN: %target-swift-emit-silgen %s -target %target-swift-6.0-abi-triple -plugin-path %swift-plugin-dir -I %t | %FileCheck %s
// RUN: %if swift_feature_NonisolatedDistributedFunctions %{ %target-swift-emit-silgen %s -target %target-swift-6.0-abi-triple -plugin-path %swift-plugin-dir -I %t -enable-experimental-feature NonisolatedDistributedFunctions -D NONISOLATED_DISTRIBUTED_FUNCTIONS | %FileCheck %s --check-prefixes=CHECK,NONISOLATED %}
// Only Apple platforms have older runtimes, which need the legacy accessor shape.
// RUN: %if swift_feature_NonisolatedDistributedFunctions && VENDOR=apple %{ %target-swift-frontend -emit-irgen %s -target %target-swift-6.0-abi-triple -plugin-path %swift-plugin-dir -I %t -enable-experimental-feature NonisolatedDistributedFunctions -D NONISOLATED_DISTRIBUTED_FUNCTIONS | %FileCheck %s --check-prefix=IR-LEGACY %}
// RUN: %if swift_feature_NonisolatedDistributedFunctions %{ %target-swift-frontend -emit-irgen %s -target %target-future-triple -plugin-path %swift-plugin-dir -I %t -enable-experimental-feature NonisolatedDistributedFunctions -D NONISOLATED_DISTRIBUTED_FUNCTIONS | %FileCheck %s --check-prefix=IR-ISOLATED %}
// RUN: %if swift_feature_NonisolatedDistributedFunctions %{ %target-swift-emit-silgen %s -target %target-swift-6.0-abi-triple -plugin-path %swift-plugin-dir -I %t -enable-experimental-feature NonisolatedDistributedFunctions -D NONISOLATED_DISTRIBUTED_FUNCTIONS | %FileCheck %s --check-prefix=KNOWNLOCAL %}
// REQUIRES: swift_swift_parser
// REQUIRES: concurrency
// REQUIRES: distributed

// Verify that a synthesized distributed thunk mirrors the isolation of the
// concrete actor-system's remoteCall/remoteCallVoid witness:

import Distributed
import FakeDistributedActorSystems
import FakeNonsendingActorSystems

// ==== ------------------------------------------------------------------------
// MARK: Plain distributed actors

// Hopping system: thunk stays `nonisolated` + `@concurrent`
//
// CHECK-DAG: sil hidden [thunk] [distributed] {{.*}}@$s{{.*}}6HopperC5greetSSyYaKFTE : $@convention(method) @async (@guaranteed Hopper) -> (@owned String, @error any Error)
// CHECK-DAG: sil hidden [thunk] [distributed] {{.*}}@$s{{.*}}6HopperC4pingyyYaKFTE : $@convention(method) @async (@guaranteed Hopper) -> @error any Error
distributed actor Hopper {
  typealias ActorSystem = FakeActorSystem

  distributed func greet() -> String { "hi" } // uses 'remoteCall'
  distributed func ping() {}                  // uses 'remoteCallVoid'
}

// Nonsending system: thunk becomes `@caller_isolated`
//
// CHECK-DAG: sil hidden [thunk] [distributed] {{.*}}@$s{{.*}}10LessHopperC5greetSSyYaKFTE : $@convention(method) @caller_isolated @async (@sil_isolated @sil_implicit_leading_param @guaranteed Builtin.ImplicitActor, @guaranteed LessHopper) -> (@owned String, @error any Error)
// CHECK-DAG: sil hidden [thunk] [distributed] {{.*}}@$s{{.*}}10LessHopperC4pingyyYaKFTE : $@convention(method) @caller_isolated @async (@sil_isolated @sil_implicit_leading_param @guaranteed Builtin.ImplicitActor, @guaranteed LessHopper) -> @error any Error
distributed actor LessHopper {
  typealias ActorSystem = FakeNonsendingActorSystem

  distributed func greet() -> String { "hi" }
  distributed func ping() {}
}

// ==== ------------------------------------------------------------------------
// MARK: A `@Resolvable protocol` with a concrete actor system `where ActorSystem == ...`.

// Legacy @concurrency remoteCall
// CHECK-DAG: sil hidden [thunk] [distributed] {{.*}}@$s{{.*}}9HopWorkerPAA11Distributed01_{{.*}}ActorStubRzrlE4workSSyYaKFTE : $@convention(method) @async <Self where
// CHECK-DAG: sil hidden [thunk] [distributed] {{.*}}@$s{{.*}}9HopWorkerPAA11Distributed01_{{.*}}ActorStubRzrlE5nudgeyyYaKFTE : $@convention(method) @async <Self where
// CHECK-DAG: sil hidden [thunk] [distributed] {{.*}}@$s{{.*}}9HopWorkerPAA11Distributed01_{{.*}}ActorStubRzrlE5labelSSyYaKFTE : $@convention(method) @async <Self where
//
// CHECK-DAG: sil private [transparent] [distributed_thunk] {{.*}}@$s{{.*}}10$HopWorkerCAA{{.*}}4workSSyYaKFTWTE : $@convention(witness_method: HopWorker) @async (
// CHECK-DAG: sil private [transparent] [distributed_thunk] {{.*}}@$s{{.*}}10$HopWorkerCAA{{.*}}5nudgeyyYaKFTWTE : $@convention(witness_method: HopWorker) @async (
// CHECK-DAG: sil private [transparent] [distributed_thunk] {{.*}}@$s{{.*}}10$HopWorkerCAA{{.*}}5labelSSvgTWTE : $@convention(witness_method: HopWorker) @async (
@Resolvable
@available(SwiftStdlib 6.0, *)
protocol HopWorker: DistributedActor where ActorSystem == FakeActorSystem {
  distributed func work() -> String
  distributed func nudge()
  distributed var label: String { get }
}

// New nonisolated(nonsending) remoteCall
// CHECK-DAG: sil hidden [thunk] [distributed] {{.*}}@$s{{.*}}13LessHopWorkerPAA11Distributed01_{{.*}}ActorStubRzrlE4workSSyYaKFTE : $@convention(method) @caller_isolated @async <Self where
// CHECK-DAG: sil hidden [thunk] [distributed] {{.*}}@$s{{.*}}13LessHopWorkerPAA11Distributed01_{{.*}}ActorStubRzrlE5nudgeyyYaKFTE : $@convention(method) @caller_isolated @async <Self where
// CHECK-DAG: sil hidden [thunk] [distributed] {{.*}}@$s{{.*}}13LessHopWorkerPAA11Distributed01_{{.*}}ActorStubRzrlE5labelSSyYaKFTE : $@convention(method) @caller_isolated @async <Self where
//
// CHECK-DAG: sil private [transparent] [distributed_thunk] {{.*}}@$s{{.*}}14$LessHopWorkerCAA{{.*}}4workSSyYaKFTWTE : $@convention(witness_method: LessHopWorker) @caller_isolated @async (
// CHECK-DAG: sil private [transparent] [distributed_thunk] {{.*}}@$s{{.*}}14$LessHopWorkerCAA{{.*}}5nudgeyyYaKFTWTE : $@convention(witness_method: LessHopWorker) @caller_isolated @async (
// CHECK-DAG: sil private [transparent] [distributed_thunk] {{.*}}@$s{{.*}}14$LessHopWorkerCAA{{.*}}5labelSSvgTWTE : $@convention(witness_method: LessHopWorker) @caller_isolated @async (
@Resolvable
@available(SwiftStdlib 6.0, *)
protocol LessHopWorker: DistributedActor where ActorSystem == FakeNonsendingActorSystem {
  distributed func work() -> String
  distributed func nudge()
  distributed var label: String { get }
}

// Legacy @concurrency remoteCall
// CHECK-DAG: sil hidden [thunk] [distributed] {{.*}}@$s{{.*}}13HopWorkerImplC4workSSyYaKFTE : $@convention(method) @async (@guaranteed HopWorkerImpl) -> (@owned String, @error any Error)
// CHECK-DAG: sil hidden [thunk] [distributed] {{.*}}@$s{{.*}}13HopWorkerImplC5nudgeyyYaKFTE : $@convention(method) @async (@guaranteed HopWorkerImpl) -> @error any Error
// CHECK-DAG: sil hidden [thunk] [distributed] {{.*}}@$s{{.*}}13HopWorkerImplC5labelSSyYaKFTE : $@convention(method) @async (@guaranteed HopWorkerImpl) -> (@owned String, @error any Error)
//
// CHECK-DAG: sil private [transparent] [distributed_thunk] {{.*}}@$s{{.*}}13HopWorkerImplCAA{{.*}}4workSSyYaKFTWTE : $@convention(witness_method: HopWorker) @async (
// CHECK-DAG: sil private [transparent] [distributed_thunk] {{.*}}@$s{{.*}}13HopWorkerImplCAA{{.*}}5labelSSvgTWTE : $@convention(witness_method: HopWorker) @async (
@available(SwiftStdlib 6.0, *)
distributed actor HopWorkerImpl: HopWorker {
  typealias ActorSystem = FakeActorSystem
  distributed func work() -> String { "w" }
  distributed func nudge() {}
  distributed var label: String { "l" }
}

// New nonisolated(nonsending) remoteCall
// CHECK-DAG: sil hidden [thunk] [distributed] {{.*}}@$s{{.*}}17LessHopWorkerImplC4workSSyYaKFTE : $@convention(method) @caller_isolated @async (@sil_isolated @sil_implicit_leading_param @guaranteed Builtin.ImplicitActor, @guaranteed LessHopWorkerImpl) -> (@owned String, @error any Error)
// CHECK-DAG: sil hidden [thunk] [distributed] {{.*}}@$s{{.*}}17LessHopWorkerImplC5nudgeyyYaKFTE : $@convention(method) @caller_isolated @async (@sil_isolated @sil_implicit_leading_param @guaranteed Builtin.ImplicitActor, @guaranteed LessHopWorkerImpl) -> @error any Error
// CHECK-DAG: sil hidden [thunk] [distributed] {{.*}}@$s{{.*}}17LessHopWorkerImplC5labelSSyYaKFTE : $@convention(method) @caller_isolated @async (@sil_isolated @sil_implicit_leading_param @guaranteed Builtin.ImplicitActor, @guaranteed LessHopWorkerImpl) -> (@owned String, @error any Error)
//
// CHECK-DAG: sil private [transparent] [distributed_thunk] {{.*}}@$s{{.*}}17LessHopWorkerImplCAA{{.*}}4workSSyYaKFTWTE : $@convention(witness_method: LessHopWorker) @caller_isolated @async (
// CHECK-DAG: sil private [transparent] [distributed_thunk] {{.*}}@$s{{.*}}17LessHopWorkerImplCAA{{.*}}5nudgeyyYaKFTWTE : $@convention(witness_method: LessHopWorker) @caller_isolated @async (
// CHECK-DAG: sil private [transparent] [distributed_thunk] {{.*}}@$s{{.*}}17LessHopWorkerImplCAA{{.*}}5labelSSvgTWTE : $@convention(witness_method: LessHopWorker) @caller_isolated @async (
@available(SwiftStdlib 6.0, *)
distributed actor LessHopWorkerImpl: LessHopWorker {
  typealias ActorSystem = FakeNonsendingActorSystem
  distributed func work() -> String { "w" }
  distributed func nudge() {}
  distributed var label: String { "l" }
}

// ==== ------------------------------------------------------------------------
// MARK: 'resolvable proxy adapter' thunk
//
// That adapter is deliberately NOT `@caller_isolated`: it is invoked by the
// hand-built distributed target accessor in IRGen (GenDistributed.cpp), which
// does not pass the implicit `Builtin.ImplicitActor` leading parameter. Until
// that accessor learns the caller-isolated ABI the adapter must stay
// `@concurrent`, matching the TODO in CodeSynthesisDistributedActor.cpp.

// The ordinary caller-side thunk still follows the witness
//
// CHECK-DAG: sil hidden [thunk] [distributed] {{.*}}@$s{{.*}}9ProxyUserC9introduce2toSSAA13LessHopWorker_p_tYaKFTE : $@convention(method) @caller_isolated @async (@sil_isolated @sil_implicit_leading_param @guaranteed Builtin.ImplicitActor,

// The adapter takes `$LessHopWorker` and stays plain `@async`
//
// CHECK-DAG: sil hidden [distributed_proxy_adapter_thunk] {{.*}}@$s{{.*}}9ProxyUserC{{.*}}Adapter$introduce{{.*}} : $@convention(method) @async (@sil_sending @guaranteed $LessHopWorker, @guaranteed ProxyUser) -> (@owned String, @error any Error)
@available(SwiftStdlib 6.0, *)
distributed actor ProxyUser {
  typealias ActorSystem = FakeNonsendingActorSystem
  distributed func introduce(to other: any LessHopWorker) -> String { "x" }
}

// ==== ------------------------------------------------------------------------
// MARK: Generic-system distributed actor
//
// When the actor's `ActorSystem` is generic we don't know at thunk emission
// if we can use the nonsending(nonisolated) path, so we use the legacy shape.
//
// CHECK-DAG: sil hidden [thunk] [distributed] {{.*}}@$s{{.*}}13GenericWorkerC5greetSSyYaKFTE : $@convention(method) @async <ActorSystem where ActorSystem : DistributedActorSystem, {{.*}}> (@guaranteed GenericWorker<ActorSystem>) -> (@owned String, @error any Error)
// CHECK-DAG: sil hidden [thunk] [distributed] {{.*}}@$s{{.*}}13GenericWorkerC4pingyyYaKFTE : $@convention(method) @async <ActorSystem where ActorSystem : DistributedActorSystem, {{.*}}> (@guaranteed GenericWorker<ActorSystem>) -> @error any Error

// The thunk's remote branch reaches `remoteCall` via `witness_method` on
// `DistributedActorSystem`. The slot's ABI is fixed by the protocol -- plain
// `@async`, no implicit leading actor
//
// CHECK-DAG: witness_method $ActorSystem, #DistributedActorSystem.remoteCall {{.*}}: $@convention(witness_method: DistributedActorSystem) @async
// CHECK-DAG: witness_method $ActorSystem, #DistributedActorSystem.remoteCallVoid {{.*}}: $@convention(witness_method: DistributedActorSystem) @async
@available(SwiftStdlib 6.0, *)
distributed actor GenericWorker<ActorSystem>
    where ActorSystem: DistributedActorSystem<any Codable> {
  distributed func greet() -> String { "hi" } // uses 'remoteCall'
  distributed func ping() {}                  // uses 'remoteCallVoid'
}

#if NONISOLATED_DISTRIBUTED_FUNCTIONS
// A `nonisolated(nonsending)` distributed func gets a `@caller_isolated` thunk
// even with a hopping system, so that the thunk's local branch runs the function
// on the caller's isolation. A `@concurrent` one keeps the `@concurrent` thunk.
//
// NONISOLATED-DAG: sil hidden [thunk] [distributed] {{.*}}@$s{{.*}}9StatelessC4echoSSyYaKFTE : $@convention(method) @caller_isolated @async (@sil_isolated @sil_implicit_leading_param @guaranteed Builtin.ImplicitActor, @guaranteed Stateless) -> (@owned String, @error any Error)
// NONISOLATED-DAG: sil hidden [thunk] [distributed] {{.*}}@$s{{.*}}9StatelessC14concurrentEchoSSyYaKFTE : $@convention(method) @async (@guaranteed Stateless) -> (@owned String, @error any Error)

// The distributed accessor of `echo()`, called by `executeDistributedTarget`.
//
// A runtime with `swift_distributed_execute_target_with_isolation` calls the
// accessor on the executor of the isolation it passes, so the accessor calls
// the thunk with that isolation and without an executor switch.
//
// IR-ISOLATED-LABEL: define {{.*}} @"$s{{.*}}9StatelessC4echoSSyYaKFTETF"(
// IR-ISOLATED-NOT: @__swift_async_resume_get_context
// IR-ISOLATED: call {{.*}} @llvm.coro.suspend.async{{.*}}, ptr @"$s{{.*}}9StatelessC4echoSSyYaKFTE", ptr {{%[0-9]+}}, i{{32|64}} {{%[0-9]+}}, i{{32|64}} {{%[0-9]+}},
// IR-ISOLATED-NOT: define {{.*}} @"$s{{.*}}9StatelessC4echoSSyYaKFTETF.1"(
//
// When deploying to an older runtime the accessor can't pass on the caller's
// isolation, so it calls the thunk with no isolation, after a hop to the
// generic executor that matches it.
//
// IR-LEGACY-LABEL: define {{.*}} @"$s{{.*}}9StatelessC4echoSSyYaKFTETF"(
// IR-LEGACY: call {{.*}} @llvm.coro.suspend.async{{.*}}, ptr @__swift_async_resume_get_context, ptr @"$s{{.*}}9StatelessC4echoSSyYaKFTETF.1", ptr {{%[0-9]+}}, i{{32|64}} 0, i{{32|64}} 0,
// IR-LEGACY: call {{.*}} @llvm.coro.suspend.async{{.*}}, ptr @"$s{{.*}}9StatelessC4echoSSyYaKFTE", ptr {{%[0-9]+}}, i{{32|64}} 0, i{{32|64}} 0,
// IR-LEGACY: define {{.*}} @"$s{{.*}}9StatelessC4echoSSyYaKFTETF.1"(
// IR-LEGACY-NEXT: entry:
// IR-LEGACY-NEXT: musttail call swifttailcc void @swift_task_switch(
distributed actor Stateless {
  typealias ActorSystem = FakeActorSystem

  nonisolated(nonsending) distributed func echo() async -> String { "nonsending" }
  @concurrent distributed func concurrentEcho() async -> String { "concurrent" }
}

// A protocol requirement's distributed thunk follows the requirement's own
// isolation, and so does the `$StatelessRequirements` stub. The witness thunks
// adapt each witness to its requirement. `echoRequirement()` is
// `nonisolated(nonsending)` with an isolated witness, `isolatedRequirement()`
// the other way around.
//
// NONISOLATED-DAG: sil hidden [thunk] [distributed] {{.*}}@$s{{.*}}21StatelessRequirementsP{{.*}}ActorStubRzrlE15echoRequirementSSyYaKFTE : $@convention(method) @caller_isolated @async <Self where Self : _DistributedActorStub, Self : StatelessRequirements> (@sil_isolated @sil_implicit_leading_param @guaranteed Builtin.ImplicitActor, @guaranteed Self) -> (@owned String, @error any Error)
// NONISOLATED-DAG: sil hidden [thunk] [distributed] {{.*}}@$s{{.*}}21StatelessRequirementsP{{.*}}ActorStubRzrlE19isolatedRequirementSSyYaKFTE : $@convention(method) @async <Self where Self : _DistributedActorStub, Self : StatelessRequirements> (@guaranteed Self) -> (@owned String, @error any Error)
//
// NONISOLATED-DAG: sil hidden [thunk] [distributed] {{.*}}@$s{{.*}}14MixedWitnessesC15echoRequirementSSyYaKFTE : $@convention(method) @async (@guaranteed MixedWitnesses) -> (@owned String, @error any Error)
// NONISOLATED-DAG: sil private [transparent] [distributed_thunk] [ossa] @$s{{.*}}14MixedWitnessesCAA21StatelessRequirementsA2aDP15echoRequirementSSyYaKFTWTE : $@convention(witness_method: StatelessRequirements) @caller_isolated @async (@sil_isolated @sil_implicit_leading_param @guaranteed Builtin.ImplicitActor, @guaranteed MixedWitnesses) -> (@owned String, @error any Error)
//
// NONISOLATED-DAG: sil hidden [thunk] [distributed] {{.*}}@$s{{.*}}14MixedWitnessesC19isolatedRequirementSSyYaKFTE : $@convention(method) @caller_isolated @async (@sil_isolated @sil_implicit_leading_param @guaranteed Builtin.ImplicitActor, @guaranteed MixedWitnesses) -> (@owned String, @error any Error)
// NONISOLATED-DAG: sil private [transparent] [distributed_thunk] [ossa] @$s{{.*}}14MixedWitnessesCAA21StatelessRequirementsA2aDP19isolatedRequirementSSyYaKFTWTE : $@convention(witness_method: StatelessRequirements) @async (@guaranteed MixedWitnesses) -> (@owned String, @error any Error)
// NONISOLATED-DAG: sil private [transparent] [thunk] [ossa] @$s{{.*}}14MixedWitnessesCAA21StatelessRequirementsA2aDP19isolatedRequirementSSyYaFTW : $@convention(witness_method: StatelessRequirements) @async (@sil_isolated @guaranteed MixedWitnesses) -> @owned String
@Resolvable
protocol StatelessRequirements: DistributedActor where ActorSystem == FakeActorSystem {
  nonisolated(nonsending) distributed func echoRequirement() async -> String
  distributed func isolatedRequirement() async -> String
}

distributed actor MixedWitnesses: StatelessRequirements {
  typealias ActorSystem = FakeActorSystem

  distributed func echoRequirement() async -> String { "isolated witness" }
  nonisolated(nonsending) distributed func isolatedRequirement() async -> String { "nonsending witness" }
}

// The 'self' of a nonisolated distributed func is known to be local, so calls
// on it invoke the isolated target directly rather than its distributed thunk
//
// KNOWNLOCAL-LABEL: sil hidden {{.*}}@$s{{.*}}10KnownLocalC11callsTargetyyYaF :
// KNOWNLOCAL-NOT: FTE
// KNOWNLOCAL: {{(class_method|function_ref)}} {{.*}}target
// KNOWNLOCAL-NOT: FTE
// KNOWNLOCAL: } // end sil function '$s{{.*}}10KnownLocalC11callsTargetyyYaF'
//
// KNOWNLOCAL-LABEL: sil hidden {{.*}}@$s{{.*}}10KnownLocalC21concurrentCallsTargetyyYaF :
// KNOWNLOCAL-NOT: FTE
// KNOWNLOCAL: {{(class_method|function_ref)}} {{.*}}target
// KNOWNLOCAL-NOT: FTE
// KNOWNLOCAL: } // end sil function '$s{{.*}}10KnownLocalC21concurrentCallsTargetyyYaF'
//
// Local-only storage is accessed directly, without checking for a remote actor
//
// KNOWNLOCAL-LABEL: sil hidden {{.*}}@$s{{.*}}10KnownLocalC10readsStateSiyYaF :
// KNOWNLOCAL-NOT: __isRemoteActor
// KNOWNLOCAL: ref_element_addr {{.*}}, #KnownLocal.state
// KNOWNLOCAL-NOT: __isRemoteActor
// KNOWNLOCAL: } // end sil function '$s{{.*}}10KnownLocalC10readsStateSiyYaF'
distributed actor KnownLocal {
  typealias ActorSystem = FakeActorSystem

  nonisolated let state: Int = 0

  distributed func target() {}

  nonisolated(nonsending) distributed func callsTarget() async {
    await self.target()
  }

  @concurrent distributed func concurrentCallsTarget() async {
    await self.target()
  }

  nonisolated(nonsending) distributed func readsState() async -> Int {
    self.state
  }
}
#endif
