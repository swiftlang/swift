// RUN: %target-swift-emit-silgen %s -enable-experimental-distributed -target %target-swift-5.7-abi-triple | %FileCheck %s
// REQUIRES: concurrency
// REQUIRES: distributed

import Distributed

distributed actor DA {
  typealias ActorSystem = LocalTestingDistributedActorSystem
}

extension DA {
  // CHECK-LABEL: sil hidden [thunk] [distributed] [ref_adhoc_requirement_witness "$s11Distributed29LocalTestingInvocationDecoderC18decodeNextArgumentxyKSeRzSERzlF"] [ossa] @$s17distributed_thunk2DAC1fyyYaKFTE : $@convention(method) @async (@guaranteed DA) -> @error any Error {
  // CHECK: function_ref @swift_distributed_actor_is_remote

  // Call the actor function
  // CHECK: function_ref @$s17distributed_thunk2DAC1fyyF : $@convention(method) (@sil_isolated @guaranteed DA) -> ()

  distributed func f() { }
}

protocol ServerProto {
  func doSomething() async throws
}

extension DA: ServerProto {
  // CHECK-LABEL: sil private [transparent] [thunk] [ossa] @$s17distributed_thunk2DACAA11ServerProtoA2aDP11doSomethingyyYaKFTW : $@convention(witness_method: ServerProto) @async (@in_guaranteed DA) -> @error any Error
  // TODO: we do hop here actually; ...-NOT: hop_to_executor
  // CHECK: function_ref @$s17distributed_thunk2DAC11doSomethingyyYaKFTE
  // CHECK: return
  distributed func doSomething() { }
}

distributed actor DA2: ServerProto {
  typealias ActorSystem = LocalTestingDistributedActorSystem

  // CHECK-LABEL: sil private [transparent] [thunk] [ossa] @$s17distributed_thunk3DA2CAA11ServerProtoA2aDP11doSomethingyyYaKFTW : $@convention(witness_method: ServerProto) @async (@in_guaranteed DA2) -> @error any Error
  // CHECK-NOT: hop_to_executor
  // CHECK-NOT: return
  // CHECK: function_ref @$s17distributed_thunk3DA2C11doSomethingyyYaKFTE
  distributed func doSomething() async { }
}

distributed actor DA3: ServerProto {
  typealias ActorSystem = LocalTestingDistributedActorSystem

  // CHECK-LABEL: sil private [transparent] [thunk] [ossa] @$s17distributed_thunk3DA3CAA11ServerProtoA2aDP11doSomethingyyYaKFTW
  // CHECK-NOT: hop_to_executor
  // CHECK-NOT: return
  // CHECK: function_ref @$s17distributed_thunk3DA3C11doSomethingyyYaKFTE
  distributed func doSomething() async throws { }
}

distributed actor DA4: ServerProto {
  typealias ActorSystem = LocalTestingDistributedActorSystem

  // CHECK-LABEL: sil private [transparent] [thunk] [ossa] @$s17distributed_thunk3DA4CAA11ServerProtoA2aDP11doSomethingyyYaKFTW
  // TODO: we do hop here actually; ...-NOT: hop_to_executor
  // CHECK-NOT: return
  // CHECK: function_ref @$s17distributed_thunk3DA4C11doSomethingyyYaKFTE
  distributed func doSomething() throws { }
}

protocol Server2: DistributedActor {
  distributed func sayHello()
}

extension Server2 where ActorSystem == LocalTestingDistributedActorSystem {
  // CHECK-LABEL: sil hidden [thunk] [distributed] [ref_adhoc_requirement_witness "$s11Distributed29LocalTestingInvocationDecoderC18decodeNextArgumentxyKSeRzSERzlF"] [ossa] @$s17distributed_thunk7Server2PAA11Distributed012LocalTestingD11ActorSystemC0gH0RtzrlE8sayHelloyyYaKFTE
  // CHECK-NOT: return
  // CHECK: function_ref @swift_distributed_actor_is_remote
  distributed func sayHello() { /* default impl */ }

  // CHECK-LABEL: sil hidden [distributed] [ossa] @$s17distributed_thunk7Server2PAA11Distributed012LocalTestingD11ActorSystemC0gH0RtzrlE8sayHelloyyF
  // CHECK-NOT: swift_distributed_actor_is_remote
  // CHECK: return
}

distributed actor DA5: Server2 {
  typealias ActorSystem = LocalTestingDistributedActorSystem
  // uses default impl

  // CHECK-LABEL: sil private [transparent] [thunk] [ossa] @$s17distributed_thunk3DA5CAA7Server2A2aDP8sayHelloyyFTW
  // CHECK: function_ref @$s17distributed_thunk7Server2PAA11Distributed012LocalTestingD11ActorSystemC0gH0RtzrlE8sayHelloyyF

  // CHECK-LABEL: sil private [transparent] [distributed_thunk] [ossa] @$s17distributed_thunk3DA5CAA7Server2A2aDP8sayHelloyyYaKFTWTE
  // CHECK: function_ref @$s17distributed_thunk7Server2PAA11Distributed012LocalTestingD11ActorSystemC0gH0RtzrlE8sayHelloyyYaKFTE
}

// The actor system can be a dependent member type rather than a concrete
// type or a generic parameter. There is no concrete decoder in that case, so
// the thunk does not reference a `decodeNextArgument` ad-hoc requirement
// witness.
protocol HasSystem: DistributedActor
    where ActorSystem: DistributedActorSystem<any Codable> {}

distributed actor DependentSystem<Base: HasSystem> {
  typealias ActorSystem = Base.ActorSystem

  init(_ base: Base) {
    self.actorSystem = base.actorSystem
  }

  // CHECK-LABEL: sil hidden [thunk] [distributed] [ossa] @$s17distributed_thunk15DependentSystemC5helloyyYaKFTE :
  // CHECK: function_ref @swift_distributed_actor_is_remote
  distributed func hello() { }
}

protocol LocalWorker: DistributedActor {
  func localWork() async
}

// A local-only requirement is isolated to the actor, so a nonisolated(nonsending)
// witness is given it as `any Actor` (rdar://193168161).
distributed actor NonsendingLocalWitness: LocalWorker {
  typealias ActorSystem = LocalTestingDistributedActorSystem

  // CHECK-LABEL: sil private [transparent] [thunk] [ossa] @$s17distributed_thunk22NonsendingLocalWitnessCAA0D6WorkerA2aDP9localWorkyyYaFTW : $@convention(witness_method: LocalWorker) @async (@sil_isolated @guaranteed NonsendingLocalWitness) -> () {
  // CHECK: bb0([[SELF:%.*]] : @guaranteed $NonsendingLocalWitness):
  // CHECK:   [[SELF_COPY:%.*]] = copy_value [[SELF]]
  // CHECK:   [[ERASED:%.*]] = init_existential_ref [[SELF_COPY]] : $NonsendingLocalWitness : $NonsendingLocalWitness, $any Actor
  // CHECK:   [[OPT:%.*]] = enum $Optional<any Actor>, #Optional.some!enumelt, [[ERASED]]
  // CHECK:   [[OPT_B:%.*]] = begin_borrow [[OPT]]
  // CHECK:   [[ISOLATION:%.*]] = unchecked_value_cast [[OPT_B]] to $Builtin.ImplicitActor
  // CHECK:   hop_to_executor [[ISOLATION]]
  // CHECK:   apply {{%.*}}([[ISOLATION]], [[SELF]]) : $@convention(method) @caller_isolated @async (@sil_isolated @sil_implicit_leading_param @guaranteed Builtin.ImplicitActor, @guaranteed NonsendingLocalWitness) -> ()
  // CHECK: } // end sil function '$s17distributed_thunk22NonsendingLocalWitnessCAA0D6WorkerA2aDP9localWorkyyYaFTW'
  nonisolated(nonsending) func localWork() async {}
}
