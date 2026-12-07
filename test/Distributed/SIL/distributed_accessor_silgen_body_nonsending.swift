// RUN: %empty-directory(%t)
// RUN: %target-swift-frontend-emit-module -emit-module-path %t/FakeDistributedActorSystems.swiftmodule -module-name FakeDistributedActorSystems -target %target-swift-6.0-abi-triple %S/../Inputs/FakeDistributedActorSystems.swift
// RUN: %target-swift-frontend-emit-module -emit-module-path %t/FakeNonsendingActorSystems.swiftmodule -module-name FakeNonsendingActorSystems -target %target-swift-6.0-abi-triple -I %t %S/../Inputs/FakeNonsendingActorSystems.swift
// RUN: %target-swift-emit-silgen %s -module-name main -enable-distributed-silgen-accessors -target %target-swift-6.0-abi-triple -I %t | %FileCheck %s
// RUN: %target-swift-frontend -emit-sil -O %s -module-name main -enable-distributed-silgen-accessors -target %target-swift-6.0-abi-triple -I %t | %FileCheck %s --check-prefix=OPT
// RUN: %target-swift-frontend -emit-ir %s -module-name main -enable-distributed-silgen-accessors -target %target-swift-6.0-abi-triple -I %t | %FileCheck %s --check-prefix=IR-LEGACY
// RUN: %target-swift-frontend -emit-ir %s -module-name main -enable-distributed-silgen-accessors -target %target-future-triple -I %t | %FileCheck %s --check-prefix=IR-ISOLATED

// REQUIRES: concurrency
// REQUIRES: distributed

// With -enable-distributed-silgen-accessors, the body of the accessor of a
// `nonisolated(nonsending)` distributed thunk takes the isolation to enter the
// thunk on. It hops to it after decoding the arguments, the thunk does not
// hop by itself.

import Distributed
import FakeDistributedActorSystems
import FakeNonsendingActorSystems

distributed actor Greeter {
  typealias ActorSystem = FakeNonsendingRoundtripActorSystem

  // CHECK-LABEL: sil private [distributed] [ossa] @$s4main7GreeterC5helloyS2SYaKFTETwF : $@convention(thin) @async <τ_0_0 where τ_0_0 : DistributedTargetInvocationDecoder> (@inout τ_0_0, Builtin.RawPointer, @guaranteed Greeter, @guaranteed Optional<any Actor>) -> @error any Error {
  // CHECK: bb0({{%.*}} : $*τ_0_0, {{%.*}} : $Builtin.RawPointer, [[SELF:%.*]] : @guaranteed $Greeter, [[ISOLATION:%.*]] : @guaranteed $Optional<any Actor>):
  // CHECK:   [[ARG:%.*]] = alloc_stack $String
  // CHECK:   try_apply {{%.*}}<String>([[ARG]], {{%.*}})
  // CHECK:   hop_to_executor [[ISOLATION]]
  // CHECK:   [[IMPLICIT:%.*]] = unchecked_value_cast [[ISOLATION]] to $Builtin.ImplicitActor
  // CHECK:   [[THUNK:%.*]] = function_ref @$s4main7GreeterC5helloyS2SYaKFTE :
  // CHECK-NEXT:   try_apply [[THUNK]]([[IMPLICIT]], {{%.*}}, [[SELF]])
  // CHECK: } // end sil function '$s4main7GreeterC5helloyS2SYaKFTETwF'

  // The hop is not removed, the thunk is entered on the caller's executor
  // OPT-LABEL: sil private [distributed] @$s4main7GreeterC5helloyS2SYaKFTETwF :
  // OPT:   hop_to_executor
  // OPT: } // end sil function '$s4main7GreeterC5helloyS2SYaKFTETwF'
  distributed func hello(_ s: String) -> String { s }
}

// Without `swift_distributed_execute_target_with_isolation`, the accessor has
// no isolated parameter, the body is passed nil and hops to the generic
// executor
// IR-LEGACY-LABEL: define {{.*}} @"$s4main7GreeterC5helloyS2SYaKFTETF"(ptr swiftasync %0, ptr noalias %1, ptr %2, ptr %3, ptr %4, ptr %5, i64 %6, ptr %7, ptr %8, ptr %9)
// IR-LEGACY: call {{.*}} @"$s4main7GreeterC5helloyS2SYaKFTETwF"(ptr swiftasync {{%.*}}, ptr noalias %1, ptr %3, ptr %7, ptr null, ptr null, ptr %8, ptr %9)
// IR-LEGACY: }

// Otherwise the isolated parameter of the accessor is passed to the body
// IR-ISOLATED-LABEL: define {{.*}} @"$s4main7GreeterC5helloyS2SYaKFTETF"(ptr swiftasync %0, ptr noalias %1, ptr %2, ptr %3, ptr %4, ptr %5, i64 %6, ptr %7, ptr %8, ptr %9, ptr %10, ptr %11)
// IR-ISOLATED: call {{.*}} @"$s4main7GreeterC5helloyS2SYaKFTETwF"(ptr swiftasync {{%.*}}, ptr noalias %1, ptr %3, ptr %7, ptr %8, ptr %9, ptr %10, ptr %11)
// IR-ISOLATED: }
