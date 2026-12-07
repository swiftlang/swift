// RUN: %empty-directory(%t)
// RUN: %target-swift-frontend-emit-module -emit-module-path %t/FakeDistributedActorSystems.swiftmodule -module-name FakeDistributedActorSystems -target %target-swift-6.0-abi-triple %S/../Inputs/FakeDistributedActorSystems.swift
// RUN: %target-swift-emit-silgen %s -module-name main -enable-distributed-silgen-accessors -target %target-swift-6.0-abi-triple -plugin-path %swift-plugin-dir -I %t | %FileCheck %s
// RUN: %target-swift-frontend -emit-ir %s -module-name main -enable-distributed-silgen-accessors -target %target-swift-6.0-abi-triple -plugin-path %swift-plugin-dir -I %t | %FileCheck %s --check-prefix=IR

// REQUIRES: concurrency
// REQUIRES: distributed
// REQUIRES: swift_swift_parser

// With -enable-distributed-silgen-accessors, the body of the accessor of a
// distributed target with a `@Resolvable` protocol parameter or result calls
// the resolvable proxy adapter thunk of the target, which takes and returns
// the proxy stub type `$P`, like the runtime decodes and expects it.

import Distributed
import FakeDistributedActorSystems

typealias DefaultDistributedActorSystem = FakeRoundtripActorSystem

@Resolvable
protocol Greeter: DistributedActor where ActorSystem == FakeRoundtripActorSystem {
  distributed func greet(_ g: any Greeter) -> String
  distributed func echo(_ g: any Greeter) -> any Greeter
}

distributed actor GreeterImpl: Greeter {
  // CHECK-LABEL: sil private [distributed] [ossa] @$s4main11GreeterImplC5greetySSAA0B0_pYaKFTETwF : $@convention(thin) @async <τ_0_0 where τ_0_0 : DistributedTargetInvocationDecoder> (@inout τ_0_0, Builtin.RawPointer, @guaranteed GreeterImpl) -> @error any Error {
  // CHECK:   [[ARG:%.*]] = alloc_stack $$Greeter
  // CHECK:   try_apply {{%.*}}<$Greeter>([[ARG]], {{%.*}})
  // CHECK:   [[ADAPTER:%.*]] = function_ref @$s4main11GreeterImplC30$distributedProxyAdapter$greetySSAA01$B0CYaKF :
  // CHECK-NEXT:   try_apply [[ADAPTER]]({{%.*}}, {{%.*}})
  // CHECK: } // end sil function '$s4main11GreeterImplC5greetySSAA0B0_pYaKFTETwF'
  distributed func greet(_ g: any Greeter) -> String { "" }

  // The result buffer holds a `$Greeter`
  // CHECK-LABEL: sil private [distributed] [ossa] @$s4main11GreeterImplC4echoyAA0B0_pAaE_pYaKFTETwF :
  // CHECK:   [[RESULT:%.*]] = pointer_to_address {{%.*}} to [strict] $*$Greeter
  // CHECK:   [[ADAPTER:%.*]] = function_ref @$s4main11GreeterImplC29$distributedProxyAdapter$echoyAA01$B0CAFYaKF :
  // CHECK-NEXT:   try_apply [[ADAPTER]]({{%.*}}, {{%.*}})
  // CHECK:   store {{%.*}} to [init] [[RESULT]]
  // CHECK: } // end sil function '$s4main11GreeterImplC4echoyAA0B0_pAaE_pYaKFTETwF'
  distributed func echo(_ g: any Greeter) -> any Greeter { g }
}

// IR-LABEL: define {{.*}} @"$s4main11GreeterImplC5greetySSAA0B0_pYaKFTETF"(
// IR: call {{.*}} @"$s4main11GreeterImplC5greetySSAA0B0_pYaKFTETwF"(
// IR: }
// IR-LABEL: define {{.*}} @"$s4main11GreeterImplC4echoyAA0B0_pAaE_pYaKFTETF"(
// IR: call {{.*}} @"$s4main11GreeterImplC4echoyAA0B0_pAaE_pYaKFTETwF"(
// IR: }
