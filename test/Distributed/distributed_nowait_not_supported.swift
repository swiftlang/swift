// RUN: %empty-directory(%t)
// RUN: %target-swift-frontend-emit-module -emit-module-path %t/FakeDistributedActorSystems.swiftmodule -module-name FakeDistributedActorSystems -target %target-swift-6.2-abi-triple -disable-availability-checking %S/Inputs/FakeDistributedActorSystems.swift
// RUN: %target-swift-frontend -typecheck -verify -target %target-swift-6.2-abi-triple -disable-availability-checking -enable-experimental-feature OnewayCalls -I %t %s
// RUN: %target-swift-frontend -emit-silgen -target %target-swift-6.2-abi-triple -disable-availability-checking -enable-experimental-feature OnewayCalls -I %t %s -module-name main -D SILGEN | %FileCheck %s

// REQUIRES: concurrency
// REQUIRES: distributed
// REQUIRES: swift_feature_OnewayCalls

// TODO: 'nowait' of distributed calls is not supported yet

import Distributed
import FakeDistributedActorSystems

typealias DefaultDistributedActorSystem = FakeActorSystem

distributed actor Greeter {
  distributed func hello() {}

  func local() {}

#if !SILGEN
  func nowaitToSelf() {
    // A non-distributed method on the actor's own, known to be local, 'self'
    // can be sent like on any actor
    nowait self.local()

    // expected-error@+1:5{{'nowait' of distributed instance method 'hello()' is not supported yet}}
    nowait self.hello()
  }
#endif
}

#if !SILGEN
func nowaitDistributed(_ greeter: Greeter) async throws {
  // expected-error@+1:3{{'nowait' of distributed instance method 'hello()' is not supported yet}}
  nowait greeter.hello()
}
#endif

// ==== -----------------------------------------------------------------------
// MARK: 'isolated' distributed actor parameters

// A distributed actor which is known to be local can be passed to an
// 'isolated' parameter, just like in an 'await' of the call, and the task of
// the 'nowait' starts on the actor's executor

// expected-note@+1:6{{calls to global function 'isolatedGreeter' from outside of its actor context are implicitly asynchronous}}
func isolatedGreeter(_ greeter: isolated Greeter) async {}
func isolatedDistributedActor(_ actor: isolated any DistributedActor) async {}

extension Greeter {
  // The executor of a local distributed actor, the same as for a hop to it
  // CHECK-LABEL: sil hidden [ossa] @$s4main7GreeterC18nowaitIsolatedSelfyyF :
  // CHECK: [[EXEC:%.*]] = builtin "buildDefaultActorExecutorRef"<Greeter>
  // CHECK: [[SOME_EXEC:%.*]] = enum $Optional<Builtin.Executor>, #Optional.some!enumelt, [[EXEC]]
  // CHECK: builtin "createAsyncTask"({{%.*}}, [[SOME_EXEC]],
  // CHECK: [[EXEC:%.*]] = extract_executor
  // CHECK: [[SOME_EXEC:%.*]] = enum $Optional<Builtin.Executor>, #Optional.some!enumelt, [[EXEC]]
  // CHECK: builtin "createAsyncTask"({{%.*}}, [[SOME_EXEC]],
  // CHECK: } // end sil function '$s4main7GreeterC18nowaitIsolatedSelfyyF'
  func nowaitIsolatedSelf() {
    nowait isolatedGreeter(self)
    nowait isolatedDistributedActor(self)
  }
}

// CHECK-LABEL: sil private [closure] [ossa] @$s4main15nowaitWhenLocalyyAA7GreeterCYaFyADYiYaYbXEfU_ :
// CHECK: [[EXEC:%.*]] = builtin "buildDefaultActorExecutorRef"<Greeter>
// CHECK: [[SOME_EXEC:%.*]] = enum $Optional<Builtin.Executor>, #Optional.some!enumelt, [[EXEC]]
// CHECK: builtin "createAsyncTask"({{%.*}}, [[SOME_EXEC]],
// CHECK: } // end sil function '$s4main15nowaitWhenLocalyyAA7GreeterCYaFyADYiYaYbXEfU_'
func nowaitWhenLocal(_ greeter: Greeter) async {
  _ = await greeter.whenLocal { local in
    nowait isolatedGreeter(local)
  }
}

#if !SILGEN
func nowaitPotentiallyRemote(_ greeter: Greeter) {
  // expected-error@+1:10{{only 'distributed' instance methods can be called on a potentially remote distributed actor}}
  nowait isolatedGreeter(greeter)
}
#endif
