// RUN: %empty-directory(%t)
// RUN: %target-swift-frontend-emit-module -emit-module-path %t/FakeDistributedActorSystems.swiftmodule -module-name FakeDistributedActorSystems -target %target-swift-5.7-abi-triple %S/Inputs/FakeDistributedActorSystems.swift
// RUN: %target-swift-frontend -typecheck -verify -target %target-swift-5.7-abi-triple -enable-experimental-feature OnewayCalls -I %t %s

// REQUIRES: concurrency
// REQUIRES: distributed
// REQUIRES: swift_feature_OnewayCalls

// Remote-capable 'nowait' requires 'try nowait' and works in synchronous
// functions; on a known-local ('isolated') actor plain 'nowait' does not
// throw (R8, P:714-723).

import Distributed
import FakeDistributedActorSystems

typealias DefaultDistributedActorSystem = FakeRoundtripActorSystem

@available(SwiftStdlib 6.6, *)
distributed actor Worker {
  @oneway distributed func stop() {}
  @oneway distributed func stopAsync() async {}

  func localMethod() {
    nowait self.stop()
    nowait self.stopAsync()
  }
}

@available(SwiftStdlib 6.6, *)
func syncCaller(_ worker: Worker) throws {
  // OK in synchronous throwing function
  try nowait worker.stop()
  try nowait worker.stopAsync()

  // Missing 'try'
  // expected-error@+4:10{{call can throw but is not marked with 'try'}}
  // expected-note@+3:10{{did you mean to use 'try'?}}
  // expected-note@+2:10{{did you mean to handle error as optional value?}}
  // expected-note@+1:10{{did you mean to disable error propagation?}}
  nowait worker.stop()
}

@available(SwiftStdlib 6.6, *)
func isolatedCaller(_ worker: isolated Worker) {
  // Known-local: does not throw
  nowait worker.stop()
  nowait worker.stopAsync()

  // expected-warning@+1:3{{no calls to throwing functions occur within 'try' expression}}
  try nowait worker.stop()
}

@available(SwiftStdlib 6.6, *)
func optionalChainCaller(_ worker: Worker?) throws {
  try nowait worker?.stop()
  try nowait worker?.stopAsync()
}
