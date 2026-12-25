// RUN: %empty-directory(%t)

// RUN: %target-swift-frontend -emit-module -parse-as-library -language-mode 5 -enable-library-evolution -target %target-swift-5.7-abi-triple -enable-experimental-feature OnewayCalls -module-name OnewayLib -emit-module-interface-path %t/OnewayLib.swiftinterface -emit-module-path %t/OnewayLib.swiftmodule %s
// RUN: %target-swift-frontend -typecheck-module-from-interface %t/OnewayLib.swiftinterface -target %target-swift-5.7-abi-triple -module-name OnewayLib
// RUN: %FileCheck %s --input-file %t/OnewayLib.swiftinterface

// Both the binary module and the module interface keep '@oneway', which is a
// declaration attribute, so a client still sees it.
// RUN: %target-swift-frontend -typecheck -verify -target %target-swift-5.7-abi-triple -enable-experimental-feature OnewayCalls -D CLIENT -I %t %s
// RUN: rm %t/OnewayLib.swiftmodule
// RUN: %target-swift-frontend -typecheck -verify -target %target-swift-5.7-abi-triple -enable-experimental-feature OnewayCalls -D CLIENT -I %t %s

// REQUIRES: concurrency
// REQUIRES: distributed
// REQUIRES: swift_feature_OnewayCalls

#if !CLIENT

import Distributed

// CHECK: public protocol Worker : Distributed::DistributedActor where Self.ActorSystem : Distributed::DistributedOnewayActorSystem {
@available(SwiftStdlib 6.6, *)
public protocol Worker: DistributedActor where ActorSystem: DistributedOnewayActorSystem {
  // CHECK: #if compiler(>=5.3) && $OnewayCalls
  // CHECK-NEXT: @oneway distributed func tick()
  // CHECK-NEXT: #endif
  @oneway distributed func tick()

  // CHECK: #if compiler(>=5.3) && $OnewayCalls
  // CHECK-NEXT: @oneway distributed func log(_ line: Swift::String) async
  // CHECK-NEXT: #endif
  @oneway distributed func log(_ line: String) async

  // A plain distributed requirement
  // CHECK: distributed func status()
  distributed func status()
}

#else

import Distributed
import OnewayLib

@available(SwiftStdlib 6.6, *)
func client(_ worker: any Worker) async throws {
  // '@oneway' is preserved across the module interface, so 'nowait' of a
  // non-'@oneway' requirement gets the R7 error rather than "not supported yet".
  nowait worker.status()
  // expected-error@-1:3{{'nowait' of distributed instance method 'status()' requires it to be '@oneway'}}
  // expected-note@-2:3{{use 'try await' to call distributed instance method 'status()' and wait for its reply}}{{3-9=try await}}

  try nowait worker.tick()
  try nowait worker.log("line")
  try await worker.tick()
  try await worker.log("line")
  try await worker.status()
}

#endif
