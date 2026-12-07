// RUN: %empty-directory(%t)
// RUN: %target-swift-frontend -typecheck %s -module-name Lib -enable-library-evolution -emit-module-interface-path %t/Lib.swiftinterface -enable-experimental-distributed -enable-distributed-silgen-accessors -target %target-swift-5.7-abi-triple
// RUN: %FileCheck %s --implicit-check-not=enable-distributed-silgen-accessors < %t/Lib.swiftinterface

// REQUIRES: concurrency
// REQUIRES: distributed

// -enable-distributed-silgen-accessors only affects code generation, it is not
// recorded in the flags of module interfaces

// CHECK: swift-module-flags:{{.*}} -enable-experimental-distributed

import Distributed

public distributed actor Greeter {
  public typealias ActorSystem = LocalTestingDistributedActorSystem
  public distributed func greet() -> String { "" }
}
