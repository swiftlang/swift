// RUN: %empty-directory(%t)
// RUN: %target-swift-frontend-emit-module -emit-module-path %t/FakeDistributedActorSystems.swiftmodule -module-name FakeDistributedActorSystems -target %target-swift-5.7-abi-triple %S/Inputs/FakeDistributedActorSystems.swift
// RUN: %target-swift-frontend -module-name no_to_arg_leaks -emit-silgen -target %target-swift-5.7-abi-triple -I %t %s | %FileCheck %s

// UNSUPPORTED: back_deploy_concurrency
// REQUIRES: concurrency
// REQUIRES: distributed

// REQUIRES: CPU=x86_64 || CPU=arm64

// UNSUPPORTED: OS=windows-msvc

import Distributed
import FakeDistributedActorSystems

@available(SwiftStdlib 5.5, *)
typealias DefaultDistributedActorSystem = FakeActorSystem

final class SomeClass<T>: Sendable, Codable {
  init() {}
}

struct S<T> : Codable {
  var data: SomeClass<T>
}


class Sentinel {
  let str: String = ""
}

struct InnerStruct1 {
  let sentinel: Sentinel
  let innerStruct2: InnerStruct2

  init() {
    self.sentinel = Sentinel()
    self.innerStruct2 = InnerStruct2()
  }
}

struct InnerStruct2 {
  let sentinel: Sentinel

  init() {
    self.sentinel = Sentinel()
  }
}

enum InnerEnum {
  case v1(String)
  case v2(InnerStruct1)
}

struct ArgumentType: Codable {
  let sentinel: Sentinel
  let value: Int
  let innerEnum: InnerEnum

  init() {
    self.sentinel = Sentinel()
    self.value = 100
    self.innerEnum = .v2(InnerStruct1())
  }

  init(from decoder: Decoder) throws {
    fatalError("Not implemented")
  }

  func encode(to encoder: Encoder) throws {}
}

// The decoded arguments are destroyed after the call of the target, on both
// the normal and the error path, by the accessor body.
distributed actor Greeter {
  // CHECK-LABEL: sil private [distributed_thunk] [ossa] @$s15no_to_arg_leaks7GreeterC5test1yyAA9SomeClassCyxGYaKlFTETwF :
  // CHECK: [[ARG:%.*]] = alloc_stack $SomeClass<τ_0_0>
  // CHECK: function_ref @$s15no_to_arg_leaks7GreeterC5test1yyAA9SomeClassCyxGYaKlFTE :
  // CHECK-NEXT: try_apply {{.*}}, normal [[NORMAL:bb[0-9]+]], error [[ERROR:bb[0-9]+]]
  // CHECK: [[ERROR]]({{.*}}):
  // CHECK: destroy_addr [[ARG]]
  // CHECK-NEXT: dealloc_stack [[ARG]]
  // CHECK: [[NORMAL]]({{.*}}):
  // CHECK: destroy_addr [[ARG]]
  // CHECK-NEXT: dealloc_stack [[ARG]]
  distributed func test1<T>(_: SomeClass<T>) {
  }

  // CHECK-LABEL: sil private [distributed_thunk] [ossa] @$s15no_to_arg_leaks7GreeterC5test2yyAA1SVyxGYaKlFTETwF :
  // CHECK: [[ARG:%.*]] = alloc_stack $S<τ_0_0>
  // CHECK: function_ref @$s15no_to_arg_leaks7GreeterC5test2yyAA1SVyxGYaKlFTE :
  // CHECK-NEXT: try_apply {{.*}}, normal [[NORMAL:bb[0-9]+]], error [[ERROR:bb[0-9]+]]
  // CHECK: [[ERROR]]({{.*}}):
  // CHECK: destroy_addr [[ARG]]
  // CHECK-NEXT: dealloc_stack [[ARG]]
  // CHECK: [[NORMAL]]({{.*}}):
  // CHECK: destroy_addr [[ARG]]
  // CHECK-NEXT: dealloc_stack [[ARG]]
  distributed func test2<T>(_: S<T>) {}

  // CHECK-LABEL: sil private [distributed_thunk] [ossa] @$s15no_to_arg_leaks7GreeterC5test3yyAA12ArgumentTypeVYaKFTETwF :
  // CHECK: [[ARG:%.*]] = alloc_stack $ArgumentType
  // CHECK: function_ref @$s15no_to_arg_leaks7GreeterC5test3yyAA12ArgumentTypeVYaKFTE :
  // CHECK-NEXT: try_apply {{.*}}, normal [[NORMAL:bb[0-9]+]], error [[ERROR:bb[0-9]+]]
  // CHECK: [[ERROR]]({{.*}}):
  // CHECK: destroy_addr [[ARG]]
  // CHECK-NEXT: dealloc_stack [[ARG]]
  // CHECK: [[NORMAL]]({{.*}}):
  // CHECK: destroy_addr [[ARG]]
  // CHECK-NEXT: dealloc_stack [[ARG]]
  distributed func test3(_: ArgumentType) {}
}

func test() async throws {
  let system = DefaultDistributedActorSystem()

  let local = Greeter(actorSystem: system)
  let ref = try Greeter.resolve(id: local.id, using: system)

  try await ref.test1(SomeClass<Int>())
  try await ref.test2(S(data: SomeClass<Int>()))
  try await ref.test3(.init())
}
