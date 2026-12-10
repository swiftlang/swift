// RUN: %empty-directory(%t)
// RUN: %target-swift-frontend-emit-module -emit-module-path %t/FakeDistributedActorSystems.swiftmodule -module-name FakeDistributedActorSystems -target %target-swift-5.7-abi-triple %S/Inputs/FakeDistributedActorSystems.swift
// RUN: %target-swift-frontend -module-name main -emit-ir -O -target %target-swift-5.7-abi-triple -I %t %s -o %t/out.ll
// RUN: %FileCheck %s < %t/out.ll
// RUN: %FileCheck %s --check-prefix=BODY < %t/out.ll

// REQUIRES: concurrency
// REQUIRES: distributed
// REQUIRES: CPU=x86_64 || CPU=arm64
// The CHECK lines match the Darwin ObjC-runtime metadata accessor (object_getClass);
// on non-ObjC targets the accessor loads the isa directly and -O erases the derivation
// REQUIRES: objc_interop
// UNSUPPORTED: OS=windows-msvc
// UNSUPPORTED: back_deploy_concurrency

import Distributed
import FakeDistributedActorSystems

typealias DefaultDistributedActorSystem = FakeActorSystem

protocol Greeter: DistributedActor where ActorSystem == FakeActorSystem {
  distributed func greet() -> String
}

distributed actor Impl: Greeter {
  distributed func greet() -> String { "hi" }
}

// The accessor for the bare protocol requirement `Greeter.greet`.
// CHECK-LABEL: define{{.*}}@"$s4main7GreeterP5greetSSyYaKFTETF"

// The actor's type metadata is derived from the actor instance via object_getClass,
// and the conformance to the protocol is looked up from that metadata.
// CHECK: [[META:%.*]] = {{(tail )?}}call ptr @object_getClass(ptr [[SELF:%[0-9]+]])
// CHECK: [[WT:%.*]] = {{(tail )?}}call ptr @swift_conformsToProtocol{{2?}}(ptr [[META]], ptr {{.*}}@"$s4main7GreeterMp")

// Both bind `Self` of the accessor body, which performs the witness_method call.
// CHECK: musttail call swifttailcc void @"$s4main7GreeterP5greetSSyYaKFTETwF"(ptr {{.*}}swiftasync {{%[0-9]+}}, ptr {{.*}}, ptr {{.*}}, ptr [[SELF]], ptr [[META]], ptr {{.*}}, ptr {{.*}}[[WT]], ptr

// The witness_method call in the body must pass that metadata (and not just
// plain self) in the SelfMetadata slot:
// BODY-LABEL: define{{.*}}@"$s4main7GreeterP5greetSSyYaKFTETwF"(
// BODY-SAME: ptr {{.*}}swiftasync {{.*}}%0, ptr {{.*}}%1, ptr {{.*}}%2, ptr [[BSELF:%[0-9]+]], ptr [[BMETA:%"[^"]+"]],
// BODY: musttail call swifttailcc void {{%[0-9]+}}(ptr {{(nonnull )?}}swiftasync {{%[0-9]+}}, ptr swiftself [[BSELF]], ptr [[BMETA]], ptr
