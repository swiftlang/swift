// REQUIRES: swift_swift_parser
// REQUIRES: swift_feature_PimplMacro
// REQUIRES: swift_feature_Embedded
// REQUIRES: OS=macosx
// REQUIRES: embedded_stdlib

// DEFINE: %{pimpl} = -plugin-path %swift-plugin-dir -enable-experimental-feature PimplMacro
// DEFINE: %{compile} = %target-swift-frontend %t/test.swift %{pimpl} -I %t \
// DEFINE:   -enable-experimental-feature Embedded -target %target-cpu-apple-macos14 \
// DEFINE:   -cxx-interoperability-mode=default -wmo
// RUN: %empty-directory(%t)
// RUN: split-file %s %t
// RUN: %{compile} -c -strict-memory-safety -verify -o %t/test-onone.o
// RUN: %{compile} -c -Osize -strict-memory-safety -verify -o %t/test-osize.o
// RUN: %{compile} -emit-ir -Osize | %FileCheck %s

// The expansion compiles in Embedded Swift for a Swift class, a Swift value
// type and a C++ foreign reference type. The traps are inline rather than
// calls, so the functions that use the properties need no frame for them.

// CHECK-LABEL: define {{.*}} @"$e4test9transfers2ofSiSo10ControllerV_tF"(
// CHECK-NOT:     call
// CHECK:         call void @llvm.trap()
// CHECK-NOT:     call
// CHECK:       {{^}}}
// CHECK-LABEL: define {{.*}} @"$e4test3runSiyF"(

//--- module.modulemap
module Owners {
  header "Owners.h"
  requires cplusplus
}

//--- Owners.h
#pragma once

struct __attribute__((swift_attr("import_reference")))
    __attribute__((swift_attr("retain:immortal")))
    __attribute__((swift_attr("release:immortal")))
    __attribute__((swift_attr("safe"))) Controller {
  void *swiftState = nullptr;
};

Controller *makeController();

//--- test.swift
import Owners

struct Flag: ~Copyable {
  var value = false
}

final class Ref {}

@safe final class SwiftOwner {
  var pImpl: UnsafeMutableRawPointer?
}

@Pimpl(copyable: true)
extension SwiftOwner {
  var count: Int = 0
  var name: StaticString = ""
  weak var delegate: Ref?
}

@safe public struct Value {
  var storage: UnsafeMutableRawPointer?
}

@Pimpl("storage", copyable: true)
extension Value {
  var count: Int = 0
}

@Pimpl("swiftState")
extension Controller {
  var inFlight: Flag = Flag()
  var transfers: Int = 0
  var callback: () -> Void = {}
  var ref: Ref?
}

public func transfers(of controller: Controller) -> Int {
  controller.transfers
}

public func run() -> Int {
  let owner = SwiftOwner()
  unsafe owner.pImpl = SwiftOwner.allocatePimpl(name: "owner")
  owner.count += 1
  let copy = SwiftOwner()
  unsafe copy.pImpl = SwiftOwner.copyPimpl(owner.pImpl)
  unsafe SwiftOwner.destroyPimpl(copy.pImpl)
  unsafe SwiftOwner.destroyPimpl(owner.pImpl)

  var value = Value()
  unsafe value.storage = Value.allocatePimpl(count: 2)
  value.count += 1
  var otherValue = Value()
  unsafe otherValue.storage = Value.copyPimpl(value.storage)
  unsafe Value.destroyPimpl(otherValue.storage)
  unsafe Value.destroyPimpl(value.storage)

  let controller = makeController()!
  unsafe controller.swiftState = Controller.allocatePimpl()
  controller.inFlight.value = true
  controller.transfers += 1
  controller.callback()
  controller.ref = Ref()
  let result = controller.transfers
  unsafe Controller.destroyPimpl(controller.swiftState)
  return result
}
