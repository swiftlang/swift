// REQUIRES: concurrency

// RUN: %empty-directory(%t)
// RUN: %empty-directory(%t.module-cache)

// RUN: %target-swift-frontend -emit-module -o %t/Widget.swiftmodule %s -module-name Widget -parse-as-library
// RUN: %api-digester -dump-sdk -module Widget -o %t/api.json -module-cache-path %t.module-cache -I %t -avoid-tool-args
// RUN: %FileCheck %s < %t/api.json
// RUN: %api-digester -dump-sdk -abi -module Widget -o %t/abi.json -module-cache-path %t.module-cache -I %t -avoid-tool-args
// RUN: %FileCheck %s < %t/abi.json

// Round-trip the new keys through deserialization.
// RUN: %api-digester -deserialize-sdk --input-paths %t/api.json -o %t/api-roundtrip.json
// RUN: diff -u %t/api.json %t/api-roundtrip.json
// RUN: %api-digester -deserialize-sdk --input-paths %t/abi.json -o %t/abi-roundtrip.json
// RUN: diff -u %t/abi.json %t/abi-roundtrip.json

public struct Widget {
  private var backing: Int32 = 0

  // CHECK-LABEL: "name": "mutatingProp"
  // CHECK: "accessors": [
  // CHECK: "accessorKind": "get"
  // CHECK-NEXT: "funcSelfKind": "Mutating"
  public var mutatingProp: Int32 {
    mutating get { return backing }
  }

  // CHECK-LABEL: "name": "asyncProp"
  // CHECK: "accessors": [
  // CHECK: "async": true
  // CHECK: "accessorKind": "get"
  // CHECK-NEXT: "funcSelfKind": "NonMutating"
  public var asyncProp: Int32 {
    get async { return backing }
  }

  // CHECK-LABEL: "name": "syncProp"
  // CHECK: "accessors": [
  // CHECK-NOT: "async"
  // CHECK: "accessorKind": "get"
  // CHECK-NEXT: "funcSelfKind": "NonMutating"
  public var syncProp: Int32 {
    get { return backing }
  }
}

// CHECK-LABEL: "name": "asyncFunc"
// CHECK: "async": true
// CHECK: "funcSelfKind": "NonMutating"
public func asyncFunc() async -> Int32 { return 0 }

// CHECK-LABEL: "name": "MainActorClass"
// CHECK: "declAttributes": [
// CHECK: "globalActor": "_Concurrency.MainActor"
@MainActor
public final class MainActorClass {
  public init() {}
}

// CHECK-LABEL: "name": "syncMainActor"
// CHECK: "globalActor": "_Concurrency.MainActor"
@MainActor
public func syncMainActor() -> Int32 { return 0 }

@propertyWrapper
public struct Wrapper {
  public var wrappedValue: Int32
  public init(wrappedValue: Int32) { self.wrappedValue = wrappedValue }
}

public struct HasWrapper {
  // A custom attribute that is not a global actor must not be reported as one.
  // CHECK-LABEL: "name": "wrapped"
  // CHECK-NOT: "globalActor"
  // CHECK: "accessors": [
  @Wrapper public var wrapped: Int32 = 0
}
