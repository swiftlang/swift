// RUN: %empty-directory(%t)
// RUN: split-file %s %t

// DEFINE: %{domains} = \
// DEFINE:   -enable-experimental-feature CustomAvailability \
// DEFINE:   -define-dynamic-availability-domain DynamicDomain \
// DEFINE:   -define-dynamic-versioned-availability-domain VersionedDomain=versioned_domain_is_available

// RUN: %target-swift-frontend -emit-module %t/Library.swift \
// RUN:   -emit-module-path %t/Library.swiftmodule \
// RUN:   -parse-as-library -enable-library-evolution %{domains}

// RUN: %target-swift-frontend -emit-ir %t/Client.swift -I %t \
// RUN:   -parse-as-library %{domains} | %FileCheck %s

// REQUIRES: swift_feature_CustomAvailability
// UNSUPPORTED: OS=windows-msvc

// Custom availability domains don't have deployment targets, so declarations
// that are introduced in a dynamic custom domain are always weak linked.

//--- Library.swift

public func alwaysAvailable() {}

@available(DynamicDomain)
public func availableInDynamicDomain() {}

@available(VersionedDomain 2.0)
public func introducedInVersionedDomain() {}

@available(VersionedDomain, deprecated: 2.0)
public func deprecatedInVersionedDomain() {}

@available(VersionedDomain 2.0)
public var globalIntroducedInVersionedDomain: Int {
  get { 0 }
  set {}
}

@available(VersionedDomain 2.0)
public struct StructIntroducedInVersionedDomain {
  public init() {}
  public func method() {}
}

public struct AlwaysAvailableStruct {
  public init() {}

  @available(VersionedDomain 2.0)
  public func methodIntroducedInVersionedDomain() {}
}

@available(VersionedDomain 2.0)
extension AlwaysAvailableStruct {
  public func methodInExtensionIntroducedInVersionedDomain() {}
}

@available(VersionedDomain 2.0)
open class ClassIntroducedInVersionedDomain {
  public init() {}
}

public enum AlwaysAvailableEnum {
  case alwaysAvailableCase

  @available(VersionedDomain 2.0)
  case caseIntroducedInVersionedDomain
}

public protocol AlwaysAvailableProtocol {}

@available(VersionedDomain 2.0)
extension AlwaysAvailableStruct: AlwaysAvailableProtocol {}

//--- Client.swift

import Library

// CHECK-DAG: @"$s7Library21AlwaysAvailableStructVAA0bC8ProtocolAAWP" = extern_weak global ptr
// CHECK-DAG: @"$s7Library19AlwaysAvailableEnumO31caseIntroducedInVersionedDomainyA2CmFWC" = extern_weak constant i32
// CHECK-DAG: declare swiftcc void @"$s7Library15alwaysAvailableyyF"()
// CHECK-DAG: declare swiftcc void @"$s7Library27deprecatedInVersionedDomainyyF"()
// CHECK-DAG: declare extern_weak swiftcc void @"$s7Library24availableInDynamicDomainyyF"()
// CHECK-DAG: declare extern_weak swiftcc void @"$s7Library27introducedInVersionedDomainyyF"()
// CHECK-DAG: declare extern_weak swiftcc void @"$s7Library33globalIntroducedInVersionedDomainSivs"({{i32|i64}})
// CHECK-DAG: declare extern_weak swiftcc %swift.metadata_response @"$s7Library33StructIntroducedInVersionedDomainVMa"({{i32|i64}})
// CHECK-DAG: declare extern_weak swiftcc void @"$s7Library33StructIntroducedInVersionedDomainVACycfC"(ptr noalias sret(%swift.opaque))
// CHECK-DAG: declare extern_weak swiftcc void @"$s7Library33StructIntroducedInVersionedDomainV6methodyyF"(ptr noalias swiftself)
// CHECK-DAG: declare swiftcc %swift.metadata_response @"$s7Library21AlwaysAvailableStructVMa"({{i32|i64}})
// CHECK-DAG: declare swiftcc void @"$s7Library21AlwaysAvailableStructVACycfC"(ptr noalias sret(%swift.opaque))
// CHECK-DAG: declare extern_weak swiftcc void @"$s7Library21AlwaysAvailableStructV33methodIntroducedInVersionedDomainyyF"(ptr noalias swiftself)
// CHECK-DAG: declare extern_weak swiftcc void @"$s7Library21AlwaysAvailableStructV027methodInExtensionIntroducedF15VersionedDomainyyF"(ptr noalias swiftself)
// CHECK-DAG: declare extern_weak swiftcc %swift.metadata_response @"$s7Library32ClassIntroducedInVersionedDomainCMa"({{i32|i64}})
// CHECK-DAG: declare extern_weak swiftcc ptr @"$s7Library32ClassIntroducedInVersionedDomainCACycfC"(ptr swiftself)
// CHECK-DAG: declare swiftcc %swift.metadata_response @"$s7Library19AlwaysAvailableEnumOMa"({{i32|i64}})

func takesEnum(_ e: AlwaysAvailableEnum) {}
func takesProtocol(_ p: some AlwaysAvailableProtocol) {}

public func test() {
  alwaysAvailable()
  deprecatedInVersionedDomain()

  if #available(DynamicDomain) {
    availableInDynamicDomain()
  }

  if #available(VersionedDomain 2.0) {
    introducedInVersionedDomain()
    globalIntroducedInVersionedDomain = 1
    StructIntroducedInVersionedDomain().method()
    AlwaysAvailableStruct().methodIntroducedInVersionedDomain()
    AlwaysAvailableStruct().methodInExtensionIntroducedInVersionedDomain()
    _ = ClassIntroducedInVersionedDomain()
    takesEnum(.caseIntroducedInVersionedDomain)
    takesProtocol(AlwaysAvailableStruct())
  }
}
