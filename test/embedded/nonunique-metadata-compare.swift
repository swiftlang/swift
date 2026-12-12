// Metatype comparisons in Embedded Swift compare metadata addresses first and
// fall back to comparing mangled names only if the metadata is not unique
// (rdar://185587733).

// RUN: %target-swift-frontend -enable-experimental-feature Embedded -parse-as-library -module-name main -wmo -O -emit-ir %s | %FileCheck %s

// REQUIRES: swift_feature_Embedded

public struct S {}

@export(interface)
public struct UniqueS {}

// CHECK-LABEL: define {{.*}}@"$e4main8isStructySbypXpF"(ptr {{.*}}%0
// CHECK: [[SAME:%.*]] = icmp eq ptr %0, {{.*}}@"$e4main1SVMf"
// CHECK: br i1 [[SAME]], label %[[CONT:.*]], label %[[SLOW:.*]]
// CHECK: [[SLOW]]:
// CHECK: call {{.*}}i1 @swift_isSameTypeMetadata(ptr %0, ptr {{.*}}@"$e4main1SVMf"
// CHECK: [[CONT]]:
// CHECK: phi i1 [ true,
@inline(never)
public func isStruct(_ t: Any.Type) -> Bool {
  return t == S.self
}

// Unique metadata only needs an address comparison.
// CHECK-LABEL: define {{.*}}@"$e4main14isUniqueStructySbypXpF"(ptr {{.*}}%0
// CHECK-NOT: swift_isSameTypeMetadata
// CHECK: icmp eq ptr %0, {{.*}}@"$e4main7UniqueSVMf"
// CHECK-NOT: swift_isSameTypeMetadata
// CHECK: ret i1
@inline(never)
public func isUniqueStruct(_ t: Any.Type) -> Bool {
  return t == UniqueS.self
}

// Structural metadata is never unique.
// CHECK-LABEL: define {{.*}}@"$e4main7isTupleySbypXpF"(ptr {{.*}}%0
// CHECK: call {{.*}}i1 @swift_isSameTypeMetadata(ptr %0, ptr {{.*}}@"$eSi_SitMf"
@inline(never)
public func isTuple(_ t: Any.Type) -> Bool {
  return t == (Int, Int).self
}

// Two dynamic metatypes need the name comparison.
// CHECK-LABEL: define {{.*}}@"$e4main4sameySbypXp_ypXptF"(ptr {{.*}}%0, ptr {{.*}}%1
// CHECK: call {{.*}}i1 @swift_isSameTypeMetadata(ptr %0, ptr %1)
@inline(never)
public func same(_ a: Any.Type, _ b: Any.Type) -> Bool {
  return a == b
}
