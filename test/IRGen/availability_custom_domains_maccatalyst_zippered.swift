// RUN: %target-swift-emit-irgen -module-name Test %s -verify \
// RUN:   -enable-experimental-feature CustomAvailability \
// RUN:   -define-enabled-availability-domain EnabledDomain \
// RUN:   -define-disabled-availability-domain DisabledDomain \
// RUN:   -define-dynamic-versioned-availability-domain VersionedDomain=versioned_domain_is_available \
// RUN:   -target %target-cpu-apple-macosx13 \
// RUN:   -target-variant %target-cpu-apple-ios16-macabi \
// RUN:   -Onone | %FileCheck %s --check-prefixes=CHECK

// RUN: %target-swift-emit-irgen -module-name Test %s -verify \
// RUN:   -enable-experimental-feature CustomAvailability \
// RUN:   -define-enabled-availability-domain EnabledDomain \
// RUN:   -define-disabled-availability-domain DisabledDomain \
// RUN:   -define-dynamic-versioned-availability-domain VersionedDomain=versioned_domain_is_available \
// RUN:   -target %target-cpu-apple-macosx13 \
// RUN:   -target-variant %target-cpu-apple-ios16-macabi \
// RUN:   -O | %FileCheck %s --check-prefixes=CHECK

// REQUIRES: OS=macosx || OS=maccatalyst
// REQUIRES: swift_feature_CustomAvailability

@_silgen_name("always")
public func always()

@_silgen_name("never")
public func never()

// CHECK-LABEL: define swiftcc void @"$s4Test24ifAvailableEnabledDomainyyF"()
// CHECK: call swiftcc void @always()
// CHECK-NOT: call swiftcc void @never()
public func ifAvailableEnabledDomain() {
  if #available(EnabledDomain) {
    always()
  } else {
    never()
  }
}

// CHECK-LABEL: define swiftcc void @"$s4Test25ifAvailableDisabledDomainyyF"()
// CHECK-NOT: call swiftcc void @never()
// CHECK: call swiftcc void @always()
public func ifAvailableDisabledDomain() {
  if #available(DisabledDomain) {
    never()
  } else {
    always()
  }
}

// CHECK-LABEL: define swiftcc void @"$s4Test26ifUnavailableEnabledDomainyyF"()
// CHECK-NOT: call swiftcc void @never()
// CHECK: call swiftcc void @always()
public func ifUnavailableEnabledDomain() {
  if #unavailable(EnabledDomain) {
    never()
  } else {
    always()
  }
}

// CHECK-LABEL: define swiftcc void @"$s4Test27ifUnavailableDisabledDomainyyF"()
// CHECK: call swiftcc void @always()
// CHECK-NOT: call swiftcc void @never()
public func ifUnavailableDisabledDomain() {
  if #unavailable(DisabledDomain) {
    always()
  } else {
    never()
  }
}

// A query in a versioned custom domain only passes the domain's version to its
// predicate, regardless of the target variant.

// CHECK-LABEL: define swiftcc void @"$s4Test26ifAvailableVersionedDomainyyF"()
// CHECK: [[RESULT:%.*]] = {{(tail )?}}call {{(signext )?}}i32 @versioned_domain_is_available(i32 2, i32 0, i32 0)
// CHECK: [[COND:%.*]] = icmp {{ne|eq}} i32 [[RESULT]], 0
// CHECK: br i1 [[COND]]
public func ifAvailableVersionedDomain() {
  if #available(VersionedDomain 2.0) {
    always()
  } else {
    never()
  }
}
