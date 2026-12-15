// DEFINE: %{args} = \
// DEFINE:   -enable-experimental-feature CustomAvailability \
// DEFINE:   -Xfrontend -define-dynamic-versioned-availability-domain \
// DEFINE:   -Xfrontend VersionedDomain=versioned_domain_is_available

// RUN: %empty-directory(%t)
// RUN: %target-clang -x c %S/Inputs/availability_custom_domains_predicate.c -c -o %t/predicate.o
// RUN: %target-build-swift %s %t/predicate.o %{args} -Onone -o %t/a.out
// RUN: %target-codesign %t/a.out
// RUN: %target-run %t/a.out | %FileCheck %s
// RUN: %target-build-swift %s %t/predicate.o %{args} -O -o %t/a.opt.out
// RUN: %target-codesign %t/a.opt.out
// RUN: %target-run %t/a.opt.out | %FileCheck %s

// REQUIRES: executable_test
// REQUIRES: swift_feature_CustomAvailability

// The predicate of the versioned domain is implemented in C. It pretends that
// version 2.1 of the domain is running, and logs each query that it answers.

@available(VersionedDomain 2.0)
func availableInVersionedDomain2() -> String { "available in 2.0" }

@available(VersionedDomain 3.0)
func availableInVersionedDomain3() -> String { "available in 3.0" }

// CHECK:      query 2.0.0
// CHECK-NEXT: available in 2.0
if #available(VersionedDomain 2.0) {
  print(availableInVersionedDomain2())
} else {
  print("unavailable in 2.0")
}

// CHECK-NEXT: query 2.1.1
// CHECK-NEXT: unavailable in 2.1.1
if #available(VersionedDomain 2.1.1) {
  print("available in 2.1.1")
} else {
  print("unavailable in 2.1.1")
}

// CHECK-NEXT: query 3.0.0
// CHECK-NEXT: unavailable in 3.0
if #unavailable(VersionedDomain 3.0) {
  print("unavailable in 3.0")
} else {
  print(availableInVersionedDomain3())
}

func guardAvailableInVersionedDomain3() -> String {
  guard #available(VersionedDomain 3.0) else {
    return "fallback for 3.0"
  }
  return availableInVersionedDomain3()
}

// CHECK-NEXT: query 3.0.0
// CHECK-NEXT: fallback for 3.0
print(guardAvailableInVersionedDomain3())

enum Feature: String {
  case base

  @available(VersionedDomain 2.0)
  case v2

  @available(VersionedDomain 3.0)
  case v3
}

// CHECK-NEXT: query 2.0.0
// CHECK-NEXT: v2 is constructible: true
print("v2 is constructible: \(Feature(rawValue: "v2") != nil)")

// CHECK-NEXT: query 3.0.0
// CHECK-NEXT: v3 is constructible: false
print("v3 is constructible: \(Feature(rawValue: "v3") != nil)")
