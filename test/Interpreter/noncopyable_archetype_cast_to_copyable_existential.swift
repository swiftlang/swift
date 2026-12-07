// RUN: %target-run-simple-swift(-target %target-future-triple -enable-experimental-feature NoncopyableCasting) | %FileCheck %s
// RUN: %target-run-simple-swift(-O -target %target-future-triple -enable-experimental-feature NoncopyableCasting) | %FileCheck %s

// REQUIRES: swift_feature_NoncopyableCasting
// REQUIRES: executable_test
// UNSUPPORTED: use_os_stdlib
// UNSUPPORTED: back_deployment_runtime

// A cast from a generic parameter that conforms to P but may be non-Copyable
// to `any P`, which requires Copyable, depends on the dynamic type. The
// optimizer must not fold it to always succeed because of the conformance.

protocol P: ~Copyable {}
struct OnlyP: P, ~Copyable { var t = 1 }
struct Copy: P { var t = 3 }

@inline(never)
func isCopyableP<T: P & ~Copyable>(_ x: borrowing T) -> Bool { x is any P }

// CHECK: OnlyP is any P: false
print("OnlyP is any P:", isCopyableP(OnlyP()))
// CHECK: Copy is any P: true
print("Copy is any P:", isCopyableP(Copy()))
