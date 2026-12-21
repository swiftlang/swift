// RUN: %empty-directory(%t)

// Make sure we don't crash attempting to profile a skipped body.
// RUN: %target-swift-frontend -emit-module -experimental-skip-non-inlinable-function-bodies-without-types -profile-generate -profile-coverage-mapping -module-name coverage_deinit_isolated %s -o %t/coverage_deinit_isolated.swiftmodule

// RUN: %target-swift-frontend -Xllvm -sil-full-demangle -suppress-warnings -profile-generate -profile-coverage-mapping -emit-sorted-sil -emit-sil -module-name coverage_deinit_isolated %s | %FileCheck %s
// RUN: %target-swift-frontend -profile-generate -profile-coverage-mapping -emit-ir %s

// REQUIRES: concurrency

func foo() {}

@MainActor
public class Foo {
  // The isolating and isolated deallocators only call through to the
  // destroyer, so only the destroyer is profiled.

  // CHECK-LABEL: sil @$s24coverage_deinit_isolated3FooCfD
  // CHECK-NOT:   increment_profiler_counter
  // CHECK:       } // end sil function '$s24coverage_deinit_isolated3FooCfD'

  // CHECK-LABEL: sil @$s24coverage_deinit_isolated3FooCfZ
  // CHECK-NOT:   increment_profiler_counter
  // CHECK:       } // end sil function '$s24coverage_deinit_isolated3FooCfZ'

  // CHECK-LABEL: sil @$s24coverage_deinit_isolated3FooCfd
  // CHECK:       increment_profiler_counter 0
  // CHECK:       function_ref @$sSb6randomSbyFZ
  // CHECK:       cond_br
  // CHECK:       increment_profiler_counter 1
  // CHECK-NEXT:  // function_ref coverage_deinit_isolated.foo() -> ()
  isolated deinit {
    if .random() {
      foo()
    }
  }
}

// CHECK-NOT:  sil_coverage_map "{{.*}}coverage_deinit_isolated.swift" "$s24coverage_deinit_isolated3FooCfD"
// CHECK-NOT:  sil_coverage_map "{{.*}}coverage_deinit_isolated.swift" "$s24coverage_deinit_isolated3FooCfZ"
// CHECK-LABEL: sil_coverage_map "{{.*}}coverage_deinit_isolated.swift" "$s24coverage_deinit_isolated3FooCfd"
// CHECK-NEXT: [[@LINE-10]]:19 -> [[@LINE-6]]:4 : 0
// CHECK-NEXT: [[@LINE-10]]:8 -> [[@LINE-10]]:17 : 0
// CHECK-NEXT: [[@LINE-11]]:18 -> [[@LINE-9]]:6 : 1
// CHECK-NEXT: }
// CHECK-NOT:  sil_coverage_map "{{.*}}coverage_deinit_isolated.swift" "$s24coverage_deinit_isolated3FooCfD"
// CHECK-NOT:  sil_coverage_map "{{.*}}coverage_deinit_isolated.swift" "$s24coverage_deinit_isolated3FooCfZ"
