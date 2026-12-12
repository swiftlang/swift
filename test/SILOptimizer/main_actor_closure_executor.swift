// RUN: %empty-directory(%t)
// RUN: split-file %s %t
// RUN: %target-swift-frontend -swift-version 5 -target %target-swift-5.1-abi-triple \
// RUN:   -emit-module %t/Legacy.swift -o %t/Legacy.swiftmodule
// RUN: %target-swift-frontend -swift-version 6 -target %target-swift-5.1-abi-triple \
// RUN:   -I %t -emit-sil -O -sil-verify-all %t/client.swift | %FileCheck %s
// REQUIRES: concurrency

//--- Legacy.swift
public func apply(_ predicate: (Int) -> Bool) -> Bool {
  predicate(42)
}

//--- client.swift
import Legacy

@MainActor
func isEven(_ value: Int) -> Bool {
  value.isMultiple(of: 2)
}

// The inlined predicate runs on the caller's executor (swiftlang/swift#82538).
// CHECK-LABEL: sil @{{.*}}13mainActorFunc
// CHECK-NOT: swift_task_isCurrentExecutor
// CHECK: } // end sil function
@MainActor
public func mainActorFunc(xs: [Int]) -> Int {
  xs.count { isEven($0) }
}

@MainActor
public final class MyClass {
  var items: [Int] = []

  func isEven(_ value: Int) -> Bool {
    value.isMultiple(of: 2)
  }

  // CHECK-LABEL: sil @{{.*}}13numberOfEvens
  // CHECK-NOT: swift_task_isCurrentExecutor
  // CHECK: } // end sil function
  public func numberOfEvens() -> Int {
    items.count { self.isEven($0) }
  }
}

// The callee is opaque. Its nonescaping argument still needs an entry check.
// CHECK-LABEL: sil private {{.*}}10callLegacy{{.*}}fU_
// CHECK: function_ref @swift_task_isCurrentExecutor
// CHECK: } // end sil function
@MainActor
public func callLegacy() -> Bool {
  apply { isEven($0) }
}
