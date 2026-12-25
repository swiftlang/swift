// RUN: %target-swift-frontend -O -emit-sil %s | %FileCheck %s
// RUN: %target-swift-frontend -Osize -emit-sil %s | %FileCheck %s

// CHECK-LABEL: sil {{.*}}@{{.*}}checkAdd
// CHECK: builtin "sadd_with_overflow_Int64"
// CHECK: cond_fail
// CHECK-LABEL: } // end sil function
public func checkAdd(_ a: Int, _ b: Int) {
  let (_, o) = a.addingReportingOverflow(b)
  precondition(!o, "overflow")
}

// CHECK-LABEL: sil {{.*}}@{{.*}}checkSub
// CHECK: builtin "ssub_with_overflow_Int64"
// CHECK: cond_fail
// CHECK-LABEL: } // end sil function
public func checkSub(_ a: Int, _ b: Int) {
  let (_, o) = a.subtractingReportingOverflow(b)
  precondition(!o, "underflow")
}

// CHECK-LABEL: sil {{.*}}@{{.*}}checkMul
// CHECK: builtin "smul_with_overflow_Int64"
// CHECK: cond_fail
// CHECK-LABEL: } // end sil function
public func checkMul(_ a: Int, _ b: Int) {
  let (_, o) = a.multipliedReportingOverflow(by: b)
  precondition(!o, "overflow")
}
