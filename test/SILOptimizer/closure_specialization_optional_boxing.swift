// REQUIRES: executable_test
// RUN: %target-run-simple-swift(-O) | %FileCheck %s
// RUN: %target-swift-frontend -emit-sil -O -sil-verify-all %s | %FileCheck %s --check-prefix=SIL

// https://github.com/swiftlang/swift/issues/95724
// Converting Int? directly to Any? preserves nil. Going through Any boxes
// the nil first, so the outer optional contains a value.

// SIL-DAG: sil shared [noinline] @{{.*}}5isNil{{.*}}Tf1ET_n
// SIL-DAG: sil shared [noinline] @{{.*}}5isNil{{.*}}Tf1ETT_n
@inline(never)
func isNil(_ f: () -> Any?) -> Bool { f() == nil }

// SIL-DAG: sil shared [noinline] @{{.*}}9nilChecks{{.*}}Tf1ETC0T_n
// SIL-DAG: sil shared [noinline] @{{.*}}9nilChecks{{.*}}Tf1ETC0TT_n
@inline(never)
func nilChecks(_ first: () -> Any?, _ second: () -> Any?) -> (Bool, Bool) {
  (first() == nil, second() == nil)
}

func check(_ value: Int?) {
  let source = { value }
  let erased: () -> Any = source
  // CHECK: true false
  print(isNil(source), isNil(erased))

  // Both arguments share a root closure. Only the second argument's
  // reabstraction thunks change between calls.
  // CHECK-NEXT: (true, true) (true, false)
  print(nilChecks(source, source), nilChecks(source, erased))
}

check(nil)
