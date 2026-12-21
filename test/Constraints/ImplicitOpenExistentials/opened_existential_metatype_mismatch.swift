// RUN: %target-typecheck-verify-swift -language-mode 5 -dump-ast 2>&1 | %FileCheck %s
// RUN: %target-typecheck-verify-swift -language-mode 6 -dump-ast 2>&1 | %FileCheck %s

// Make sure this doesn't crash, and verify that no opening takes place.
protocol P {}

func genericFn<T>(_: T) -> T {}

func caller(existentialMetatype: any P.Type) {
  let _ = genericFn(existentialMetatype)
}

// CHECK-NOT: open_existential_expr
// CHECK-NOT: erasure_expr