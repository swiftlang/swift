// RUN: %target-run-simple-swift(-O -target %target-swift-5.9-abi-triple -Xfrontend -sil-verify-all) | %FileCheck %s

// REQUIRES: executable_test
// UNSUPPORTED: use_os_stdlib
// UNSUPPORTED: back_deployment_runtime
// XFAIL: swift_test_mode_optimize_none_with_opaque_values

// Function signature optimization removed the dead argument but also dropped the generic
// signature, although the function body still uses the pack via `pack_length`.

struct S<each T> {
  var v: (repeat each T)
}

// rdar://194494837: crash in IRGen.
@_semantics("optimize.sil.specialize.generic.never") @inline(never)
func countNoInline<each T>(_ s: S<repeat each T>) -> Int {
  var n = 0
  for _ in repeat each s.v { n += 1 }
  return n
}

// rdar://194494795: miscompile, the pack length is computed wrongly.
@_semantics("optimize.sil.specialize.generic.never")
func count<each T>(_ s: S<repeat each T>) -> Int {
  var n = 0
  for _ in repeat each s.v { n += 1 }
  return n
}

// CHECK: 3
print(countNoInline(S(v: (1, 2, 3))))
// CHECK-NEXT: 3
print(count(S(v: (1, 2, 3))))
