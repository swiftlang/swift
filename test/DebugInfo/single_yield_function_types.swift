// RUN: %target-swift-frontend %s -emit-ir -g -o - \
// RUN:   -enable-round-trip-debug-types \
// RUN:   -enable-experimental-feature SingleYieldFunctions | %FileCheck %s

// REQUIRES: swift_feature_SingleYieldFunctions

// Single-yield function values are emitted as lowered SIL function types.
// -enable-round-trip-debug-types reconstructs each mangled name through
// Demangle::getTypeForMangling and checks that the result matches.

func ownedYield() -> yield String {
  yield "hi"
}

func borrowedYield() -> yield borrow String {
  yield "hi"
}

func mutableYield(_ s: inout String) -> yield inout String {
  yield &s
}

func holdSingleYieldValues() {
  // @escaping @callee_guaranteed @yield_once_2 () -> (@yields @owned String)
  // CHECK-DAG: !DICompositeType({{.*}}identifier: "$sSSIegIYx_D"
  let owned = ownedYield

  // @escaping @callee_guaranteed @yield_once_2 () -> (@yields @guaranteed String)
  // CHECK-DAG: !DICompositeType({{.*}}identifier: "$sSSIegIYg_D"
  let borrowed = borrowedYield

  // @escaping @callee_guaranteed @yield_once_2 (@inout String) -> (@yields @inout String)
  // CHECK-DAG: !DICompositeType({{.*}}identifier: "$sS2SIegIlYl_D"
  let mutable = mutableYield

  _ = owned
  _ = borrowed
  _ = mutable
}
