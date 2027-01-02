// RUN: %target-swift-frontend %s -emit-ir -g -o - \
// RUN:   -enable-round-trip-debug-types \
// RUN:   -enable-experimental-feature CoroutineFunctions | %FileCheck %s

// REQUIRES: swift_feature_CoroutineFunctions

// Coroutine function values are emitted as lowered SIL function types.
// -enable-round-trip-debug-types reconstructs each mangled name through
// Demangle::getTypeForMangling and checks that the result matches.

@yield_once func coro(_ x: inout Float) yields (inout Float) -> () {
  yield &x
}

@yield_once func coroWithResult(_ x: Float) yields (inout Float) -> Float {
  var y = x
  yield &y
  return y
}

@yield_once func coroGen<T>(_ x: inout T) yields (inout T) -> () {
  yield &x
}

@yield_once func coroThrows(_ x: inout Int) throws yields (inout Int) -> () {
  yield &x
}

@yield_once func readString() yields (String) -> () {
  yield "hi"
}

func holdCoroutineValues() {
  // @escaping @callee_guaranteed @yield_once_2 (@inout Float) -> (@yields @inout Float)
  // CHECK-DAG: !DICompositeType({{.*}}identifier: "$sS2fIegIlYl_D"
  let a = coro

  // @escaping @callee_guaranteed @yield_once_2 (@unowned Float) -> (@unowned Float, @yields @inout Float)
  // CHECK-DAG: !DICompositeType({{.*}}identifier: "$sS3fIegIydYl_D"
  let b = coroWithResult

  // @escaping @callee_guaranteed @yield_once_2 (@inout Int) -> (@yields @inout Int, @error @owned Error)
  // CHECK-DAG: !DICompositeType({{.*}}identifier: "$sS2is5Error_pIegIlYlzo_D"
  let d = coroThrows

  // @escaping @callee_guaranteed @yield_once_2 () -> (@yields @guaranteed String)
  // CHECK-DAG: !DICompositeType({{.*}}identifier: "$sSSIegIYg_D"
  let e = readString

  _ = a
  _ = b
  _ = d
  _ = e
}

func holdGenericCoroutine<T>(_: T) {
  // @escaping @callee_guaranteed @yield_once_2 (@inout A) -> (@yields @inout A)
  // CHECK-DAG: !DICompositeType({{.*}}identifier: "$sxxIegIlYl_D"
  let c = coroGen as @yield_once (inout T) yields (inout T) -> ()
  _ = c
}
