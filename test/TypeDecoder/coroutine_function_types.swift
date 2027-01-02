// RUN: %empty-directory(%t)

// RUN: %target-build-swift -emit-executable %s -g -o %t/coroutine_function_types -emit-module -enable-experimental-feature CoroutineFunctions
// RUN: sed -ne '/\/\/ *DEMANGLE: /s/\/\/ *DEMANGLE: *//p' < %s > %t/input
// RUN: %lldb-moduleimport-test %t/coroutine_function_types -type-from-mangled=%t/input | %FileCheck %s

// REQUIRES: swift_feature_CoroutineFunctions

// Reconstruct AST and lowered SIL types for @yield_once coroutines.

@yield_once func coro(_ x: inout Float) yields (inout Float) -> () {
  yield &x
}

@yield_once func coroWithResult(_ x: Float) yields (inout Float) -> Float {
  var y = x
  yield &y
  return y
}

@yield_once func coroThrows(_ x: inout Int) throws yields (inout Int) -> () {
  yield &x
}

@yield_once func readString() yields (String) -> () {
  yield "hi"
}

@yield_once func coroGen<T>(_ x: inout T) yields (inout T) -> () {
  yield &x
}

func holdCoroutineTypes() {
  let a = coro
  let b = coroWithResult
  let c = coroThrows
  let d = readString
  _ = (a, b, c, d)
}

func holdGenericCoroutine<T>(_: T) {
  let c = coroGen as @yield_once (inout T) yields (inout T) -> ()
  _ = c
}

// DEMANGLE: $sySfzXySfzcD
// DEMANGLE: $sSfSfzXySfcD
// DEMANGLE: $sySizXySizKcD
// DEMANGLE: $sySSXyycD
// DEMANGLE: $syxzXyxzcluD
// DEMANGLE: $sySfzXySfzcmD
// DEMANGLE: $sySSXyycmD
// DEMANGLE: $sS2fIegIlYl_D
// DEMANGLE: $sS3fIegIydYl_D
// DEMANGLE: $sS2is5Error_pIegIlYlzo_D
// DEMANGLE: $sSSIegIYg_D
// DEMANGLE: $sxxIegIlYl_D
// DEMANGLE: $sS2fIegIlYl_mD

// CHECK: @yield_once (inout Float) yields (inout Float) -> ()
// CHECK: @yield_once (Float) yields (inout Float) -> Float
// CHECK: @yield_once (inout Int) throws yields (inout Int) -> ()
// CHECK: @yield_once () yields (String) -> ()
// CHECK: @yield_once (inout τ_0_0) yields (inout τ_0_0) -> ()
// CHECK: (@yield_once (inout Float) yields (inout Float) -> ()).Type
// CHECK: (@yield_once () yields (String) -> ()).Type
// CHECK: @yield_once_2 @callee_guaranteed (@inout Float) -> @yields @inout Float
// CHECK: @yield_once_2 @callee_guaranteed (Float) -> (@yields @inout Float, Float)
// CHECK: @yield_once_2 @callee_guaranteed (@inout Int) -> (@yields @inout Int, @error Error)
// CHECK: @yield_once_2 @callee_guaranteed () -> @yields @guaranteed String
// CHECK: @yield_once_2 @callee_guaranteed (@inout τ_0_0) -> @yields @inout τ_0_0
// CHECK: @yield_once_2 @callee_guaranteed (@inout Float) -> @yields @inout Float.Type
