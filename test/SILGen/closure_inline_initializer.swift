// RUN: %target-swift-emit-silgen-ossa -o /dev/null -enable-sil-opaque-values -parse-as-library %s
// RUN: %target-swift-emit-silgen -g -parse-as-library %s | %FileCheck %s

// CHECK-LABEL: sil private [closure] [ossa] @$s26closure_inline_initializer3FooV3fooSivpfiSiyXEfU_

struct Foo {
  var foo: Int = { 2 }()

  init(x: Int) {}
  init(y: Int) {}
}

// Make sure different pattern binding entries get anchored to different vars.

func opt() -> Int? { nil }

let ga = { 1 }(), gb = { 2 }()
// CHECK: function_ref @$s26closure_inline_initializer2gaSivpfiSiyXEfU_ : {{.*}}, loc "{{.*}}":[[@LINE-1]]:10
// CHECK: function_ref @$s26closure_inline_initializer2gbSivpfiSiyXEfU_ : {{.*}}, loc "{{.*}}":[[@LINE-2]]:24

let (gc, gd) = ({ 3 }(), { 4 }()), ge = { 5 }()
// CHECK: function_ref @$s26closure_inline_initializer2gcSivpfiSiyXEfU_ : {{.*}}, loc "{{.*}}":[[@LINE-1]]:17
// CHECK: function_ref @$s26closure_inline_initializer2gcSivpfiSiyXEfU0_ : {{.*}}, loc "{{.*}}":[[@LINE-2]]:26
// CHECK: function_ref @$s26closure_inline_initializer2geSivpfiSiyXEfU_ : {{.*}}, loc "{{.*}}":[[@LINE-3]]:41

let gf = opt() ?? 6, gg = opt() ?? 7
// CHECK: function_ref @$s26closure_inline_initializer2gfSivpfiSiyKXEOofu_ : {{.*}}, loc "{{.*}}":[[@LINE-1]]:19
// CHECK: function_ref @$s26closure_inline_initializer2ggSivpfiSiyKXEOofu_ : {{.*}}, loc "{{.*}}":[[@LINE-2]]:36

struct S {
  var a = { 1 }(), b = { 2 }()
  // CHECK: function_ref @$s26closure_inline_initializer1SV1aSivpfiSiyXEfU_ : {{.*}}, loc "{{.*}}":[[@LINE-1]]:11
  // CHECK: function_ref @$s26closure_inline_initializer1SV1bSivpfiSiyXEfU_ : {{.*}}, loc "{{.*}}":[[@LINE-2]]:24

  var c = opt() ?? 3, d = opt() ?? 4
  // CHECK: function_ref @$s26closure_inline_initializer1SV1cSivpfiSiyKXEOofu_ : {{.*}}, loc "{{.*}}":[[@LINE-1]]:20
  // CHECK: function_ref @$s26closure_inline_initializer1SV1dSivpfiSiyKXEOofu_ : {{.*}}, loc "{{.*}}":[[@LINE-2]]:36

  static let e = { 5 }(), f = { 6 }()
  // CHECK: function_ref @$s26closure_inline_initializer1SV1eSivpZfiSiyXEfU_ : {{.*}}, loc "{{.*}}":[[@LINE-1]]:18
  // CHECK: function_ref @$s26closure_inline_initializer1SV1fSivpZfiSiyXEfU_ : {{.*}}, loc "{{.*}}":[[@LINE-2]]:31
}

struct NoInitFirst {
  var a: Int, b = { 2 }()
  // CHECK: function_ref @$s26closure_inline_initializer11NoInitFirstV1bSivpfiSiyXEfU_ : {{.*}}, loc "{{.*}}":[[@LINE-1]]:19
}

struct Nested {
  var a = { { 1 }() }(), b = { { 2 }() }()
  // CHECK: function_ref @$s26closure_inline_initializer6NestedV1aSivpfiSiyXEfU_ : {{.*}}, loc "{{.*}}":[[@LINE-1]]:11
  // CHECK: function_ref @$s26closure_inline_initializer6NestedV1aSivpfiSiyXEfU_SiyXEfU_ : {{.*}}, loc "{{.*}}":[[@LINE-2]]:13
  // CHECK: function_ref @$s26closure_inline_initializer6NestedV1bSivpfiSiyXEfU_ : {{.*}}, loc "{{.*}}":[[@LINE-3]]:30
  // CHECK: function_ref @$s26closure_inline_initializer6NestedV1bSivpfiSiyXEfU_SiyXEfU_ : {{.*}}, loc "{{.*}}":[[@LINE-4]]:32
}

struct LocalTypes {
  var a: Any = { struct L {}; return L() }(), b: Any = { struct L {}; return L() }()
  // CHECK: function_ref @$s26closure_inline_initializer10LocalTypesV1aypvpfiypyXEfU_ : {{.*}}, loc "{{.*}}":[[@LINE-1]]:16
  // CHECK: function_ref @$s26closure_inline_initializer10LocalTypesV1aypvpfiypyXEfU_1LL_VAFycfC : {{.*}}, loc "{{.*}}":[[@LINE-2]]:38
  // CHECK: function_ref @$s26closure_inline_initializer10LocalTypesV1bypvpfiypyXEfU_ : {{.*}}, loc "{{.*}}":[[@LINE-3]]:56
  // CHECK: function_ref @$s26closure_inline_initializer10LocalTypesV1bypvpfiypyXEfU_1LL_VAFycfC : {{.*}}, loc "{{.*}}":[[@LINE-4]]:78
}
