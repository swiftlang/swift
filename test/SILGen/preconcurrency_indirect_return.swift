// RUN: %target-swift-emit-silgen-ossa -o /dev/null -enable-sil-opaque-values %s
// RUN: %target-swift-emit-silgen %s | %FileCheck %s

@preconcurrency
func test() -> (any Sendable)? { nil }

// CHECK-LABEL: sil {{.*}} @$s{{.*}}callWithPreconcurrency
func callWithPreconcurrency() {
	// CHECK: apply {{.*}} : $@convention(thin) () -> @out Optional<any Sendable>
	let x = test()
}
