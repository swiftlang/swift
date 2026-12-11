// {"kind":"emit-silgen","signature":"combineConversions(swift::Lowering::SILGenFunction&, swift::Lowering::Conversion const&, swift::Lowering::Conversion const&)","signatureAssert":"Assertion failed: (inner.getResultType() == outer.getSourceType() && \"unexpected intermediate conversion\"), function isCombinableConversion","signatureNext":"Lowering::ConvertingInitialization::tryPeephole"}
// RUN: %target-swift-frontend -emit-silgen %s | %FileCheck %s
@preconcurrency func a<b>(c: b, d: ()?) -> @MainActor () -> b {
}
func e<b>(_: b) {
  e(a(c: 0, d: nil))
}

// The chained conversions combine cleanly: the @MainActor result flows
// directly into the generic call with no intermediate conversion.

// CHECK-LABEL: // e<A>(_:)
// CHECK: function_ref @{{.*}}1a1c1dxycx_ytSgtlF
// CHECK: apply {{.*}}<@MainActor {{.*}} -> Int>
