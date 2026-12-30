// {"extraArgs":["-enable-sil-opaque-values","-enable-experimental-feature","CoroutineAccessors"],"kind":"emit-silgen","original":"744d4613","signature":"swift::Lowering::ManagedValue::forBorrowedObjectRValue(swift::SILValue)","signatureAssert":"Assertion failed: (value->getType().isObject() && \"Expected borrowed rvalues to be objects\"), function forBorrowedObjectRValue","signatureNext":"translateYields"}
// RUN: not --crash %target-swift-frontend -emit-silgen -o /dev/null -enable-sil-opaque-values -enable-experimental-feature CoroutineAccessors %s
// REQUIRES: swift_feature_CoroutineAccessors
@available(SwiftStdlib 5.9, *)
struct a<each b> {
  var c: (repeat each b)
}
protocol d {
  associatedtype e
  var g: e {
    yielding borrow
  }
}
@available(SwiftStdlib 5.9, *)
struct f<each b>: d {
  var g: a<repeat each b>
}
