// {"extraArgs":["-enable-sil-opaque-values","-enable-experimental-feature","CoroutineAccessors"],"kind":"emit-silgen","original":"5315f08d","signature":"emitRawApply(swift::Lowering::SILGenFunction&, swift::SILLocation, swift::Lowering::ManagedValue, swift::SubstitutionMap, llvm::ArrayRef<swift::Lowering::ManagedValue>, swift::CanTypeWrapper<swift::SILFunctionType>, swift::optionset::OptionSet<swift::ApplyFlags, unsigned char>, llvm::ArrayRef<swift::SILValue>, swift::SILValue, llvm::SmallVectorImpl<swift::SILValue>&, swift::Lowering::ExecutorBreadcrumb)","signatureNext":"Lowering::SILGenFunction::emitBeginApply"}
// RUN: not --crash %target-swift-frontend -emit-silgen -o /dev/null -enable-sil-opaque-values -enable-experimental-feature CoroutineAccessors %s
// REQUIRES: swift_feature_CoroutineAccessors
struct a<b> {
  var c: b
  init(_: b) {
  }
  var h: b {
    yielding borrow {
    }
  }
}
@available(SwiftStdlib 6.0, *)
struct d<each e> {
  init(i: repeat each e) {
  }
}
@available(SwiftStdlib 6.0, *)
func j<f>(_: f) {
  let g = d()
  a(g)
    .h
}
