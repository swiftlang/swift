// {"extraArgs":["-enable-sil-opaque-values"],"kind":"emit-silgen","signature":"emitRawApply(swift::Lowering::SILGenFunction&, swift::SILLocation, swift::Lowering::ManagedValue, swift::SubstitutionMap, llvm::ArrayRef<swift::Lowering::ManagedValue>, swift::CanTypeWrapper<swift::SILFunctionType>, swift::optionset::OptionSet<swift::ApplyFlags, unsigned char>, llvm::ArrayRef<swift::SILValue>, swift::SILValue, llvm::SmallVectorImpl<swift::SILValue>&, swift::Lowering::ExecutorBreadcrumb)","signatureNext":"Lowering::SILGenFunction::emitApply"}
// RUN: not --crash %target-swift-frontend -emit-silgen -o /dev/null -enable-sil-opaque-values %s
@available(SwiftStdlib 5.9, *)
struct a<each b>: Error {
}
@available(SwiftStdlib 5.9, *)
func c<each b>(d: a<repeat each b>) throws(a<repeat each b>) {
  throw d
}
