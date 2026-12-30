// {"kind":"emit-silgen","signature":"swift::Lowering::SILGenFunction::emitApply(std::__1::unique_ptr<swift::Lowering::ResultPlan, std::__1::default_delete<swift::Lowering::ResultPlan>>&&, swift::Lowering::ArgumentScope&&, swift::SILLocation, swift::Lowering::ManagedValue, swift::SubstitutionMap, llvm::ArrayRef<swift::Lowering::ManagedValue>, swift::Lowering::CalleeTypeInfo const&, swift::optionset::OptionSet<swift::ApplyFlags, unsigned char>, swift::Lowering::SGFContext, std::__1::optional<swift::ActorIsolation>)","signatureAssert":"Assertion failed: (eltRV.isInContext()), function finish","signatureNext":"Lowering::CallEmission::applyNormalCall"}
// RUN: not --crash %target-swift-frontend -emit-silgen -o /dev/null %s
protocol a {
}
func b<c>(d: c) -> (c, Int) {
}
func e(f: a) {
  let g = _openExistential(f, do: b).1
}
