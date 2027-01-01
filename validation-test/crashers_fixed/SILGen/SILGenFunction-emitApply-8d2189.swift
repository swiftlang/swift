// {"extraArgs":["-enable-experimental-feature","NewMoveChecker"],"kind":"emit-silgen","original":"003ad125","signature":"swift::Lowering::SILGenFunction::emitApply(std::__1::unique_ptr<swift::Lowering::ResultPlan, std::__1::default_delete<swift::Lowering::ResultPlan>>&&, swift::Lowering::ArgumentScope&&, swift::SILLocation, swift::Lowering::ManagedValue, swift::SubstitutionMap, llvm::ArrayRef<swift::Lowering::ManagedValue>, swift::Lowering::CalleeTypeInfo const&, swift::optionset::OptionSet<swift::ApplyFlags, unsigned char>, swift::Lowering::SGFContext, std::__1::optional<swift::ActorIsolation>)::$_0::operator()(swift::SILValue, swift::SILResultInfo const&) const","signatureAssert":"Assertion failed: (!substFnConv.isSILIndirect(resultInfo) && \"indirect direct result?\"), function operator()","signatureNext":"Lowering::CallEmission::applyNormalCall"}
// RUN: %target-swift-frontend -emit-silgen -o /dev/null -enable-experimental-feature NewMoveChecker %s
// REQUIRES: swift_feature_NewMoveChecker
protocol a: Error {
  func b() -> Self
}
func c(d: a) {
  let Error = d.b
}
