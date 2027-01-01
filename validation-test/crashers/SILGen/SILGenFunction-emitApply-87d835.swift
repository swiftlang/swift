// {"extraArgs":["-experimental-skip-non-inlinable-function-bodies","-enable-library-evolution","-experimental-lazy-typecheck"],"kind":"emit-silgen","original":"a6490ec5","signature":"swift::Lowering::SILGenFunction::emitApply(std::__1::unique_ptr<swift::Lowering::ResultPlan, std::__1::default_delete<swift::Lowering::ResultPlan>>&&, swift::Lowering::ArgumentScope&&, swift::SILLocation, swift::Lowering::ManagedValue, swift::SubstitutionMap, llvm::ArrayRef<swift::Lowering::ManagedValue>, swift::Lowering::CalleeTypeInfo const&, swift::optionset::OptionSet<swift::ApplyFlags, unsigned char>, swift::Lowering::SGFContext, std::__1::optional<swift::ActorIsolation>)","signatureAssert":"Assertion failed: (isValid()), function isNecessary","signatureNext":"Lowering::CallEmission::applyNormalCall"}
// RUN: not --crash %target-swift-frontend -emit-silgen -o /dev/null -experimental-skip-non-inlinable-function-bodies -enable-library-evolution -experimental-lazy-typecheck %s
protocol a {
}
class b<c, d> {
}
public actor e {
  public var f: b<Int, a> {
    get async {
    }
    set {
    }
  }
}
