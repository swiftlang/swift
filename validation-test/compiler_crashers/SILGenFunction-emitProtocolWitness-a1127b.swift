// {"kind":"emit-silgen","signature":"swift::Lowering::SILGenFunction::emitProtocolWitness(swift::Lowering::AbstractionPattern, swift::CanTypeWrapper<swift::AnyFunctionType>, swift::SILDeclRef, swift::SubstitutionMap, swift::SILDeclRef, swift::SubstitutionMap, swift::Lowering::IsFreeFunctionWitness_t, bool, bool, std::__1::optional<swift::ActorIsolation>)","signatureAssert":"Assertion failed: (!witnessSubstTy->hasError()), function emitProtocolWitness","signatureNext":"Lowering::SILGenModule::emitProtocolWitness"}
// RUN: not --crash %target-swift-frontend -emit-silgen %s
// REQUIRES: OS=macosx
// REQUIRES: differentiable_programming
import _Differentiation
protocol a: Differentiable {
  @differentiable()
  var b: Float {
    get
  }
}
enum c {
  struct d<e> {
    var b: Float
  }
}
extension c.d: a {
}
