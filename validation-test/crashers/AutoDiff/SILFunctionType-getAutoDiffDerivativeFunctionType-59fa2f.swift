// {"kind":"emit-sil","signature":"swift::SILFunctionType::getAutoDiffDerivativeFunctionType(swift::IndexSubset*, swift::IndexSubset*, swift::AutoDiffDerivativeFunctionKind, swift::Lowering::TypeConverter&, llvm::function_ref<swift::ProtocolConformanceRef (swift::InFlightSubstitution&, swift::Type, swift::ProtocolDecl*)>, swift::CanGenericSignature, bool, swift::CanType, bool)","signatureAssert":"Assertion failed: (!constrainedInvocationGenSig.isEffectivelyGeneric() && \"derivative function cannot have invocation generic signature \" \"when original function doesn't\"), function getConstrainedAutoDiffOriginalFunctionType","signatureNext":"DifferentiationTransformer::canonicalizeDifferentiabilityWitness"}
// RUN: not --crash %target-swift-frontend -emit-sil %s
// REQUIRES: OS=macosx
// REQUIRES: differentiable_programming
import _Differentiation
func a<b, c>(
  d: c
) -> b {
  @differentiable()
  func e(f: Double) -> Double {
  }
}
