// {"kind":"emit-sil","signature":"swift::SILFunctionType::getAutoDiffDerivativeFunctionType(swift::IndexSubset*, swift::IndexSubset*, swift::AutoDiffDerivativeFunctionKind, swift::Lowering::TypeConverter&, llvm::function_ref<swift::ProtocolConformanceRef (swift::InFlightSubstitution&, swift::Type, swift::ProtocolDecl*)>, swift::CanGenericSignature, bool, swift::CanType, bool)","signatureAssert":"Assertion failed: (originalFnTy->isCoroutine()), function getAutoDiffDifferentialType","signatureNext":"DifferentiationTransformer::canonicalizeDifferentiabilityWitness"}
// RUN: not --crash %target-swift-frontend -emit-sil -o /dev/null %s
// REQUIRES: OS=macosx
import _Differentiation
@differentiable()
func a(b: Float) -> (Float, ()) {
}
