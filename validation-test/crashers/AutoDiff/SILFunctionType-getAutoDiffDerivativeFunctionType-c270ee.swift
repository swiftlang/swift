// {"extraArgs":["-enable-experimental-feature","CoroutineAccessors"],"kind":"emit-sil","original":"fd0ab16f","signature":"swift::SILFunctionType::getAutoDiffDerivativeFunctionType(swift::IndexSubset*, swift::IndexSubset*, swift::AutoDiffDerivativeFunctionKind, swift::Lowering::TypeConverter&, llvm::function_ref<swift::ProtocolConformanceRef (swift::InFlightSubstitution&, swift::Type, swift::ProtocolDecl*)>, swift::CanGenericSignature, bool, swift::CanType, bool)","signatureAssert":"Assertion failed: (originalFnTy->getCoroutineKind() == SILCoroutineKind::YieldOnce), function getAutoDiffPullbackType","signatureNext":"LinearMapInfo::getLinearMapType"}
// RUN: not --crash %target-swift-frontend -emit-sil -enable-experimental-feature CoroutineAccessors %s
// REQUIRES: OS=macosx
// REQUIRES: differentiable_programming
// REQUIRES: swift_feature_CoroutineAccessors
import _Differentiation
struct a: Differentiable {
  var b: Float {
    yielding borrow {
    }
    yielding mutate {
    }
  }
  @differentiable()
  mutating func c() {
    b = 2.0
  }
}
