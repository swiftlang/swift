// {"kind":"emit-sil","signature":"getAutoDiffTangentTypeForLinearMap(swift::Type, llvm::function_ref<swift::ProtocolConformanceRef (swift::InFlightSubstitution&, swift::Type, swift::ProtocolDecl*)>, llvm::SmallVectorImpl<swift::GenericTypeParamType*>&, llvm::SmallVectorImpl<swift::Type>&, swift::ASTContext&)","signatureAssert":"Assertion failed: (maybeTanType && \"Type does not have a tangent space?\"), function getAutoDiffTangentTypeForLinearMap","signatureNext":"SILFunctionType::getAutoDiffDerivativeFunctionType"}
// RUN: not --crash %target-swift-frontend -emit-sil %s
// REQUIRES: OS=macosx
// REQUIRES: differentiable_programming
import _Differentiation
enum a {
}
class b {
  func h(c: Float, d: a) -> Float {
  }
}
class e: b {
}
func f(g: e) {
  let i: @differentiable(Float, @noDerivative a)  -> Float = g.h
}
