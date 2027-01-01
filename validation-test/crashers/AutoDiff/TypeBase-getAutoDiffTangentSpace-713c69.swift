// {"kind":"typecheck","original":"c4542922","signature":"swift::TypeBase::getAutoDiffTangentSpace(llvm::function_ref<swift::ProtocolConformanceRef (swift::InFlightSubstitution&, swift::Type, swift::ProtocolDecl*)>)","signatureAssert":"Assertion failed: (associatedTypeLookup.size() == 1), function getAutoDiffTangentSpace","signatureNext":"AnyFunctionType::getAutoDiffDerivativeFunctionLinearMapType"}
// RUN: not --crash %target-swift-frontend -typecheck %s
// REQUIRES: OS=macosx
import _Differentiation
extension Differentiable {
  func TangentVector()
  @differentiable() var a: <#type#>
}
