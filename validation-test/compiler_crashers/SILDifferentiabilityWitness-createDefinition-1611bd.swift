// {"kind":"emit-sil","signature":"swift::SILDifferentiabilityWitness::createDefinition(swift::SILModule&, swift::SILLinkage, swift::SILFunction*, swift::DifferentiabilityKind, swift::IndexSubset*, swift::IndexSubset*, swift::GenericSignature, swift::SILFunction*, swift::SILFunction*, bool, bool, swift::DeclAttribute const*)","signatureAssert":"Assertion failed: (!module.DifferentiabilityWitnessMap.count(mangledKey) && \"Cannot create duplicate differentiability witness in a module\"), function createDefinition","signatureNext":"CapturePromotionPass::processFunction"}
// RUN: not --crash %target-swift-frontend -emit-sil %s
// REQUIRES: OS=macosx
// REQUIRES: differentiable_programming
import _Differentiation
func a(b: Double) -> (Double) -> Double {
  var c = b
  @differentiable()
  func d(e: Double) -> Double {
    c
  }
  (1.0, d)
  return d
}
