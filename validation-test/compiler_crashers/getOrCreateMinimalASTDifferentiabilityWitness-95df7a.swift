// {"kind":"emit-sil","signature":"swift::autodiff::getOrCreateMinimalASTDifferentiabilityWitness(swift::SILModule&, swift::SILFunction*, swift::DifferentiabilityKind, swift::IndexSubset*, swift::IndexSubset*)","signatureAssert":"Assertion failed: (original->isExternalDeclaration() && \"SILGen should create differentiability witnesses for all function \" \"definitions with explicit differentiable attributes\"), function getOrCreateMinimalASTDifferentiabilityWitness","signatureNext":"DifferentiationTransformer::processDifferentiableFunctionInst"}
// RUN: not --crash %target-swift-frontend -emit-sil %s
// REQUIRES: OS=macosx
// REQUIRES: differentiable_programming
import _Differentiation
protocol a: Differentiable {
}
func b<d, e>(
  f: d, c: e
) {
}
public struct g: a {
  @backDeployed(before: macOS 52.1)
  @differentiable()
  public func eval(_: Float, _: Double) -> Float {
  }
}
func h(
  i: g,
  f: Float
) {
  gradient(at: i, f) { k, j in
    k.eval(j, 2.0)
  }
}
