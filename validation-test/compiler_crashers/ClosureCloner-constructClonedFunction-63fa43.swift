// {"kind":"emit-sil","signature":"(anonymous namespace)::ClosureCloner::constructClonedFunction(swift::SILOptFunctionBuilder&, swift::PartialApplyInst*, swift::FunctionRefInst*, llvm::SmallSet<unsigned int, 4u, std::__1::less<unsigned int>>&, swift::ResilienceExpansion)","signatureAssert":"Assertion failed: (expansion == f->getResilienceExpansion()), function computeNewArgInterfaceTypes","signatureNext":"CapturePromotionPass::processFunction"}
// RUN: not --crash %target-swift-frontend -emit-sil %s
// REQUIRES: OS=macosx
public protocol a {
  associatedtype b
}
public struct c {
  @backDeployed(before: macOS 26.0)
  public func d<e: a>(
    j: e,
    f: (e.b) -> e.b
  ) {
    var g = f
    func k(h: e.b) -> e.b {
      g(h)
    }
    let i: [Int: (e.b) -> e.b] = [0: k]
  }
}
