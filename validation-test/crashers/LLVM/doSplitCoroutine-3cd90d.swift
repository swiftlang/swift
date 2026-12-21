// {"extraArgs":["-O","-default-isolation","MainActor"],"kind":"emit-ir","original":"7ceb19c6","signature":"doSplitCoroutine(llvm::Function&, llvm::SmallVectorImpl<llvm::Function*>&, llvm::coro::BaseABI&, llvm::TargetTransformInfo&, bool)","signatureNext":"performLLVMOptimizations"}
// RUN: not --crash %target-swift-frontend -emit-ir -O -default-isolation MainActor %s
// REQUIRES: optimized_stdlib
struct a<b> {
}
@available(SwiftStdlib 6.2, *)
class c<each d> {
  var e: (repeat each d)
  init(f: repeat each d) {
    e = (repeat each f)
  }
}
func g(o: () -> Int) {
}
@available(SwiftStdlib 6.2, *)
public actor h<each d> {
  var i: c<repeat each d>
  var p = 0
  init(n: repeat each d) {
    i = c(f: repeat each n)
  }
  public func j<k>(
    l: k
  ) async -> Int {
    let m = a<k>()
    withUnsafeTemporaryAllocation(byteCount: 0, alignment: 8) { q in
      m
    }
    let r = {
      self.p
    }
    g {
      1
    }
    return r()
  }
}
