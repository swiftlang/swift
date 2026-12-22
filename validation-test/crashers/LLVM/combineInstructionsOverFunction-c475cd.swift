// {"extraArgs":["-Osize","-g","-enable-library-evolution"],"kind":"emit-ir","original":"24137645","signature":"combineInstructionsOverFunction(llvm::Function&, llvm::InstructionWorklist&, llvm::AAResults*, llvm::AssumptionCache&, llvm::TargetLibraryInfo&, llvm::TargetTransformInfo&, llvm::DominatorTree&, llvm::OptimizationRemarkEmitter&, llvm::BlockFrequencyInfo*, llvm::BranchProbabilityInfo*, llvm::ProfileSummaryInfo*, llvm::InstCombineOptions const&)","signatureAssert":"Assertion failed: (!Assign->getAddressExpression()->getFragmentInfo().has_value() && \"address-expression shouldn't have fragment info\"), function salvageDbgAssignAddress","signatureNext":"performLLVMOptimizations"}
// RUN: not --crash %target-swift-frontend -emit-ir -o /dev/null -Osize -g -enable-library-evolution %s
public struct d<e> {
  var g: e
  init(_ g: e) {
    self.g = g
  }
}
public enum h {
  case i(Bool)
}
func j<each e, k>(
  _ f: @escaping (repeat each e) -> k
) -> (repeat each e) -> k {
  { (l: repeat each e) in
    f(repeat each l)
  }
}
open class m {
  func n(
    t: Bool
  ) -> Bool {
    var o = t
    return o
  }
  func s<each e>(
    _ u: repeat d<each e>,
    v: Bool,
    p: @escaping (repeat d<each e>) -> Int
  ) async -> Int {
    let q = j(p)
    let r = q(repeat each u)
    return r
  }
  public func w(v: Bool) async -> h {
    let x = v
    if x {
      await s(
        d(1), d(""), d(v),
        v: v
      ) { a, b, c in
        0
      }
    }
    return .i(x)
  }
}
