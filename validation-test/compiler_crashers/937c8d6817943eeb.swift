// {"extraArgs":["-enable-experimental-feature","BuiltinModule","-O"],"kind":"emit-sil","signature":"$s9Optimizer15tryPromoteAlloc33_91C63CEB9D521223C0177FD8C06B5FD4LLySb3SIL0D11RefInstBaseC_AA21DeadEndBlocksAnalysisVAA19FunctionPassContextVtF","signatureNext":"$s9Optimizer14stackPromotionAA12FunctionPassVvpfiy3SIL0D0C_AA0dE7ContextVtcfU_"}
// RUN: not --crash %target-swift-frontend -emit-sil -enable-experimental-feature BuiltinModule -O %s
// REQUIRES: OS=macosx
// REQUIRES: swift_swift_parser
// REQUIRES: swift_feature_BuiltinModule
import Builtin
open class a<b> {
}
public struct c<m: a<d>, d, e> {
  var f: m.Type
  func g() -> (Bool, Bool) {
    let h = Bool()
    let i = Bool()
    return (h, i)
  }
  public func n(j: Int, k: Int) -> m {
    let l = Builtin.allocWithTailElems_2(
      f,
      j._builtinWordValue, d.self,
      k._builtinWordValue, e.self
    )
    return l
  }
}
