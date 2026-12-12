// {"extraArgs":["-enable-sil-opaque-values","-sil-verify-all"],"kind":"emit-sil","original":"0ac697a6","signature":"swift::SILInstruction::verifyOperandOwnership(swift::SILAddressConventions*) const","signatureNext":"SILVerifier::visitSILBasicBlock"}
// RUN: not --crash %target-swift-frontend -emit-sil -enable-sil-opaque-values -sil-verify-all %s
protocol a {
}
protocol c {
  func d()
}
class e<m> {
}
enum g<i, j> {
  case n(i, j)
  func o(f: (i, j) -> Int) {
  }
}
func k() {
  var p = 0
  g.n(p, "")
    .o { h, b in
      let l = (0.0 as! e<a> & c).d()
    }
}
