// {"extraArgs":["-O","-sil-verify-all"],"kind":"emit-sil","original":"e4269390","signature":"swift::PartialApplyInst::visitOnStackLifetimeEnds(llvm::function_ref<bool (swift::Operand*)>) const","signatureNext":"SILValueOwnershipChecker::gatherNonGuaranteedUsers"}
// RUN: not --crash %target-swift-frontend -emit-sil -o /dev/null -O -sil-verify-all %s
enum a<b, c, d, e> {
}
protocol f {
}
protocol g<h> {
  associatedtype h
  func i(q: h) -> f
}
@_transparent
func r<j>(_ s: @autoclosure () -> j) -> j {
  var t = s
  return s()
}
class k<l, m, n, o> {
  var u: f
  init(v: g<a<l, m, n, o>>, p: a<l, m, n, o>) {
    u = v.i(q: p)
    r(u)
  }
}
