// {"extraArgs":["-O"],"kind":"emit-sil","signature":"swift::verificationFailure(llvm::Twine const&, swift::SILInstruction const*, llvm::function_ref<void (swift::SILPrintContext&)>)","signatureNext":"SILVerifierBase::visitCheckedCastBranchInst"}
// RUN: not --crash %target-swift-frontend -emit-sil -O %s
protocol a: AnyObject {
}
extension a {
  func r(_ d: Int) -> Self {
    self
  }
}
class e {
  var f: Int
  init(_ f: Int) {
    self.f = f
  }
}
final class g: e, a {
}
enum h<i> {
  case k(i, e)
}
func n(_ l: Int) -> h<Int> {
  let o = g(l)
  return .k(3, o)
}
public func p(d: Int) -> Int {
  let q: a = g(d)
  let c = q.r(d)
  let s: AnyObject = c
  if case .k = n(d) {
    return s is g ? 2 : 0
  }
  return 0
}
