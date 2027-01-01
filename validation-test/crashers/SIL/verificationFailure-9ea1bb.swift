// {"extraArgs":["-enable-sil-opaque-values"],"kind":"emit-sil","signature":"swift::verificationFailure(llvm::Twine const&, swift::SILInstruction const*, llvm::function_ref<void (swift::SILPrintContext&)>)","signatureNext":"SILVerifierBase::visitTupleInst"}
// RUN: not --crash %target-swift-frontend -emit-sil -o /dev/null -enable-sil-opaque-values %s
public protocol a {
}
extension Int: a {
}
class c {
}
public func d(_ b: Bool) -> (a, some AnyObject, Int) {
  if b {
    e(false)
  }
  return (1, c(), 2)
}
@inlinable func e(_ b: Bool) -> Int {
  if b {
    d(false)
  }
  return 0
}
