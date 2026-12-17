// {"extraArgs":["-O"],"kind":"emit-sil","signature":"swift::verificationFailure(llvm::Twine const&, swift::SILInstruction const*, llvm::function_ref<void (swift::SILPrintContext&)>)","signatureNext":"SILVerifierBase::visitUncheckedEnumDataInst"}
// RUN: not --crash %target-swift-frontend -emit-sil -o /dev/null -O %s
public enum a<b, c> {
  case d(b)
  case e(c)
}
@available(SwiftStdlib 6.0, *)
func g<i, c>(_ j: a<() throws(i) -> Void, c>) {
  if case .d(let f) = j {
    try? f()
  }
}
@available(SwiftStdlib 6.0, *)
public func h(j: a<() -> Void, Int>) {
  g(j)
}
