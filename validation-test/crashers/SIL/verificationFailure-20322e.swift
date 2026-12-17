// {"extraArgs":["-O","-sil-verify-all"],"kind":"emit-sil","signature":"swift::verificationFailure(llvm::Twine const&, swift::SILInstruction const*, llvm::function_ref<void (swift::SILPrintContext&)>)","signatureNext":"SILVerifierBase::visitInitEnumDataAddrInst"}
// RUN: not --crash %target-swift-frontend -emit-sil -o /dev/null -O -sil-verify-all %s
public enum k<j, l> {
  case m(j)
  case n(l)
}
@available(SwiftStdlib 6.0, *)
func mk<E: Error, l>(_ f: @escaping () throws(E) -> (), _ t: l.Type) -> k<() throws(E) -> (), l> {
  .m(f)
}
@available(SwiftStdlib 6.0, *)
public func h(_ f: @escaping () throws -> ()) -> k<() throws -> (), Int> {
  mk(f, Int.self)
}
