// {"extraArgs":["-O"],"kind":"emit-sil","signature":"swift::verificationFailure(llvm::Twine const&, swift::SILInstruction const*, llvm::function_ref<void (swift::SILPrintContext&)>)","signatureNext":"SILVerifierBase::visitRefElementAddrInst"}
// RUN: not --crash %target-swift-frontend -emit-sil -O %s
protocol a<b, c> {
  associatedtype b
  associatedtype c
}
class d<e, f> {
  var g: (e) -> a<e, f>
  init(g: @escaping (e) -> a<e, f>) {
    self.g = g
  }
}
class h: d<Int, ()> {
}
