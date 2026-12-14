// {"extraArgs":["-enable-sil-opaque-values"],"kind":"emit-sil","original":"4d44ffa2","signature":"swift::verificationFailure(llvm::Twine const&, swift::SILInstruction const*, llvm::function_ref<void (swift::SILPrintContext&)>)","signatureNext":"SILVerifierBase::visitOpenExistentialAddrInst"}
// RUN: not --crash %target-swift-frontend -emit-sil -enable-sil-opaque-values %s
protocol a: ~Copyable {
  var b: Any {
    consuming get
  }
}
struct c<d> {
  var l: UnsafeBufferPointer<d>
}
struct e<d> {
  var f: UnsafeBufferPointer<d>
  init(_ f: UnsafeBufferPointer<d>) {
    self.f = f
  }
}
func g<d>(_ m: c<d>) -> e<d> {
  e(m.l)
}
func j<d>(
  m: c<d>,
  n: (e<d>) -> Int
) -> Int {
  let h = g(m)
  return n(h)
}
func i(n: (consuming a & ~Copyable) -> Any) {
  i { k in
    k.b
  }
}
