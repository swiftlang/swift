// {"extraArgs":["-O"],"kind":"emit-sil","signature":"swift::verificationFailure(llvm::Twine const&, swift::SILInstruction const*, llvm::function_ref<void (swift::SILPrintContext&)>)","signatureNext":"SILVerifier::checkFullApplySite"}
// RUN: not --crash %target-swift-frontend -emit-sil -O %s
struct c<d> {
  var h: d
  func e() -> Int {
    Int()
  }
}
@inline(never)
func i<q: Hashable>(j: q, _: Int) -> Int {
  j.hashValue
}
public func p(r: Int, ah: [Int]) -> Int {
  let fn: (Int, Int) -> Int = i
  let mk: (Int8) -> c = c.init
  let g = mk(Int8())
  return fn(r, g.e()) + ah.reduce(0, fn)
}
