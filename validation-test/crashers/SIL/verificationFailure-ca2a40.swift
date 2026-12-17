// {"extraArgs":["-O"],"kind":"emit-sil","signature":"swift::verificationFailure(llvm::Twine const&, swift::SILInstruction const*, llvm::function_ref<void (swift::SILPrintContext&)>)","signatureNext":"SILVerifier::visitSILInstruction"}
// RUN: not --crash %target-swift-frontend -emit-sil -o /dev/null -O %s
protocol a {
  var b: Int {
    get
  }
}
struct c: a {
  var b: Int
}
func d<e: a>(_ g: e, n: inout Int) {
  g.b
}
func f<each h: a>(_ i: repeat (each h)?) -> Int {
  var j = 0
  for k in repeat each i {
    switch k {
    case .some(let l):
      d(l, n: &j)
    case .none:
      j = 1
    }
  }
  return j
}
public
  func m() -> Int
{
  f(c(b: 1))
}
