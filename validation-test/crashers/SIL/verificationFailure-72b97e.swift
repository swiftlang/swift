// {"extraArgs":["-O"],"kind":"emit-sil","original":"ea945cec","signature":"swift::verificationFailure(llvm::Twine const&, swift::SILInstruction const*, llvm::function_ref<void (swift::SILPrintContext&)>)","signatureNext":"SILVerifierBase::visitConvertEscapeToNoEscapeInst"}
// RUN: not --crash %target-swift-frontend -emit-sil -o /dev/null -O %s
enum e {
  case f
}
enum g<h> {
  case i(h)
}
struct j<k> {
  let a: Int
  let b: Int
  let c: Int
  let d: Int
  var v: [String]
  var l: g<k>
  var w: e
}
struct m<k> {
  var x: () -> k?
  var n: j<k>
  var y: Int
  init(x: @escaping () -> k, n: j<k>, y: Int = 1) {
    self.x = x
    self.n = n
    self.y = y
  }
}
func o<k, p>(
  _: inout m<k>,
  q: WritableKeyPath<m<k>, () -> k?>,
  r: (() -> k) -> p
) {
  let s = j(
    a: 0, b: 2, c: 3, d: 4,
    v: [],
    l: .i(true),
    w: .f
  )
  var t = m(
    x: {
      true
    }, n: s)
  let u = \m<Bool>.x
  o(&t, q: u) { z in
    preconditionFailure()
  }
}
