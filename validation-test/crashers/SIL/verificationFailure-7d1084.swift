// {"kind":"emit-sil","original":"69a54d14","signature":"swift::verificationFailure(llvm::Twine const&, swift::SILInstruction const*, llvm::function_ref<void (swift::SILPrintContext&)>)","signatureNext":"SILVerifierBase::visitBeginBorrowInst"}
// RUN: not --crash %target-swift-frontend -emit-sil %s
class a {
  var b: Int
  init(_ b: Int) {
    self.b = b
  }
}
struct c {
  var d: Int
}
@inline(always)
func g<h>(_ f: (h) throws -> Int, _ l: h) throws {
  try f(l)
}
func i<e>(
  m: e,
  n: Int,
  o: Bool
) throws -> Int {
  let q = a(n)
  var j = 0
  var p = c(d: n)
  @inline(always)
  func k(r: Int) throws -> Int {
    j = r
    return q.b
  }
  let cl = k
  if o {
    for _ in 0..<n {
      try g(cl, 1)
    }
  }
  switch n {
  default:
    return p.d
  }
}
