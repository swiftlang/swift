// {"extraArgs":["-O","-sil-verify-all"],"kind":"emit-sil","signature":"swift::verificationFailure(llvm::Twine const&, swift::SILInstruction const*, llvm::function_ref<void (swift::SILPrintContext&)>)","signatureNext":"SILVerifierBase::visitStructInst"}
// RUN: not --crash %target-swift-frontend -emit-sil -O -sil-verify-all %s
struct a {
  var b: [Int]
  init(_ b: [Int]) {
    self.b = b
  }
  static func c(_: Int) -> a {
    var arr: [Int] = []
    return a(arr)
  }
  @_semantics("array.check_subscript")
  func d(_: Int) -> Bool
  func e(_: Int) {
    d(0)
  }
}
func f(_ j: inout a, _ g: Int) {
  j.e(g)
}
func h(_ j: inout a, _ i: Int) {
  f(&j, i)
  j.e(
    1
  )
}
func m(_ j: inout a, _: Int) -> Int {
  n(&j, 1)
}
func n(_ j: inout a, _ i: Int) -> Int {
  h(&j, i)
  return m(&j, 1)
}
func o(_ j: inout a, _ i: Int) {
  n(&j, i)
}
public func k(count: Int) -> Int {
  var l = a.c(count)
  o(&l, count)
  let p = 1
  return p
}
