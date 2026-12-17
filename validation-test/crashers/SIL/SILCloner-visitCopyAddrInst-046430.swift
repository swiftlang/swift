// {"extraArgs":["-O"],"kind":"emit-sil","signature":"swift::SILCloner<swift::GenericCloner>::visitCopyAddrInst(swift::CopyAddrInst*)","signatureAssert":"Assertion failed: (srcAddr->getType() == destAddr->getType()), function createCopyAddr","signatureNext":"SILCloner::visitBlocksDepthFirst"}
// RUN: not --crash %target-swift-frontend -emit-sil -O %s
protocol h {
  associatedtype i
  func m() -> i
}
struct j: h {
  func m() -> some Any {
    0
  }
}
func n<o: h>(r: o) -> () -> o.i {
  var v = r.m()
  return {
    v
  }
}
public func t() {
  _ = n(r: j())
}
