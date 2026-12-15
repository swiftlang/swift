// {"extraArgs":["-O"],"kind":"emit-sil","signature":"swift::SILCloner<swift::BridgedClonerImpl>::visitCopyAddrInst(swift::CopyAddrInst*)","signatureAssert":"Assertion failed: (srcAddr->getType() == destAddr->getType()), function createCopyAddr","signatureNext":"BridgedCloner::clone"}
// RUN: not --crash %target-swift-frontend -emit-sil -O %s
@_transparent
func a<each b>(_ c: repeat (each b)?) -> (repeat each b) {
  (repeat (each c)!)
}
func d<each b>(c: repeat each b) -> Int {
  var e = 0
  return e
}
public func f<b, i>(g: b, h: i) {
  a(g, h)
}
