// {"extraArgs":["-enable-experimental-feature","CoroutineAccessors"],"kind":"emit-silgen","signature":"swift::Lowering::SingleBufferInitialization::copyOrInitValueIntoSingleBuffer(swift::Lowering::SILGenFunction&, swift::SILLocation, swift::Lowering::ManagedValue, bool, swift::SILValue)","signatureAssert":"Assertion failed: (srcAddr->getType() == destAddr->getType()), function createCopyAddr","signatureNext":"copyBorrowedYieldsIntoTemporary"}
// RUN: not --crash %target-swift-frontend -emit-silgen -enable-experimental-feature CoroutineAccessors %s
// REQUIRES: swift_feature_CoroutineAccessors
class d<e, f> {
  var g: f {
    _read {
    }
  }
  class func h(i: e, j: f) -> Self {
  }
}
class k<l, m, n>: d<l, (m, n)> {
  override var g: (m, n) {
    _read {
    }
  }
}
func o<l, m, n>(q: k<l, m, n>.Type, a: l, b: m, c: n) {
  q.h(i: a, j: (b, c)).g
}
