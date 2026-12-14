// {"extraArgs":["-enable-experimental-feature","CoroutineAccessors"],"kind":"emit-silgen","signature":"swift::Lowering::SingleBufferInitialization::copyOrInitValueIntoSingleBuffer(swift::Lowering::SILGenFunction&, swift::SILLocation, swift::Lowering::ManagedValue, bool, swift::SILValue)","signatureAssert":"Assertion failed: (srcAddr->getType() == destAddr->getType()), function createCopyAddr","signatureNext":"copyBorrowedYieldsIntoTemporary"}
// RUN: not --crash %target-swift-frontend -emit-silgen -enable-experimental-feature CoroutineAccessors %s
// REQUIRES: swift_feature_CoroutineAccessors
class a<b> {
  var c: b {
    yielding borrow {
    }
  }
}
class d<e>: a<(e, Int)> {
  override var c: (e, Int) {
    yielding borrow {
    }
  }
}
class f: d<Int> {
}
func h(g: f) {
  g.c
}
