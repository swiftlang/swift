// {"kind":"emit-silgen","signature":"swift::SILBuilder::createCopyValue(swift::SILLocation, swift::SILValue)","signatureAssert":"Assertion failed: (operand->getType().isObject()), function CopyValueInst","signatureNext":"ReferenceTypeLowering::emitCopyValue"}
// RUN: not --crash %target-swift-frontend -emit-silgen %s
struct a<b> {
  var c: (b, Int) {
    _read {
    }
  }
}
func d<b>(e: a<() -> Int>, f: b) {
  e.c
}
