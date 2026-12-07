// {"kind":"emit-silgen","signature":"swift::SILBuilder::createCopyValue(swift::SILLocation, swift::SILValue)","signatureAssert":"Assertion failed: (operand->getType().isObject()), function CopyValueInst","signatureNext":"LoadableEnumTypeLowering::emitCopyValue"}
// RUN: not --crash %target-swift-frontend -emit-silgen %s
struct a<b, c> {
  var d: (b?, c) {
    _read {
    }
  }
}
func e(f: Int, g: a<[Any], Error>) {
  for h in 0..<f {
    MainActor.assumeIsolated {
      g.d
    }
  }
}
