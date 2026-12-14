// {"extraArgs":["-enable-experimental-feature","Lifetimes"],"kind":"emit-silgen","signature":"swift::SILFunction::getTypeLowering(swift::Lowering::AbstractionPattern, swift::Type) const","signatureAssert":"Assertion failed: (!substType->is<InOutType>()), function getTypeLowering","signatureNext":"SILGenLValue::visitRec"}
// RUN: not --crash %target-swift-frontend -emit-silgen -enable-experimental-feature Lifetimes %s
// REQUIRES: swift_feature_Lifetimes
struct a<b>: ~Escapable {
}
struct c<b> {
  var d: b
  subscript(e: Int) -> a<b> {
    _read {
    }
    _modify {
    }
  }
}
func f<b>(
  h: c<b>
) {
  var g = h
  g[2]
}
