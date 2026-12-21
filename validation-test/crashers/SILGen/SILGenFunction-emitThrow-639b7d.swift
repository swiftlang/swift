// {"kind":"emit-silgen","signature":"swift::Lowering::SILGenFunction::emitThrow(swift::SILLocation, swift::Lowering::ManagedValue, bool)","signatureAssert":"Assertion failed: (ThrowDest.isValid() && \"calling emitThrow with invalid throw destination!\"), function emitThrow","signatureNext":"Lowering::SILGenFunction::getTryApplyErrorDest"}
// RUN: not --crash %target-swift-frontend -emit-silgen %s
protocol a {
  associatedtype b
  associatedtype c
  subscript(d: b) -> c {
    get throws
  }
}
protocol e: a {
  subscript(d: b) -> c {
    get
  }
}
func f<h: e>(
  g: h,
  d: h.b
) {
  g[d]
}
