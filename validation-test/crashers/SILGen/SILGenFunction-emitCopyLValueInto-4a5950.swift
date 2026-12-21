// {"extraArgs":["-enable-sil-opaque-values"],"kind":"emit-silgen","signature":"swift::Lowering::SILGenFunction::emitCopyLValueInto(swift::SILLocation, swift::Lowering::LValue&&, swift::Lowering::Initialization*)","signatureAssert":"Assertion failed: (addr.getType().isAddress() && \"resolving lvalue did not give an address\"), function emitAddressOfLValue","signatureNext":"Lowering::SILGenFunction::emitExprInto"}
// RUN: not --crash %target-swift-frontend -emit-silgen -enable-sil-opaque-values %s
struct a<b, c, d> {
}
class e<b, f, g> {
  var j: a<b, f, g>
  init() {
    let h = \e.j
    var i = self[keyPath: h]
  }
}
