// {"kind":"emit-silgen","signature":"(anonymous namespace)::RValueEmitter::visitCurrentContextIsolationExpr(swift::CurrentContextIsolationExpr*, swift::Lowering::SGFContext)","signatureNext":"RValueEmitter::visitDefaultArgumentExpr"}
// RUN: not --crash %target-swift-frontend -emit-silgen %s
class a {
  func e<b>(
    _: b,
    isolation: () =
      #isolation
  ) {
  }
  var c: () {
    lazy var d = e(c)
  }
}
