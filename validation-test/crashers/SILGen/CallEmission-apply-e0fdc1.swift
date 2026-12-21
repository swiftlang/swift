// {"kind":"emit-silgen","signature":"(anonymous namespace)::CallEmission::apply(swift::Lowering::SGFContext)","signatureNext":"Lowering::SILGenFunction::emitApplyExpr"}
// RUN: not --crash %target-swift-frontend -emit-silgen %s
protocol a {
  func callAsFunction()
}
enum b {
  case c
  case i((b) -> a)
  case d
}
func e<f>(
  h: f,
  j: b
) {
  switch j {
  case .c:
    0
  case .i(let g):
    g(.d)()
  case .d:
    break
  }
}
