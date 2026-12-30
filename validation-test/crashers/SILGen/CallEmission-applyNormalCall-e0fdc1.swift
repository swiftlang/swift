// {"kind":"emit-silgen","signature":"swift::Lowering::CallEmission::applyNormalCall(swift::Lowering::SGFContext)","signatureNext":"Lowering::CallEmission::applyFirstLevelCallee"}
// RUN: not --crash %target-swift-frontend -emit-silgen -o /dev/null %s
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
