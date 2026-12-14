// {"kind":"emit-silgen","signature":"(anonymous namespace)::LoweredParamGenerator::claimNext()","signatureAssert":"Assertion failed: (!isFormalParameterPack || parameterInfo.isPack()), function claimNext","signatureNext":"Lowering::FunctionInputGenerator::readyOrigParameter"}
// RUN: not --crash %target-swift-frontend -emit-silgen %s
class a {
}
actor b {
}
actor c {
  init(d: a, j: b) {
  }
  func e<each f>(
    _: nonisolated(nonsending) (repeat each f) async -> Int,
    _: repeat each f
  ) {
  }
}
async {
  let j = b()
  let d = a()
  let g = c(d: d, j: j)
  await g.e(
    { h, i -> Int in
    }, 0, "")
}
