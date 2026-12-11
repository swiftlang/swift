// {"kind":"emit-sil","original":"0e298244","signature":"swift::ConstExprFunctionState::computeConstantValue(swift::SILValue)","signatureAssert":"Assertion failed: (val.getKind() == SymbolicValue::Aggregate), function computeConstantValue","signatureNext":"ConstExprFunctionState::evaluateFlowSensitive"}
// RUN: not --crash %target-swift-frontend -emit-sil %s
struct a: StringInterpolationProtocol {
  init(literalCapacity: Int, interpolationCount: Int) {
  }
  @_semantics("constant_evaluable")
  mutating func appendLiteral(_ b: String) {
    _ = b.isEmpty
  }
  func appendInterpolation() {
  }
}
struct c: ExpressibleByStringInterpolation {
  @_semantics("oslog.message.init_interpolation")
  init(stringInterpolation: a)
  init(stringLiteral: String) {
  }
}
func d(_: c, e: Int) {
}
func f(i: Int, g: Int) {
  for h in 0..<i {
    switch g {
    case 0:
      d("\()", e: h)
    default:
      if 2 == 0 {
      }
    }
  }
}
