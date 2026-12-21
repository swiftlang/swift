// {"kind":"emit-silgen","signature":"swift::SILFunction::getDynamicSelfMetadata() const","signatureAssert":"Assertion failed: (hasDynamicSelfMetadata() && \"This method can only be called if the \" \"SILFunction has a self-metadata parameter\"), function getDynamicSelfMetadata","signatureNext":"TypeDependentOperandCollector::addTo"}
// RUN: not --crash %target-swift-frontend -emit-silgen %s
class a {
  func i(b: (inout Self) -> Void) {
  }
}
protocol c {
}
class h: a {
}
func d(e: h, f: c) {
  let g = e.i
}
