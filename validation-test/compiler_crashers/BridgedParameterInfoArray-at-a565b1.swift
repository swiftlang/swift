// {"extraArgs":["-enable-copy-propagation","-enable-experimental-feature","NewMoveChecker"],"kind":"emit-sil","original":"c71aad7e","signature":"BridgedParameterInfoArray::at(long) const","signatureAssert":"Assertion failed: (Index < Length && \"Invalid index!\"), function operator[]","signatureNext":"$s3SIL18FunctionConventionV10ParametersVyAA13ParameterInfoVSicig"}
// RUN: not --crash %target-swift-frontend -emit-sil -enable-copy-propagation -enable-experimental-feature NewMoveChecker %s
// REQUIRES: swift_feature_NewMoveChecker
protocol a {
  typealias b = [c: String]
  associatedtype c: Hashable
}
protocol d {
  typealias b = [Int: String]
}
protocol e: a, d {
}
struct f<g: e> {
  subscript(k h: g.c) -> String {
  }
}
func i<g>(
  l: f<g>,
  h: Int
) {
  let j = \f<g>[k: h]
  l[keyPath: j]
}
