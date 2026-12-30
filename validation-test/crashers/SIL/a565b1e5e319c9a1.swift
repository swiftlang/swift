// {"extraArgs":["-enable-copy-propagation","-enable-experimental-feature","NewMoveChecker"],"kind":"emit-sil","original":"c71aad7e","signature":"$s3SIL18FunctionConventionV10ParametersVyAA13ParameterInfoVSicig","signatureAssert":"Assertion failed: (Index < Length && \"Invalid index!\"), function operator[]","signatureNext":"$s3SIL19ArgumentConventionsVyAA0B10ConventionOSicig"}
// RUN: not --crash %target-swift-frontend -emit-sil -o /dev/null -enable-copy-propagation -enable-experimental-feature NewMoveChecker %s
// REQUIRES: swift_feature_NewMoveChecker
// REQUIRES: swift_swift_parser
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
