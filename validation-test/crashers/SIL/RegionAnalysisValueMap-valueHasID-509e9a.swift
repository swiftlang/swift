// {"extraArgs":["-language-mode","6","-enable-sil-opaque-values"],"kind":"emit-sil","original":"dd3bca2e","signature":"swift::RegionAnalysisValueMap::valueHasID(swift::SILValue, bool)","signatureAssert":"Assertion failed: (getTrackableValue(value).value.isNonSendable() && \"Can only accept non-Sendable values\"), function valueHasID","signatureNext":"PartitionOpBuilder::valueHasID"}
// RUN: not --crash %target-swift-frontend -emit-sil -language-mode 6 -enable-sil-opaque-values %s
public protocol a: Sendable {
}
public struct b<c: a> {
  var d: c
  consuming func e<f>() -> f {
    if case let g as f = d {
    }
  }
}
