// {"extraArgs":["-enable-sil-opaque-values"],"kind":"emit-sil","original":"b15da347","signature":"(anonymous namespace)::AddressMaterialization::materializeDefProjection(swift::SILValue)","signatureAssert":"Assertion failed: (isStoreCopy(origValue)), function materializeDefProjection","signatureNext":"AddressMaterialization::materializeAddress"}
// RUN: not --crash %target-swift-frontend -emit-sil -enable-sil-opaque-values %s
struct a<b> {
  var c: b
  init(_: b) {
  }
}
@available(SwiftStdlib 6.2, *)
func d<b>(
  e: b,
  f: Bool
) {
  var g = InlineArray<3, a> { _ in
    a(e)
  }
  if f {
    g[2] = g[1]
  }
}
