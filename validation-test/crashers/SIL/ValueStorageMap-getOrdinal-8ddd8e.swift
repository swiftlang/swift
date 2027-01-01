// {"extraArgs":["-language-mode","6","-enable-sil-opaque-values"],"kind":"emit-sil","original":"e6755b7b","signature":"swift::ValueStorageMap::getOrdinal(swift::SILValue) const","signatureAssert":"Assertion failed: (hashIter != valueHashMap.end() && \"Missing SILValue\"), function getOrdinal","signatureNext":"UseRewriter::visitOpenExistentialValueInst"}
// RUN: not --crash %target-swift-frontend -emit-sil -o /dev/null -language-mode 6 -enable-sil-opaque-values %s
class a {
}
protocol b where (Self): a {
}
struct c<e> {
  let d: e
  init(_: e) {
  }
}
class f: a, b {
}
func g<e>(
  _: Any,
  h: e,
  i: Bool
) {
}
func j(k: f, l: Any) {
  let m = c<b>(k)
  g(l, h: m.d, i: false)
}
