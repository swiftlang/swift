// {"extraArgs":["-enable-sil-opaque-values","-experimental-skip-non-inlinable-function-bodies-without-types"],"kind":"emit-sil","original":"9fba859d","signature":"swift::ValueStorageMap::getOrdinal(swift::SILValue) const","signatureAssert":"Assertion failed: (hashIter != valueHashMap.end() && \"Missing SILValue\"), function getOrdinal","signatureNext":"CallArgRewriter::rewriteIndirectArgument"}
// RUN: not --crash %target-swift-frontend -emit-sil -o /dev/null -enable-sil-opaque-values -experimental-skip-non-inlinable-function-bodies-without-types %s
@available(SwiftStdlib 5.9, *)
struct a<each b> {
  var c: (repeat each b)
}
@available(SwiftStdlib 5.9, *)
class d<each b> {
  init(e: a<repeat each b>)
}
