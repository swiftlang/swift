// {"frontendArgs":["-emit-sil"],"kind":"custom","signature":"swift::siloptimizer::TypeOffsetSizePair::walkOneLevelTowardsChild(swift::SILBuilderWithScope&, swift::SILLocation, swift::siloptimizer::TypeOffsetSizePair, swift::SILValue) const","signatureAssert":"Assertion failed: (ancestorOffsetSize.size > size && \"Too large to be a child of ancestorType\"), function walkOneLevelTowardsChild","signatureNext":"Implementation::rewriteUses"}
// RUN: not --crash %target-swift-frontend -emit-sil %s
struct U: ~Copyable {
}
struct S: ~Copyable {
  var d: ()
  var u: U
  var x: U {
    _read {
      yield u
    }
  }
}
