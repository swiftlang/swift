// {"extraArgs":["-strict-concurrency=complete","-enable-experimental-feature","NewMoveChecker"],"kind":"emit-sil","original":"2b85647e","signature":"findAsyncLetPartialApplyFromStart(swift::SILValue)","signatureAssert":"Assertion failed: (isa<To>(Val) && \"cast<Ty>() argument of incompatible type!\"), function cast","signatureNext":"PartitionOpTranslator::translateAsyncLetGet"}
// RUN: not --crash %target-swift-frontend -emit-sil -strict-concurrency=complete -enable-experimental-feature NewMoveChecker %s
// REQUIRES: swift_feature_NewMoveChecker
class a {
  func b() async {
    async let c = b
    let d = await c
  }
}
