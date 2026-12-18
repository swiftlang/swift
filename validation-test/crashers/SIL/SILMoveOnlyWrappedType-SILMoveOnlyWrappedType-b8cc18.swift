// {"extraArgs":["-enable-library-evolution","-experimental-lazy-typecheck"],"kind":"emit-sil","original":"bc628440","signature":"swift::SILMoveOnlyWrappedType::SILMoveOnlyWrappedType(swift::CanType)","signatureAssert":"Assertion failed: (innerType->hasTypeParameter() || innerType->isCopyable() && \"Inner type must be copyable\"), function SILMoveOnlyWrappedType","signatureNext":"SILMoveOnlyWrappedType::get"}
// RUN: %target-swift-frontend -emit-sil -enable-library-evolution -experimental-lazy-typecheck %s
struct a<b: ~Copyable> {
  var c: b
  borrowing func d() {
  }
}
